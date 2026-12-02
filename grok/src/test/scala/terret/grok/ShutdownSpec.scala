package terret.grok

import slayer.*
import terret.config.TerretConfig
import terret.error.TerretError
import terret.harness.{HarnessFailure, ProtocolFault}
import terret.hooks.Hooks
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy}
import terret.workspace.Workspace
import terret.Terret
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, IO, Ref, Scope, ZIO}

object ShutdownSpec extends ZIOSpecDefault:
  def spec = suite("shutdown")(
    test("shutdown cancels the session and then closes the ACP child") {
      ZIO.scoped {
        (for
          pipe    <- ZIO.service[RpcPipe]
          acp     <- ZIO.service[AcpOpen]
          spawner <- ZIO.service[Spawner]
          pending <- Ref.make(handshake)
          trace   <- Ref.make(Chunk.empty[String])
          _       <- stub[AcpOpen](
            _.open(
              any[Workspace],
              any[PermissionPolicy],
              any[Ceiling],
              any[McpPolicy],
              any[NetworkPolicy],
              any[Option[ModelKey]],
              any[Option[GrokHome.Prepared]],
            )
          ) { (_, _, _, _, _, _, _) =>
            ZIO.succeed(pipe)
          }
          _       <- stub[RpcPipe](_.read)(pull(pending))
          _       <- stub[RpcPipe](_.write(any[Json]))(json => record(trace, json))
          _       <- stub[RpcPipe](_.close)(trace.update(_ :+ "close"))
          harness <- GrokHarness
            .make(GrokConfig.stdio, spawner, acp, sandbox = ShellSandbox.missing, homes = GrokHomeSpec.stub)
          root   <- ZIO.fromEither(Workspace.from("/work").left.map(TerretError.WorkspaceInvalid(_)))
          terret <- Terret.make(harness, TerretConfig.closed, Hooks.identity)
          _      <- terret.open(root)
          _      <- terret.shutdown
          seen   <- trace.get
          cancelAt = seen.indexOf("session/cancel")
          closeAt  = seen.indexOf("close")
        yield assertTrue(cancelAt >= 0, closeAt > cancelAt))
          .provideSome[Scope](stubbed[RpcPipe], stubbed[AcpOpen], stubbed[Spawner])
      }
    },
    test("retirement refuses a terminal without a confirmed exit and closes an exited terminal without killing it") {
      ZIO.scoped {
        (for
          acp     <- ZIO.service[AcpOpen]
          spawner <- ZIO.service[Spawner]
          exit    <- Ref.make(Option.empty[Int])
          killed  <- Ref.make(false)
          closed  <- Ref.make(false)
          root    <- ZIO.fromEither(Workspace.from("/work"))
          sandbox   = retirementSandbox(exit, killed)
          sandboxes = new SessionSandboxes:
            def open: ZIO[Scope, SandboxError, SessionBound] =
              for
                terms <- ShellTerminals.make(sandbox)
                _     <- ZIO.addFinalizer(closed.set(true))
                _     <- terms.create(
                  Chunk("fixture"),
                  ShellBounds(root.path, Chunk(root.path), Chunk.empty, network = false, writable = false),
                  1000,
                  "fixture",
                )
              yield SessionBound(sandbox, terms)
          harness  <- GrokHarness.build(GrokConfig.cli, spawner, acp, sandboxes, homes = GrokHomeSpec.stub)
          id       <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed)
          refused  <- ZIO.scoped(harness.checkRetirement(id)).either
          stopped  <- killed.get
          retired  <- closed.get
          _        <- exit.set(Some(0))
          _        <- harness.checkRetirement(id)
          _        <- harness.retire(id)
          _        <- harness.checkRetirement(id)
          gone     <- harness.transcript(id).either
          didKill  <- killed.get
          didClose <- closed.get
        yield assertTrue(
          refused == Left(HarnessFailure.Protocol(ProtocolFault.Refused)),
          !stopped,
          !retired,
          gone == Left(HarnessFailure.UnknownSession(id)),
          !didKill,
          didClose,
        )).provideSome[Scope](stubbed[AcpOpen], stubbed[Spawner])
      }
    },
  )

  private def retirementSandbox(exit: Ref[Option[Int]], killed: Ref[Boolean]): ShellSandbox = new:
    def profile(bounds: ShellBounds): IO[SandboxError, String]                         = ZIO.dieMessage("not used")
    def run(argv: Chunk[String], bounds: ShellBounds): IO[SandboxError, SandboxOutput] = ZIO.dieMessage("not used")
    def start(argv: Chunk[String], bounds: ShellBounds, limit: Int, tag: DenialTag): IO[SandboxError, SandboxHandle] =
      ZIO.succeed(new SandboxHandle:
        def snapshot  = exit.get.map(code => ("", false, code))
        def awaitExit = ZIO.dieMessage("retirement must not wait for exit")
        def kill      = killed.set(true))

  private val handshake: Chunk[Json] =
    Chunk(
      Wire.ok(Json.Num(BigDecimal(1)), Json.Obj("protocolVersion" -> Json.Num(BigDecimal(1)))),
      Wire.ok(Json.Num(BigDecimal(2)), Json.Obj("sessionId" -> Json.Str("sess-1"))),
    )

  private def pull(pending: Ref[Chunk[Json]]): ZIO[Any, HarnessFailure, Option[Json]] =
    pending.modify { waiting =>
      waiting.headOption match
        case Some(frame) => (ZIO.succeed(Some(frame)), waiting.drop(1))
        case None        => (ZIO.succeed(None), waiting)
    }.flatten

  private def record(trace: Ref[Chunk[String]], json: Json): ZIO[Any, Nothing, Unit] =
    Wire.parse(json) match
      case Right(Wire.Call(_, method, _)) => trace.update(_ :+ method)
      case Right(Wire.Note(method, _))    => trace.update(_ :+ method)
      case _                              => ZIO.unit
end ShutdownSpec
