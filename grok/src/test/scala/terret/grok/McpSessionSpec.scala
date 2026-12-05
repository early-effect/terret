package terret.grok

import slayer.*
import terret.event.{Event, TurnOutcome}
import terret.harness.{HarnessFailure, HarnessFeature, HydrationMode, ProtocolFault}
import terret.grok.AdapterFixture.{adapter, collect, local, prepare, prior, provider, publicId}
import terret.transcript.JournalBound
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy}
import terret.prompt.Prompt
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, Duration, Exit, Promise, Ref, Scope, ZIO, durationInt}

import java.nio.file.Path

object McpSessionSpec extends ZIOSpecDefault:
  private val histos = McpServer.Stdio("histos", "histos", Chunk("mcp"), Chunk.empty)
  private val metals = McpServer.Http("metals", "http://127.0.0.1:1/mcp", Chunk.empty)
  private val policy = McpPolicy(Chunk(McpGrant("histos", Some(Set("version")))))
  private val sent   = McpServer.encodeAll(Chunk(histos))

  private val idle: Spawner = new:
    def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path) =
      ZIO.fail(SpawnError.Launch(LaunchError.StartFailed))

  def spec = suite("MCP session")(
    test("inherited MCP grants fail when the selected Grok transport cannot enforce them") {
      ZIO.scoped {
        for
          root <- workspace
          cases = Chunk(GrokConfig.cli, GrokConfig.stdio.withApproval(GrokApproval.Always))
          failures <- ZIO.foreach(cases) { config =>
            for
              harness <- GrokHarness.make(
                config,
                idle,
                AcpOpen.live(config, idle),
                mcp = policy,
                sandbox = ShellSandbox.missing,
                homes = GrokHomeSpec.stub,
              )
              denied <- harness.open(publicId, local(root)).either
            yield denied
          }
        yield assertTrue(failures == Chunk.fill(2)(Left(HarnessFailure.Unsupported(HarnessFeature.ToolSelection))))
      }
    },
    test("session/new and session/load send only the granted server") {
      driven(Duration.Zero)(opened(ZIO.succeed(Chunk(histos, metals))))
    },
    test("a retry waits for the cancelled ACP load to release its child") {
      driven(Duration.Zero) {
        for
          pipe       <- ZIO.service[RpcPipe]
          acp        <- ZIO.service[AcpOpen]
          loading    <- Promise.make[Nothing, Unit]
          closing    <- Promise.make[Nothing, Unit]
          allowClose <- Promise.make[Nothing, Unit]
          opened     <- Ref.make(0)
          closed     <- Ref.make(0)
          pending    <- Ref.make(frames.take(1))
          _          <- stub[AcpOpen](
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
            ZIO
              .acquireRelease(opened.updateAndGet(_ + 1)) { number =>
                (closing.succeed(()) *> allowClose.await *> closed.update(_ + 1)).when(number == 1).unit
              }
              .flatMap { number =>
                if number == 1 then ZIO.succeed(pipe)
                else
                  val done = Wire.ok(Json.Num(3), Json.Obj("stopReason" -> Json.Str("end_turn")))
                  pending.set(frames.take(2) :+ done).as(pipe)
              }
          }
          _ <- stub[RpcPipe](_.close)(ZIO.unit)
          _ <- stub[RpcPipe](_.read)(pull(pending).someOrElseZIO(ZIO.never).asSome)
          _ <- stub[RpcPipe](_.write(any[Json])) { json =>
            Wire.parse(json) match
              case Right(Wire.Call(_, "session/load", _)) => loading.succeed(()).unit
              case _                                      => ZIO.unit
          }
          harness <- GrokHarness.make(
            GrokConfig.stdio,
            idle,
            acp,
            sandbox = ShellSandbox.missing,
            homes = GrokHomeSpec.stub,
          )
          root       <- workspace
          ref        <- prior("restored")
          session    <- harness.attach(publicId, local(root), ref)
          _          <- ZIO.addFinalizer(allowClose.succeed(()))
          prepared   <- prepare(session, Prompt("continue"))
          first      <- adapter(prepared.collect).forkScoped
          _          <- loading.await
          _          <- prepared.turn.stop
          _          <- closing.await
          retry      <- collect(session, Prompt("retry")).forkScoped
          _          <- TestClock.adjust(Duration.Zero)
          whileClose <- opened.get
          _          <- allowClose.succeed(())
          stopped    <- first.join
          events     <- retry.join
          attempts   <- opened.get
          releases   <- closed.get
        yield assertTrue(
          whileClose == 1,
          attempts == 2,
          releases == 1,
          stopped == Chunk(Event.TurnFinished(TurnOutcome.Cancelled)),
          events.contains(Event.TurnFinished(TurnOutcome.Completed)),
        )
      }
    },
    test("a slow catalog is advanced by the test clock") {
      driven(5.seconds)(opened(ZIO.sleep(5.seconds).as(Chunk(histos, metals))))
    },
    test("a broken catalog is malformed and does not open the agent") {
      driven(Duration.Zero) {
        for
          pipe    <- ZIO.service[RpcPipe]
          acp     <- ZIO.service[AcpOpen]
          catalog <- ZIO.service[McpCatalog]
          opened  <- Ref.make(false)
          _       <- stub[McpCatalog](_.load(any[Workspace]))(ZIO.fail(McpDocumentError.Malformed))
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
            opened.set(true) *> ZIO.succeed(pipe)
          }
          _       <- stub[RpcPipe](_.read)(ZIO.succeed(None))
          _       <- stub[RpcPipe](_.write(any[Json]))(ZIO.unit)
          _       <- stub[RpcPipe](_.close)(ZIO.unit)
          harness <- GrokHarness.make(
            GrokConfig.stdio,
            idle,
            acp,
            mcp = policy,
            catalog = catalog,
            sandbox = ShellSandbox.missing,
            homes = GrokHomeSpec.stub,
          )
          root   <- workspace
          failed <- harness.open(publicId, local(root)).exit
          called <- opened.get
        yield assertTrue(
          failed == Exit.fail(HarnessFailure.Protocol(ProtocolFault.Malformed)),
          !called,
        )
      }
    },
  ) @@ TestAspect.sequential @@ TestAspect.timeout(20.seconds)

  private val frames: Chunk[Json] =
    Chunk(
      Wire.ok(Json.Num(BigDecimal(1)), Json.Obj("protocolVersion" -> Json.Num(BigDecimal(1)))),
      Wire.ok(Json.Num(BigDecimal(2)), Json.Obj("sessionId" -> Json.Str("sess-1"))),
      Wire.ok(Json.Num(BigDecimal(3)), Json.Obj()),
    )

  private def opened(loaded: ZIO[Any, McpDocumentError, Chunk[McpServer]]) =
    for
      pipe    <- ZIO.service[RpcPipe]
      acp     <- ZIO.service[AcpOpen]
      catalog <- ZIO.service[McpCatalog]
      pending <- Ref.make(frames)
      written <- Ref.make(Chunk.empty[Json])
      _       <- stub[McpCatalog](_.load(any[Workspace]))(loaded)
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
      _       <- stub[RpcPipe](_.write(any[Json]))(json => written.update(_ :+ json))
      _       <- stub[RpcPipe](_.close)(ZIO.unit)
      harness <- GrokHarness.make(
        GrokConfig.stdio,
        idle,
        acp,
        mcp = policy,
        catalog = catalog,
        sandbox = ShellSandbox.missing,
        homes = GrokHomeSpec.stub,
      )
      root    <- workspace
      session <- harness.open(publicId, local(root))
      remote  <- provider(session, GrokConfig.stdio)
      _       <- session.hydrate(HydrationMode.Stage(JournalBound.default))
      calls   <- written.get
    yield assertTrue(
      remote.session.value == "sess-1",
      servers(calls, "session/new") == Some(sent),
      servers(calls, "session/load") == Some(sent),
    )

  private def driven[A](waited: Duration)(
      effect: ZIO[
        Scope & RpcPipe & Stubbed[RpcPipe] & AcpOpen & Stubbed[AcpOpen] & McpCatalog & Stubbed[McpCatalog],
        HarnessFailure,
        A,
      ]
  ) =
    ZIO.scoped {
      (for
        fiber <- effect.fork
        _     <- TestClock.adjust(waited)
        value <- fiber.join
      yield value).provideSome[Scope](stubbed[RpcPipe], stubbed[AcpOpen], stubbed[McpCatalog])
    }

  private def pull(pending: Ref[Chunk[Json]]): ZIO[Any, HarnessFailure, Option[Json]] =
    pending.modify { waiting =>
      waiting.headOption match
        case Some(frame) => (ZIO.succeed(Some(frame)), waiting.drop(1))
        case None        => (ZIO.succeed(None), waiting)
    }.flatten

  private def servers(calls: Chunk[Json], method: String): Option[Json] =
    calls.collectFirst {
      Function.unlift { json =>
        Wire.parse(json).toOption.flatMap {
          case Wire.Call(_, name, params) if name == method =>
            JsonFields.obj(params).flatMap(obj => JsonFields.field(obj, "mcpServers"))
          case _ => None
        }
      }
    }

  private def workspace =
    ZIO.fromEither(Workspace.from("/work")).orDieWith(_ => new IllegalArgumentException("workspace"))
end McpSessionSpec
