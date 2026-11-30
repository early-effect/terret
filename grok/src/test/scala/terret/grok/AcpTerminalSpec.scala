package terret.grok

import terret.config.CommandBudget
import terret.event.ToolName
import terret.permission.{Ceiling, PermissionPolicy}
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.test.{TestClock, *}
import zio.{Chunk, Promise, Ref, ZIO, durationInt}

import java.nio.file.Path

object AcpTerminalSpec extends ZIOSpecDefault:
  private val work: Path = Path.of("/work")

  def spec = suite("ACP terminal")(
    test("a command killed at the timeout is a result the model can read") {
      val budget = CommandBudget(2.minutes, 10.minutes)
      val body   = Json.Obj(
        "exitCode" -> Json.Null,
        "timedOut" -> Json.Bool(true),
        "message"  -> Json.Str(SandboxError.TimedOut.explain("run_terminal_command")),
      )
      ZIO.scoped {
        for
          written <- Ref.make(Chunk.empty[Json])
          terms   <- ShellTerminals.make(parked, SandboxLog.quiet, budget)
          id      <- terms.create(
            Chunk("/bin/echo", "hi"),
            ShellBounds(work, Chunk(work), Chunk.empty, network = false, writable = false),
            1000,
            "echo hi",
          )
          names    <- Ref.make(Map.empty[String, ToolName])
          refusals <- Ref.make(Map.empty[String, String])
          printed  <- Ref.make(Map.empty[String, String])
          cancel   <- Ref.make(false)
          helpers  <- Helpers.make
          root     <- ZIO.fromEither(Workspace.from("/work")).orDieWith(_ => new IllegalArgumentException("workspace"))
          scope = AcpTurn.Scope(
            PermissionPolicy.Closed,
            Ceiling.closed,
            root,
            Chunk.empty,
            Chunk.empty,
            FileRoots.unchanged,
            names,
            refusals,
            printed,
            cancel,
            McpAccess.closed,
            NetworkPolicy.empty,
            parked,
            terms,
            budget,
            helpers,
            _ => ZIO.unit,
          )
          fiber <- AcpTerminal
            .answer(
              recording(written),
              Json.Str("term-wait-exit"),
              "terminal/wait_for_exit",
              Json.Obj("terminalId" -> Json.Str(id)),
              scope,
            )
            .fork
          _      <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
          _      <- TestClock.adjust(2.minutes)
          events <- fiber.join
          sent   <- written.get
        yield assertTrue(
          events.isEmpty,
          sent.map(Wire.parse) == Chunk(Right(Wire.Ok(Json.Str("term-wait-exit"), body))),
        )
      }
    }
  )

  private def recording(written: Ref[Chunk[Json]]): RpcPipe = new:
    def read                 = ZIO.dieMessage("unused")
    def write(json: Json)    = written.update(_ :+ json)
    def close: zio.UIO[Unit] = ZIO.unit

  private val parked: ShellSandbox = new:
    def profile(bounds: ShellBounds)                                                = ZIO.succeed("profile")
    def run(argv: Chunk[String], bounds: ShellBounds)                               = ZIO.dieMessage("not used")
    def start(argv: Chunk[String], bounds: ShellBounds, limit: Int, tag: DenialTag) =
      Promise.make[Nothing, Int].map { exit =>
        new SandboxHandle:
          def snapshot  = ZIO.succeed(("", false, None))
          def awaitExit = exit.await
          def kill      = exit.succeed(137).unit
      }
end AcpTerminalSpec
