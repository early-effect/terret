package terret.dsh

import terret.event.Event
import terret.harness.{ContinuationRef, HarnessOutcome, SessionRequest, TurnFailure, TurnOutput}
import terret.permission.{Ceiling, PermissionPolicy, SessionTools}
import terret.proc.DirTree
import terret.prompt.Prompt
import terret.session.{CheckpointReceipt, SessionId, SessionIndexError, TurnRef}
import terret.workspace.Workspace
import zio.test.*
import zio.{IO, UIO, ZIO, durationInt}

import java.nio.file.Files

object LiveDshSpec extends ZIOSpecDefault:
  def spec =
    val live = suite("live dsh")(
      test("a headless prompt finishes a turn") {
        ZIO.scoped {
          val harness = DshHarness.make(DshConfig.headless, Spawner.jdk)
          val id      = SessionId("live-dsh")
          val output  = new TurnOutput:
            def emit(event: Event.Output): UIO[Unit]                                 = ZIO.unit
            def checkpoint(ref: ContinuationRef): IO[TurnFailure, CheckpointReceipt] =
              ZIO.fail(TurnFailure.Checkpoint(SessionIndexError.Unwritable))
          for
            dir <- ZIO.acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory("terret-live-dsh")))(dir =>
              ZIO.attemptBlocking(DirTree.remove(dir)).orDie
            )
            root    <- ZIO.fromEither(Workspace.from(dir.toString))
            session <- harness.open(
              id,
              SessionRequest(root, Ceiling.all, PermissionPolicy.Inherit, None, SessionTools.Unset),
            )
            turn <- session.prepare(
              TurnRef(id, 1L),
              Prompt("Reply with the single word pong. Do not use tools."),
              output,
            )
            outcome <- turn.run
          yield assertTrue(outcome == HarnessOutcome.Completed)
        }
      }
    ) @@ TestAspect.withLiveClock @@ TestAspect.timeout(2.minutes)
    live @@ TestAspect.ifEnvSet("TERRET_LIVE_DSH")
