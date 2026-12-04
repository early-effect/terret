package terret.card

import zio.Chunk
import zio.test.*

object CardModelSpec extends ZIOSpecDefault:
  private val full = CardOpened(
    session = "s-1",
    effective = Chunk(CardPermission.ReadWorkspace, CardPermission.SpawnSubagents),
    dropped = Chunk(CardPermission.Network),
    state = CardState.Open,
    model = Some("grok-4.7"),
    workspace = Some("/work"),
  )

  def spec = suite("card model")(
    test("launch fields map into a complete card") {
      val model = CardModel.from(full)
      assertTrue(
        model.session == "s-1",
        model.phase == SessionPhase.Open,
        model.model == "grok-4.7",
        model.workspace == "/work",
        model.effective == Chunk(CardPermission.ReadWorkspace, CardPermission.SpawnSubagents),
        model.dropped == Chunk(CardPermission.Network),
        model.liveness == Liveness.Connecting,
        model.reason.isEmpty,
        model.progress.isEmpty,
      )
    },
    test("blank and missing model/workspace render clear labels") {
      val model = CardModel.from(full.copy(model = None, workspace = Some("  ")))
      assertTrue(
        model.model == CardDefaults.model,
        model.workspace == CardDefaults.workspace,
      )
    },
    test("states map to a colored phase and terminal states stop polling") {
      val running   = CardModel.from(full.copy(state = CardState.Running))
      val completed = CardModel.from(full.copy(state = CardState.Ended(CardOutcome.Completed)))
      val cancelled = CardModel.from(full.copy(state = CardState.Ended(CardOutcome.Cancelled)))
      val failed    = CardModel.from(full.copy(state = CardState.Ended(CardOutcome.Failed(CardFailure.BadResume))))
      assertTrue(
        CardModel.label(running.phase) == "Running",
        !CardModel.isTerminal(running.phase),
        CardModel.isTerminal(completed.phase),
        CardModel.label(completed.phase) == "Completed",
        CardModel.label(cancelled.phase) == "Cancelled",
        CardModel.label(failed.phase) == "Failed",
        CardModel.outcome(completed.phase, completed.reason).contains("The turn finished successfully."),
        CardModel.outcome(cancelled.phase, cancelled.reason).contains("The turn was cancelled."),
        CardModel.outcome(failed.phase, failed.reason).contains("The session could not be resumed"),
      )
    },
    test("a failed state carries the rejection reason for the outcome line") {
      val failed = CardModel.from(
        full.copy(state =
          CardState.Ended(
            CardOutcome.Failed(CardFailure.Protocol(CardFault.Rejected(-32603, "policy denied access", None)))
          )
        )
      )
      assertTrue(
        failed.reason.contains("rejected -32603: policy denied access"),
        CardModel.outcome(failed.phase, failed.reason).contains("rejected -32603: policy denied access"),
      )
    },
    test("an ended session reads as ended, not live") {
      val done = CardModel.from(full.copy(state = CardState.Ended(CardOutcome.Completed)))
      assertTrue(
        CardModel.endedLabel(done.phase).contains("Ended"),
        CardModel.endedLabel(SessionPhase.Running).isEmpty,
      )
    },
    test("workspace paths collapse the home prefix") {
      assertTrue(
        CardModel.displayPath("/Users/russ/projects/terret", Some("/Users/russ")) == "~/projects/terret",
        CardModel.displayPath("/Users/russ", Some("/Users/russ")) == "~",
        CardModel.displayPath("/work", None) == "/work",
        CardModel.displayPath("/work", Some("/Users/russ")) == "/work",
      )
    },
    test("elapsed time formats for the running card") {
      assertTrue(
        CardModel.elapsed(1000L, 5000L) == "4s",
        CardModel.elapsed(0L, 252000L) == "4m 12s",
        CardModel.elapsed(0L, 3720000L) == "1h 2m",
      )
    },
    test("long session ids are shortened but keep both ends") {
      val short = CardModel.shortSession("terret-0123456789abcdef")
      assertTrue(short.length < "terret-0123456789abcdef".length, short.startsWith("terret-"), short.endsWith("cdef"))
    },
  )
end CardModelSpec
