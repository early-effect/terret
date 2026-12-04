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
      )
    },
    test("long session ids are shortened but keep both ends") {
      val short = CardModel.shortSession("terret-0123456789abcdef")
      assertTrue(short.length < "terret-0123456789abcdef".length, short.startsWith("terret-"), short.endsWith("cdef"))
    },
  )
end CardModelSpec
