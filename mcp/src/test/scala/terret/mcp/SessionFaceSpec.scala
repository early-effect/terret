package terret.mcp

import terret.card.{SessionEnd, SessionFace, SessionPhase}
import zio.test.*

object SessionFaceSpec extends ZIOSpecDefault:
  def spec = suite("session face")(
    test("settlement is not an end, and every closure is") {
      val open   = SessionPhase.values.toList.map(phase => SessionFace.label(SessionFace.read(phase, None)))
      val closed = SessionEnd.values.toList
        .filterNot(_ == SessionEnd.NotFound)
        .map(end => SessionFace.label(SessionFace.Ended(end)))
      val settled = open.filter(_.key == "settled")
      assertTrue(
        open.forall(!_.ended),
        settled.nonEmpty,
        settled.forall(_.note.contains(SessionFace.again)),
        closed.forall(label => label.ended && label.pill == "Ended"),
        SessionFace.label(SessionFace.absent).ended,
        SessionFace.label(SessionFace.absent).note.contains("This process does not have this session."),
      )
    }
  )
