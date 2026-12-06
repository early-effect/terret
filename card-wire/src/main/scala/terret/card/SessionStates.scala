package terret.card

import zio.Chunk
import zio.json.JsonCodec

enum SessionPhase derives JsonCodec:
  case Opening, Open, Running, Completed, Cancelled, Failed

final case class SessionStatus(session: String, phase: SessionPhase) derives JsonCodec

final case class SessionStates(sessions: Chunk[SessionStatus]) derives JsonCodec

object SessionStates:
  val uri      = "terret://session-states"
  val mimeType = "application/json"
