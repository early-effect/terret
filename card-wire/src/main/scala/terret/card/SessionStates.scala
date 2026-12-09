package terret.card

import zio.Chunk
import zio.json.JsonCodec

enum SessionPhase derives JsonCodec:
  case Opening, Open, Running, Completed, Cancelled, Failed

enum CardClosure derives JsonCodec:
  case Shutdown, Retired, Revoked

final case class SessionStatus(
    session: String,
    phase: SessionPhase,
    reason: Option[String] = None,
    closure: Option[CardClosure] = None,
    runningSince: Option[Long] = None,
    workspace: Option[String] = None,
    activity: Option[String] = None,
) derives JsonCodec

final case class SessionStates(sessions: Chunk[SessionStatus]) derives JsonCodec

object SessionStates:
  val uri      = "terret://session-states"
  val mimeType = "application/json"
