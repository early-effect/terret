package terret.card

import zio.Chunk
import zio.json.JsonCodec

enum SessionPhase derives JsonCodec:
  case Open, Running, Completed, Cancelled, Failed

final case class SessionStatus(session: String, phase: SessionPhase) derives JsonCodec

final case class SessionStates(sessions: Chunk[SessionStatus]) derives JsonCodec

object SessionStates:
  val uri      = "terret://session-states"
  val mimeType = "application/json"

/** Labels the view and the server share where a result has no value of its own. */
object CardDefaults:
  /** The model label when the grok config names no default. */
  val model = "default"

  /** The workspace label when a result carries none. */
  val workspace = "unknown"
