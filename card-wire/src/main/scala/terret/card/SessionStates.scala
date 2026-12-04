package terret.card

import heddle.Schema
import zio.Chunk
import zio.json.JsonCodec

enum SessionPhase derives JsonCodec:
  case Open, Running, Completed, Cancelled, Failed

/** The latest progress line and when the turn started. */
final case class CardActivity(summary: Option[String], startedAt: Long) derives Schema, JsonCodec

final case class SessionStatus(
    session: String,
    phase: SessionPhase,
    reason: Option[String] = None,
    activity: Option[CardActivity] = None,
    workspace: Option[String] = None,
    home: Option[String] = None,
) derives JsonCodec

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
