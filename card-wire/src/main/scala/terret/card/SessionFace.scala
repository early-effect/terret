package terret.card

/** What a reader should believe. Settlement is the last turn. An end is a closure, or the session is not here. */
enum SessionEnd:
  case Shutdown
  case Retired
  case Revoked
  case NotFound

enum SessionFace:
  case Opening
  case Open
  case Running
  case Settled(mark: SessionMark)
  case Ended(end: SessionEnd)

enum SessionMark:
  case Completed
  case Cancelled
  case Failed

/** The words and the key both the watch page and the card render. */
final case class SessionLabel(pill: String, key: String, note: Option[String], ended: Boolean)

object SessionFace:
  val again: String = "Another run is accepted."

  def read(phase: SessionPhase, closure: Option[SessionEnd]): SessionFace =
    closure match
      case Some(reason) => SessionFace.Ended(reason)
      case None         =>
        phase match
          case SessionPhase.Opening   => SessionFace.Opening
          case SessionPhase.Open      => SessionFace.Open
          case SessionPhase.Running   => SessionFace.Running
          case SessionPhase.Completed => SessionFace.Settled(SessionMark.Completed)
          case SessionPhase.Cancelled => SessionFace.Settled(SessionMark.Cancelled)
          case SessionPhase.Failed    => SessionFace.Settled(SessionMark.Failed)

  def absent: SessionFace = SessionFace.Ended(SessionEnd.NotFound)

  def of(status: SessionStatus): SessionFace =
    read(
      status.phase,
      status.closure.map {
        case CardClosure.Shutdown => SessionEnd.Shutdown
        case CardClosure.Retired  => SessionEnd.Retired
        case CardClosure.Revoked  => SessionEnd.Revoked
      },
    )

  def label(face: SessionFace): SessionLabel =
    face match
      case SessionFace.Opening       => SessionLabel("Opening", "opening", None, false)
      case SessionFace.Open          => SessionLabel("Open", "open", None, false)
      case SessionFace.Running       => SessionLabel("Running", "running", None, false)
      case SessionFace.Settled(mark) =>
        val pill = mark match
          case SessionMark.Completed => "Completed"
          case SessionMark.Cancelled => "Cancelled"
          case SessionMark.Failed    => "Failed"
        SessionLabel(pill, "settled", Some(again), false)
      case SessionFace.Ended(SessionEnd.Shutdown) => SessionLabel("Ended", "ended", Some("Closed."), true)
      case SessionFace.Ended(SessionEnd.Retired)  => SessionLabel("Ended", "ended", Some("Retired."), true)
      case SessionFace.Ended(SessionEnd.Revoked)  => SessionLabel("Ended", "ended", Some("Revoked."), true)
      case SessionFace.Ended(SessionEnd.NotFound) =>
        SessionLabel("Ended", "ended", Some("This process does not have this session."), true)
end SessionFace
