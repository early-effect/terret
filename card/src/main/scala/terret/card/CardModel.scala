package terret.card

import zio.Chunk

/** How the card knows its session is current. */
enum Liveness:
  case Connecting, Live, Offline

/** Everything the card paints, derived from the launch result and later state reads. */
final case class CardModel(
    session: String,
    phase: SessionPhase,
    model: String,
    workspace: String,
    home: Option[String],
    effective: Chunk[CardPermission],
    dropped: Chunk[CardPermission],
    liveness: Liveness,
    reason: Option[String] = None,
    progress: Option[CardActivity] = None,
)

object CardModel:
  def from(opened: CardOpened, liveness: Liveness = Liveness.Connecting): CardModel =
    CardModel(
      session = opened.session,
      phase = phase(opened.state),
      model = value(opened.model, CardDefaults.model),
      workspace = value(opened.workspace, CardDefaults.workspace),
      home = opened.home.map(_.trim).filter(_.nonEmpty),
      effective = opened.effective,
      dropped = opened.dropped,
      liveness = liveness,
      reason = outcomeReason(opened.state),
      progress = opened.activity,
    )

  def phase(state: CardState): SessionPhase = state match
    case CardState.Open                         => SessionPhase.Open
    case CardState.Running                      => SessionPhase.Running
    case CardState.Ended(CardOutcome.Completed) => SessionPhase.Completed
    case CardState.Ended(CardOutcome.Cancelled) => SessionPhase.Cancelled
    case CardState.Ended(CardOutcome.Failed(_)) => SessionPhase.Failed

  def label(phase: SessionPhase): String = phase match
    case SessionPhase.Open      => "Open"
    case SessionPhase.Running   => "Running"
    case SessionPhase.Completed => "Completed"
    case SessionPhase.Cancelled => "Cancelled"
    case SessionPhase.Failed    => "Failed"

  /** The short outcome line under the pill. Failed carries the server's reason. */
  def outcome(phase: SessionPhase, reason: Option[String]): Option[String] = phase match
    case SessionPhase.Failed                      => Some(reason.filter(_.nonEmpty).getOrElse("The turn failed."))
    case SessionPhase.Completed                   => Some("The turn finished successfully.")
    case SessionPhase.Cancelled                   => Some("The turn was cancelled.")
    case SessionPhase.Open | SessionPhase.Running => None

  def livenessLabel(liveness: Liveness): String = liveness match
    case Liveness.Connecting => "Connecting"
    case Liveness.Live       => "Live"
    case Liveness.Offline    => "Not live"

  def endedLabel(phase: SessionPhase): Option[String] =
    Option.when(isTerminal(phase))("Ended")

  def permissionLabel(permission: CardPermission): String = permission match
    case CardPermission.ReadWorkspace  => "Read workspace"
    case CardPermission.WriteWorkspace => "Write workspace"
    case CardPermission.RunCommands    => "Run commands"
    case CardPermission.Network        => "Network"
    case CardPermission.SpawnSubagents => "Subagents"

  /** A compact id for a narrow card. The full value stays in the `title` and the copy button. */
  def shortSession(id: String): String =
    if id.length <= 18 then id
    else s"${id.take(11)}…${id.takeRight(4)}"

  /** A path under the user's home reads with `~`. The full path stays available in the tooltip. */
  def displayPath(path: String, home: Option[String]): String =
    val base = home.map(_.stripSuffix("/")).filter(_.nonEmpty)
    base match
      case Some(root) if path == root                => "~"
      case Some(root) if path.startsWith(root + "/") => "~" + path.drop(root.length)
      case _                                         => path

  def elapsed(startedAt: Long, now: Long): String =
    val seconds = math.max(0L, (now - startedAt) / 1000L)
    val hours   = seconds / 3600L
    val minutes = (seconds % 3600L) / 60L
    val secs    = seconds  % 60L
    if hours > 0 then f"$hours%dh $minutes%dm"
    else if minutes > 0 then f"$minutes%dm $secs%02ds"
    else s"${secs}s"

  def isTerminal(phase: SessionPhase): Boolean = phase match
    case SessionPhase.Completed | SessionPhase.Cancelled | SessionPhase.Failed => true
    case SessionPhase.Open | SessionPhase.Running                              => false

  def outcomeReason(state: CardState): Option[String] = state match
    case CardState.Ended(CardOutcome.Failed(failure)) => Some(failureReason(failure))
    case _                                            => None

  private def failureReason(failure: CardFailure): String = failure match
    case CardFailure.UnknownSession(id) => s"Unknown session $id"
    case CardFailure.Cancelled          => "Cancelled"
    case CardFailure.Exited(code)       => s"Exited with code $code"
    case CardFailure.Protocol(fault)    => faultText(fault)
    case CardFailure.BadResume          => "The session could not be resumed"
    case CardFailure.SessionsUnreadable => "Sessions are unreadable"
    case CardFailure.SessionsUnwritable => "Sessions are unwritable"
    case CardFailure.SessionsMalformed  => "Sessions are malformed"

  private def faultText(fault: CardFault): String = fault match
    case CardFault.Malformed                  => "Malformed request"
    case CardFault.BindMissing                => "The session was not bound"
    case CardFault.Rejected(code, message, _) =>
      if message.trim.isEmpty then s"Rejected ($code)" else s"rejected $code: ${message.trim}"
    case CardFault.Incomplete       => "The turn ended before completing"
    case CardFault.Refused          => "The request was refused"
    case CardFault.PermissionDenied => "Permission denied"

  private def value(raw: Option[String], fallback: String): String =
    raw.map(_.trim).filter(_.nonEmpty).getOrElse(fallback)
end CardModel
