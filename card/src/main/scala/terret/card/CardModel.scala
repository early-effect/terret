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
    effective: Chunk[CardPermission],
    dropped: Chunk[CardPermission],
    liveness: Liveness,
)

object CardModel:
  def from(opened: CardOpened, liveness: Liveness = Liveness.Connecting): CardModel =
    CardModel(
      session = opened.session,
      phase = phase(opened.state),
      model = value(opened.model, CardDefaults.model),
      workspace = value(opened.workspace, CardDefaults.workspace),
      effective = opened.effective,
      dropped = opened.dropped,
      liveness = liveness,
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

  def livenessLabel(liveness: Liveness): String = liveness match
    case Liveness.Connecting => "Connecting"
    case Liveness.Live       => "Live"
    case Liveness.Offline    => "Not live"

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

  def isTerminal(phase: SessionPhase): Boolean = phase match
    case SessionPhase.Completed | SessionPhase.Cancelled | SessionPhase.Failed => true
    case SessionPhase.Open | SessionPhase.Running                              => false

  private def value(raw: Option[String], fallback: String): String =
    raw.map(_.trim).filter(_.nonEmpty).getOrElse(fallback)
end CardModel
