package terret.mcp

import terret.card.{SessionEnd, SessionFace, SessionPhase}
import terret.event.TurnOutcome
import terret.session.{Session, SessionClosure, SessionState}

/** One reading of a resident session, shared by the watch page and the card resource. */
object SessionReading:
  def phase(state: SessionState): SessionPhase =
    state match
      case SessionState.Opening                                                          => SessionPhase.Opening
      case SessionState.Open                                                             => SessionPhase.Open
      case SessionState.Running                                                          => SessionPhase.Running
      case SessionState.Settled(TurnOutcome.Completed)                                   => SessionPhase.Completed
      case SessionState.Settled(TurnOutcome.Cancelled)                                   => SessionPhase.Cancelled
      case SessionState.Settled(TurnOutcome.Failed(_) | TurnOutcome.CheckpointFailed(_)) => SessionPhase.Failed

  def closure(found: Option[SessionClosure]): Option[SessionEnd] =
    found.map {
      case SessionClosure.Shutdown => SessionEnd.Shutdown
      case SessionClosure.Retired  => SessionEnd.Retired
      case SessionClosure.Revoked  => SessionEnd.Revoked
    }

  def face(session: Session): SessionFace =
    SessionFace.read(phase(session.state), closure(session.closure))
end SessionReading
