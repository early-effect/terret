package terret.event

import terret.harness.HarnessFailure
import terret.session.SessionIndexError

enum TurnOutcome:
  case Completed
  case Cancelled
  case Failed(failure: HarnessFailure)
  case CheckpointFailed(error: SessionIndexError)

object TurnOutcome:
  /** The failure a reader shows beside a settled turn. A clean finish has nothing extra to say. */
  def detail(outcome: TurnOutcome): Option[String] =
    outcome match
      case Completed               => None
      case Cancelled               => None
      case Failed(failure)         => Some(HarnessFailure.detail(failure))
      case CheckpointFailed(error) =>
        error match
          case SessionIndexError.Unreadable => Some("The session index could not be read.")
          case SessionIndexError.Unwritable => Some("The session index could not be written.")
          case SessionIndexError.Malformed  => Some("The session index is malformed.")
