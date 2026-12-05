package terret.event

import terret.harness.HarnessFailure
import terret.session.SessionIndexError

enum TurnOutcome:
  case Completed
  case Cancelled
  case Failed(failure: HarnessFailure)
  case CheckpointFailed(error: SessionIndexError)
