package terret.session

import terret.event.TurnOutcome

/** `Settled` always carries the outcome. A turn with no outcome is still `Running`.
  *
  * Settled is not closure. A settled session can take another turn. `SessionClosure` is what ends it.
  */
enum SessionState:
  case Open
  case Running
  case Settled(outcome: TurnOutcome)
