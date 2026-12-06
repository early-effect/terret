package terret.session

import terret.event.TurnOutcome

/** `Settled` always carries the outcome. A turn with no outcome is still `Running`.
  *
  * Settled is not closure. A settled session can take another turn. `SessionClosure` is what ends it.
  *
  * `Opening` is recorded before the harness starts. It carries the effective grants. It is not a turn, and it is
  * removed if the harness open fails.
  */
enum SessionState:
  case Opening
  case Open
  case Running
  case Settled(outcome: TurnOutcome)
