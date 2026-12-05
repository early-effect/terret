package terret.session

/** Why a session will not take new work. Independent of the turn (`SessionState`).
  *
  * `Shutdown` is the host `close` tool. `Retired` is `terret.sessions.retireAfter`. `Revoked` is a bearer that was
  * withdrawn and will not be replaced. Status, export, and follow stay readable after any of these.
  */
enum SessionClosure:
  case Shutdown
  case Revoked
  case Retired
