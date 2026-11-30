package terret.harness

import terret.session.{SessionId, SessionIndexError}

enum HarnessFailure:
  case UnknownSession(id: SessionId)
  case Cancelled
  case Exited(code: Int)
  case Protocol(fault: ProtocolFault)
  case BadResume
  case Sessions(error: SessionIndexError)

enum ProtocolFault:
  case Malformed
  case BindMissing
  case Rejected(code: Int)
  case Incomplete
  case Refused
  case PermissionDenied
