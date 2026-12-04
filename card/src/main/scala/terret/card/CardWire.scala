package terret.card

import heddle.Schema
import zio.Chunk
import zio.json.*

/** The launch tool's JSON, as the view reads it. The case names match `terret.mcp`'s wire, so a host's `open` result
  * decodes here. This module does not import the server.
  */
enum CardPermission derives Schema, JsonCodec:
  case ReadWorkspace, WriteWorkspace, RunCommands, Network, SpawnSubagents

enum CardFault derives Schema, JsonCodec:
  case Malformed
  case BindMissing
  case Rejected(code: Int, message: String, data: Option[String])
  case Incomplete
  case Refused
  case PermissionDenied

enum CardFailure derives Schema, JsonCodec:
  case UnknownSession(id: String)
  case Cancelled
  case Exited(code: Int)
  case Protocol(fault: CardFault)
  case BadResume, SessionsUnreadable, SessionsUnwritable, SessionsMalformed

enum CardOutcome derives Schema, JsonCodec:
  case Completed
  case Cancelled
  case Failed(failure: CardFailure)

enum CardState derives Schema, JsonCodec:
  case Open
  case Running
  case Ended(outcome: CardOutcome)

final case class CardWorktree(branch: String, base: String) derives Schema, JsonCodec

final case class CardLaunch(
    workspace: String,
    allow: Chunk[CardPermission],
    model: Option[String] = None,
    worktree: Option[CardWorktree] = None,
    resume: Option[String] = None,
) derives Schema,
      JsonCodec

final case class CardOpened(
    session: String,
    effective: Chunk[CardPermission],
    dropped: Chunk[CardPermission],
    state: CardState,
    model: Option[String] = None,
    workspace: Option[String] = None,
    home: Option[String] = None,
    activity: Option[CardActivity] = None,
) derives Schema,
      JsonCodec
