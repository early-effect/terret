package terret.card

import heddle.Schema
import zio.Chunk
import zio.json.*

/** The launch tool's JSON, as the view reads it. The case names match `terret.mcp`'s wire, so a host's `open` result
  * decodes here. This module does not import the server.
  */
enum CardPermission derives Schema, JsonCodec:
  case ReadWorkspace, WriteWorkspace, RunCommands, Network, SpawnSubagents, GitHubRead, GitHubWrite

enum CardFault derives Schema, JsonCodec:
  case Malformed
  case Adapter(message: String)
  case Rejected(code: Int)
  case RestoreRejected(code: Int)
  case Incomplete
  case Refused
  case PermissionDenied
  case TimedOut(phase: String)

enum CardHarnessFeature derives Schema, JsonCodec:
  case RestrictedExecution, ModelSelection, ToolSelection, Continuation, HistoryReplay

enum CardFailure derives Schema, JsonCodec:
  case UnknownSession(id: String)
  case Cancelled
  case Exited(code: Int)
  case Protocol(fault: CardFault)
  case Unsupported(feature: CardHarnessFeature)
  case BadResume, SessionsUnreadable, SessionsUnwritable, SessionsMalformed

enum CardOutcome derives Schema, JsonCodec:
  case Completed
  case Cancelled
  case Failed(failure: CardFailure)

enum CardState derives Schema, JsonCodec:
  case Open
  case Running
  case Settled(outcome: CardOutcome)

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
) derives Schema,
      JsonCodec

/** The card's cancel call. The case names match the server's `SessionJob` and `Stopped`. */
final case class CardStop(session: String) derives Schema, JsonCodec

final case class CardStopped(session: String) derives Schema, JsonCodec
