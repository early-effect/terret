package terret.mcp

import heddle.Schema
import terret.activity.ActivityKind
import terret.event.{Event, TurnOutcome}
import terret.mcp.given
import terret.redact.Redact
import terret.error.TerretError
import terret.git.WorktreeError
import terret.find.{CallError, EmbeddingProblem, FetchProblem, FindError}
import terret.github.{GhError, GhProblem}
import terret.harness.{
  ContinuationSupport,
  ExecutionSupport,
  HarnessCapabilities,
  HarnessFailure,
  HarnessFeature,
  ModelSelection,
  ProtocolFault,
  ReplaySupport,
  ToolSelection,
}
import terret.model.CatalogError
import terret.permission.Permission
import terret.session.{SessionIndexError, SessionState}
import terret.workspace.WorkspaceError
import zio.json.*
import zio.Chunk

given Schema[Permission]    = Schema.derived
given JsonCodec[Permission] = JsonCodec.derived

enum WorkspaceProblem derives Schema, JsonCodec:
  case Empty
  case Relative(raw: String)
  case Invalid(raw: String)

object WorkspaceProblem:
  def from(error: WorkspaceError): WorkspaceProblem =
    error match
      case WorkspaceError.Empty         => Empty
      case WorkspaceError.Relative(raw) => Relative(raw)
      case WorkspaceError.Invalid(raw)  => Invalid(raw)

enum WireFault derives Schema, JsonCodec:
  case Malformed
  case Adapter(message: String)
  // `data` contains compact JSON text; the RPC value may be any JSON type.
  case Rejected(code: Int, message: String, data: Option[String])
  case RestoreRejected(code: Int, message: String, data: Option[String])
  case Incomplete
  case Refused
  case PermissionDenied
  case TimedOut(phase: String)

object WireFault:
  def from(fault: ProtocolFault): WireFault =
    fault match
      case ProtocolFault.Malformed               => Malformed
      case ProtocolFault.Adapter(message)        => Adapter(message)
      case ProtocolFault.Rejected(reason)        => Rejected(reason.code, reason.message, reason.data.map(_.toJson))
      case ProtocolFault.RestoreRejected(reason) =>
        RestoreRejected(reason.code, reason.message, reason.data.map(_.toJson))
      case ProtocolFault.Incomplete       => Incomplete
      case ProtocolFault.Refused          => Refused
      case ProtocolFault.PermissionDenied => PermissionDenied
      case ProtocolFault.TimedOut(phase)  => TimedOut(phase.label)

enum WireHarnessFeature derives Schema, JsonCodec:
  case RestrictedExecution, ModelSelection, ToolSelection, Continuation, HistoryReplay

object WireHarnessFeature:
  def from(feature: HarnessFeature): WireHarnessFeature =
    feature match
      case HarnessFeature.RestrictedExecution => RestrictedExecution
      case HarnessFeature.ModelSelection      => ModelSelection
      case HarnessFeature.ToolSelection       => ToolSelection
      case HarnessFeature.Continuation        => Continuation
      case HarnessFeature.HistoryReplay       => HistoryReplay

enum WireFailure derives Schema, JsonCodec:
  case UnknownSession(id: String)
  case Cancelled
  case Exited(code: Int)
  case Protocol(fault: WireFault)
  case BadResume
  case Unsupported(feature: WireHarnessFeature)
  case SessionsUnreadable
  case SessionsUnwritable
  case SessionsMalformed

object WireFailure:
  def from(failure: HarnessFailure): WireFailure =
    failure match
      case HarnessFailure.UnknownSession(id)   => UnknownSession(id.value)
      case HarnessFailure.Cancelled            => Cancelled
      case HarnessFailure.Exited(code)         => Exited(code)
      case HarnessFailure.Protocol(fault)      => Protocol(WireFault.from(fault))
      case HarnessFailure.BadResume            => BadResume
      case HarnessFailure.Unsupported(feature) => Unsupported(WireHarnessFeature.from(feature))

  def checkpoint(error: SessionIndexError): WireFailure =
    error match
      case SessionIndexError.Unreadable => SessionsUnreadable
      case SessionIndexError.Unwritable => SessionsUnwritable
      case SessionIndexError.Malformed  => SessionsMalformed
end WireFailure

enum WireOutcome derives Schema, JsonCodec:
  case Completed
  case Cancelled
  case Failed(failure: WireFailure)

object WireOutcome:
  def from(outcome: TurnOutcome): WireOutcome =
    outcome match
      case TurnOutcome.Completed               => Completed
      case TurnOutcome.Cancelled               => Cancelled
      case TurnOutcome.Failed(error)           => Failed(WireFailure.from(error))
      case TurnOutcome.CheckpointFailed(error) => Failed(WireFailure.checkpoint(error))

enum WireState derives Schema, JsonCodec:
  case Opening
  case Open
  case Running
  case Settled(outcome: WireOutcome)

object WireState:
  def from(state: SessionState): WireState =
    state match
      case SessionState.Opening          => Opening
      case SessionState.Open             => Open
      case SessionState.Running          => Running
      case SessionState.Settled(outcome) => Settled(WireOutcome.from(outcome))

enum WireEvent derives Schema, JsonCodec:
  case Assistant(text: String)
  case Thought(text: String)
  case ToolStarted(id: String, name: String, input: String)
  case ToolUpdated(id: String, name: String, input: String)
  case Plan(steps: Chunk[String])
  case Refused(call: String, name: String, reason: String)
  case TurnFinished(outcome: WireOutcome)
  case SteerQueued(actor: String, item: String, text: String, at: String)
  case SteerSent(actor: String, text: String, at: String)
  case TurnCancelled(actor: String, at: String)
  case SessionResumed(actor: String, at: String)
  case SessionOpened(actor: String, workspace: String, model: Option[String], at: String)
  case Pushed(branch: String, sha: String)
  case Stalled(summary: String, at: String)
  case Progress(summary: String, at: String)
  case Activity(
      id: String,
      parent: String,
      kind: ActivityKind,
      call: Option[String],
      name: Option[String],
      status: Option[String],
      text: String,
      at: String,
  )

object WireEvent:
  def from(event: Event): WireEvent =
    event match
      case Event.Assistant(text)   => Assistant(Redact.text(text))
      case Event.Thought(text)     => Thought(Redact.text(text))
      case Event.ToolStarted(call) =>
        ToolStarted(call.id.value, Redact.text(call.name.value), Redact.text(call.input.toJson))
      case Event.ToolUpdated(call) =>
        ToolUpdated(call.id.value, Redact.text(call.name.value), Redact.text(call.input.toJson))
      case Event.Plan(steps)                 => Plan(steps.map(step => Redact.text(step.text)))
      case Event.Refused(call, name, reason) =>
        Refused(call, Redact.text(name), Redact.text(reason))
      // The export keeps the Refused shape. The milestone kind is Refused.
      case Event.SandboxDenied(call, operation, path, command) =>
        Refused(call, Redact.text(command), Redact.text(s"Sandbox refused $operation of $path"))
      case Event.TurnFinished(outcome)              => TurnFinished(WireOutcome.from(outcome))
      case Event.SteerQueued(actor, item, text, at) =>
        SteerQueued(actor, item, Redact.text(text), at.toString)
      case Event.SteerSent(actor, text, at)                 => SteerSent(actor, Redact.text(text), at.toString)
      case Event.TurnCancelled(actor, at)                   => TurnCancelled(actor, at.toString)
      case Event.SessionResumed(actor, at)                  => SessionResumed(actor, at.toString)
      case Event.SessionOpened(actor, workspace, model, at) =>
        SessionOpened(actor, workspace, model, at.toString)
      case Event.Pushed(branch, sha)   => Pushed(Redact.text(branch), Redact.text(sha))
      case Event.Stalled(summary, at)  => Stalled(Redact.text(summary), at.toString)
      case Event.Progress(summary, at) => Progress(Redact.text(summary), at.toString)

  def activity(event: terret.activity.ActivityEvent): WireEvent =
    Activity(
      event.id,
      event.parent,
      event.kind,
      event.call,
      event.name.map(Redact.text),
      event.status,
      Redact.text(event.text),
      event.at.toString,
    )
end WireEvent

enum WireGhProblem derives Schema, JsonCodec:
  case Limit(value: Int)
  case Number(value: Int)
  case Run(value: Long)
  case Title
  case Body
  case Branch(raw: String)
  case Detached
  case GitDir
  case Main
  case DefaultBranch
  case Protected
  case NotFastForward
  case Force
  case Lookup(detail: String)
  case Unresolved(detail: String)
  case Formatted
  case Repo
  case Origin
  case NotAllowed
  case Sha

enum JobFailure derives Schema, JsonCodec:
  case WorkspaceDenied(workspace: String, root: String)
  case WorkspaceInvalid(problem: WorkspaceProblem)
  case UnknownSession(id: String)
  case Busy(id: String)
  case EmptySession
  case BadCursor
  case BadLatest
  case Harness(failure: WireFailure)
  case UnknownModel(name: String, known: Chunk[String])
  case ModelsUnreadable(path: String)
  case ModelsMalformed(path: String, diagnostic: String)
  case EmptyQuery
  case BadLimit
  case NotCallable
  case NotGranted(server: String, tool: String)
  case UnknownServer(server: String)
  case BadArguments
  case BadTool
  case ToolUnavailable(detail: String)
  case GhDenied(grant: String, op: String, message: String)
  case GhRejected(problem: WireGhProblem, message: String)
  case GhFailed(code: Int, detail: String)
  case GhUnavailable
  case GhTooLarge
  case WorktreeRefused(problem: WireWorktree)
  case WorktreeFailed
  case WorktreePruneFailed
  case BadResume
  case Stopping
  case Closed(id: String)
  case Retired(id: String)
  case Revoked(id: String)
  case SessionsUnreadable
  case SessionsUnwritable
  case SessionsMalformed
  case CatalogUnreadable
  case CatalogUnwritable
  case CatalogMalformed
  case CatalogRejected

object JobFailure:
  def from(error: TerretError): JobFailure =
    error match
      case TerretError.WorkspaceDenied(workspace, root) =>
        WorkspaceDenied(workspace.path.toString, root.path.toString)
      case TerretError.WorkspaceInvalid(problem) => WorkspaceInvalid(WorkspaceProblem.from(problem))
      case TerretError.UnknownSession(id)        => UnknownSession(id.value)
      case TerretError.Busy(id)                  => Busy(id.value)
      case TerretError.Harness(failure)          => Harness(WireFailure.from(failure))
      case TerretError.UnknownModel(name, known) => UnknownModel(name, known)
      case TerretError.Models(error)             =>
        error match
          case CatalogError.Unreadable(path)            => ModelsUnreadable(path)
          case CatalogError.Malformed(path, diagnostic) => ModelsMalformed(path, diagnostic.message)
      case TerretError.Worktree(error)            => worktree(error)
      case TerretError.BadResume                  => BadResume
      case TerretError.Closed                     => Stopping
      case TerretError.SessionClosed(id, closure) =>
        closure match
          case terret.session.SessionClosure.Revoked  => Revoked(id.value)
          case terret.session.SessionClosure.Shutdown => Closed(id.value)
          case terret.session.SessionClosure.Retired  => Retired(id.value)
      case TerretError.Sessions(error) =>
        error match
          case SessionIndexError.Unreadable => SessionsUnreadable
          case SessionIndexError.Unwritable => SessionsUnwritable
          case SessionIndexError.Malformed  => SessionsMalformed

  private def worktree(error: WorktreeError): JobFailure =
    error match
      case WorktreeError.Failed           => WorktreeFailed
      case WorktreeError.PruneFailed      => WorktreePruneFailed
      case WorktreeError.NoRoot           => WorktreeRefused(WireWorktree.NoRoot)
      case WorktreeError.NotRepository    => WorktreeRefused(WireWorktree.NotRepository)
      case WorktreeError.BadBranch        => WorktreeRefused(WireWorktree.BadBranch)
      case WorktreeError.BadBase          => WorktreeRefused(WireWorktree.BadBase)
      case WorktreeError.Protected        => WorktreeRefused(WireWorktree.Protected)
      case WorktreeError.Occupied         => WorktreeRefused(WireWorktree.Occupied)
      case WorktreeError.BranchTaken      => WorktreeRefused(WireWorktree.BranchTaken)
      case WorktreeError.Escaped          => WorktreeRefused(WireWorktree.Escaped)
      case WorktreeError.MissingBase      => WorktreeRefused(WireWorktree.MissingBase)
      case WorktreeError.Detached         => WorktreeRefused(WireWorktree.Detached)
      case WorktreeError.InvalidRoot(_)   => WorktreeRefused(WireWorktree.InvalidRoot)
      case WorktreeError.NotManaged       => WorktreeRefused(WireWorktree.NotManaged)
      case WorktreeError.WrongRepository  => WorktreeRefused(WireWorktree.WrongRepository)
      case WorktreeError.MainWorktree     => WorktreeRefused(WireWorktree.MainWorktree)
      case WorktreeError.NestedCheckout   => WorktreeRefused(WireWorktree.NestedCheckout)
      case WorktreeError.AddIncomplete    => WorktreeRefused(WireWorktree.AddIncomplete)
      case WorktreeError.Dirty            => WorktreeRefused(WireWorktree.Dirty)
      case WorktreeError.Locked           => WorktreeRefused(WireWorktree.Locked)
      case WorktreeError.UnsafeGitConfig  => WorktreeRefused(WireWorktree.UnsafeGitConfig)
      case WorktreeError.InUse            => WorktreeRefused(WireWorktree.InUse)
      case WorktreeError.RetirementFailed => WorktreeRefused(WireWorktree.RetirementFailed)

  def fromFind(error: FindError): JobFailure =
    error match
      case FindError.EmptyQuery     => EmptyQuery
      case FindError.NonPositive(_) => BadLimit
      case other                    => ToolUnavailable(detail(other))

  def fromCall(error: CallError): JobFailure =
    error match
      case CallError.NotCallable              => NotCallable
      case CallError.NotGranted(server, tool) => NotGranted(server.value, tool.value)
      case CallError.UnknownServer(server)    => UnknownServer(server.value)
      case CallError.BadTool                  => BadTool
      case CallError.BadArguments             => BadArguments
      case CallError.Unavailable(detail)      => ToolUnavailable(detail)

  def fromGh(error: GhError): JobFailure =
    error match
      case GhError.NotGranted(grant, op) =>
        GhDenied(grant.name, op, s"$op needs a gh ${grant.name} grant in terret.gh")
      case GhError.BadRequest(problem)  => GhRejected(wireProblem(problem), problem.message)
      case GhError.Failed(code, detail) => GhFailed(code, detail)
      case GhError.Unavailable          => GhUnavailable
      case GhError.TooLarge             => GhTooLarge

  private def wireProblem(problem: GhProblem): WireGhProblem =
    problem match
      case GhProblem.Limit(value)       => WireGhProblem.Limit(value)
      case GhProblem.Number(value)      => WireGhProblem.Number(value)
      case GhProblem.Run(value)         => WireGhProblem.Run(value)
      case GhProblem.Title              => WireGhProblem.Title
      case GhProblem.Body               => WireGhProblem.Body
      case GhProblem.Branch(raw)        => WireGhProblem.Branch(raw)
      case GhProblem.Detached           => WireGhProblem.Detached
      case GhProblem.GitDir             => WireGhProblem.GitDir
      case GhProblem.Main               => WireGhProblem.Main
      case GhProblem.DefaultBranch      => WireGhProblem.DefaultBranch
      case GhProblem.Protected          => WireGhProblem.Protected
      case GhProblem.NotFastForward     => WireGhProblem.NotFastForward
      case GhProblem.Force              => WireGhProblem.Force
      case GhProblem.Lookup(detail)     => WireGhProblem.Lookup(detail)
      case GhProblem.Unresolved(detail) => WireGhProblem.Unresolved(detail)
      case GhProblem.Formatted          => WireGhProblem.Formatted
      case GhProblem.Repo               => WireGhProblem.Repo
      case GhProblem.Origin             => WireGhProblem.Origin
      case GhProblem.NotAllowed         => WireGhProblem.NotAllowed
      case GhProblem.Sha                => WireGhProblem.Sha

  /** Diagnostic text. Callers do not branch on it. */
  private def detail(error: FindError): String =
    error match
      case FindError.EmptyQuery                 => "empty query"
      case FindError.HomeUnavailable            => "model home unavailable"
      case FindError.ModelMissing(paths)        => paths.map(_.toString).mkString(",")
      case FindError.DimMismatch(left, right)   => s"dims $left $right"
      case FindError.ModelMismatch(left, right) => s"models $left $right"
      case FindError.Degenerate                 => "degenerate vector"
      case FindError.NonPositive(limit)         => s"limit $limit"
      case FindError.Storage(text)              => text
      case FindError.Remote(text)               => text
      case FindError.Fetch(url, problem)        => s"$url ${fetch(problem)}"
      case FindError.Embedding(problem)         => embedding(problem)

  private def fetch(problem: FetchProblem): String =
    problem match
      case FetchProblem.Status(code)      => s"status $code"
      case FetchProblem.Unavailable(text) => text

  private def embedding(problem: EmbeddingProblem): String =
    problem match
      case EmbeddingProblem.Shape           => "shape"
      case EmbeddingProblem.Tokenizer(text) => text
      case EmbeddingProblem.Runtime(text)   => text
end JobFailure

final case class OpenWorktree(branch: String, base: String) derives Schema, JsonCodec

final case class RemoveWorktreeJob(repository: String, workspace: String, force: Option[Boolean] = None)
    derives Schema,
      JsonCodec

final case class RemovedWorktree(workspace: String) derives Schema, JsonCodec

enum WireWorktree derives Schema, JsonCodec:
  case NoRoot
  case NotRepository
  case BadBranch
  case BadBase
  case Protected
  case Occupied
  case BranchTaken
  case Escaped
  case MissingBase
  case Detached
  case Failed
  case InvalidRoot
  case NotManaged
  case WrongRepository
  case MainWorktree
  case NestedCheckout
  case AddIncomplete
  case Dirty
  case Locked
  case UnsafeGitConfig
  case InUse
  case RetirementFailed

final case class OpenJob(
    workspace: String,
    allow: Chunk[Permission],
    model: Option[String] = None,
    worktree: Option[OpenWorktree] = None,
    resume: Option[String] = None,
) derives Schema,
      JsonCodec

final case class RunJob(session: String, prompt: String) derives Schema, JsonCodec

final case class SessionJob(session: String) derives Schema, JsonCodec

final case class ExportJob(
    session: String,
    after: Option[Long] = None,
    milestones: Option[Boolean] = None,
    latest: Option[Int] = None,
) derives Schema,
      JsonCodec

enum WireClosure derives Schema, JsonCodec:
  case Shutdown
  case Revoked
  case Retired

object WireClosure:
  def from(closure: terret.session.SessionClosure): WireClosure =
    closure match
      case terret.session.SessionClosure.Shutdown => Shutdown
      case terret.session.SessionClosure.Revoked  => Revoked
      case terret.session.SessionClosure.Retired  => Retired

final case class ListedSession(
    session: String,
    state: WireState,
    workspace: String,
    origin: Option[String],
    createdAt: String,
    activeAt: String,
    closure: Option[WireClosure],
) derives Schema,
      JsonCodec

final case class ListSessionsJob() derives Schema, JsonCodec

final case class InspectJob() derives Schema, JsonCodec

enum WireExecution derives Schema, JsonCodec:
  case TrustedOnly, Restricted

object WireExecution:
  def from(value: ExecutionSupport): WireExecution =
    value match
      case ExecutionSupport.TrustedOnly => TrustedOnly
      case ExecutionSupport.Restricted  => Restricted

enum WireModelSelection derives Schema, JsonCodec:
  case DefaultOnly, Selectable

object WireModelSelection:
  def from(value: ModelSelection): WireModelSelection =
    value match
      case ModelSelection.DefaultOnly => DefaultOnly
      case ModelSelection.Selectable  => Selectable

enum WireToolSelection derives Schema, JsonCodec:
  case DefaultsOnly, Selectable

object WireToolSelection:
  def from(value: ToolSelection): WireToolSelection =
    value match
      case ToolSelection.DefaultsOnly => DefaultsOnly
      case ToolSelection.Selectable   => Selectable

enum WireContinuation derives Schema, JsonCodec:
  case ProcessLocal, Durable

object WireContinuation:
  def from(value: ContinuationSupport): WireContinuation =
    value match
      case ContinuationSupport.ProcessLocal => ProcessLocal
      case ContinuationSupport.Durable      => Durable

enum WireReplay derives Schema, JsonCodec:
  case RetainedOnly, Provider

object WireReplay:
  def from(value: ReplaySupport): WireReplay =
    value match
      case ReplaySupport.RetainedOnly => RetainedOnly
      case ReplaySupport.Provider     => Provider

final case class Inspected(
    execution: WireExecution,
    model: WireModelSelection,
    tools: WireToolSelection,
    continuation: WireContinuation,
    replay: WireReplay,
) derives Schema,
      JsonCodec

object Inspected:
  def from(capabilities: HarnessCapabilities): Inspected =
    Inspected(
      WireExecution.from(capabilities.execution),
      WireModelSelection.from(capabilities.model),
      WireToolSelection.from(capabilities.tools),
      WireContinuation.from(capabilities.continuation),
      WireReplay.from(capabilities.replay),
    )

final case class CloseJob(session: String) derives Schema, JsonCodec

final case class ClosedView(session: String, closure: WireClosure) derives Schema, JsonCodec

final case class Opened(
    session: String,
    effective: Chunk[Permission],
    dropped: Chunk[Permission],
    state: WireState,
    model: Option[String] = None,
    workspace: Option[String] = None,
) derives Schema,
      JsonCodec

final case class RunAccepted(session: String, state: WireState) derives Schema, JsonCodec

final case class StatusView(session: String, state: WireState) derives Schema, JsonCodec

final case class Log(
    session: String,
    events: Chunk[WireEvent],
    cursor: Option[Long],
    state: WireState,
) derives Schema,
      JsonCodec

final case class Stopped(session: String) derives Schema, JsonCodec

final case class FindJob(query: String, k: Int) derives Schema, JsonCodec

final case class CallJob(
    server: Option[String] = None,
    tool: String,
    arguments: String,
) derives Schema,
      JsonCodec

final case class FoundTool(server: String, tool: String, description: String) derives Schema, JsonCodec

enum WireEnable derives Schema, JsonCodec:
  case AddGrant(entry: String)
  case DefineServer(server: String)

final case class WithheldTool(server: String, tool: String, enable: WireEnable) derives Schema, JsonCodec

enum WireHint derives Schema, JsonCodec:
  case NoGrants

final case class Found(
    hits: Chunk[FoundTool],
    withheld: Chunk[WithheldTool],
    hint: Option[WireHint],
) derives Schema,
      JsonCodec

final case class Called(text: String) derives Schema, JsonCodec
