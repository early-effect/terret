package terret.harness

import terret.event.Event
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy, SessionTools}
import terret.prompt.Prompt
import terret.session.{CheckpointReceipt, SessionId, SessionIndexError, TurnRef}
import terret.transcript.JournalBound
import terret.workspace.Workspace
import zio.{Chunk, IO, Scope, UIO, ZIO}

import scala.annotation.unused

trait Harness:
  def key: HarnessKey
  def capabilities: HarnessCapabilities
  def open(id: SessionId, request: SessionRequest): ZIO[Scope, HarnessFailure, HarnessSession]

  def attach(
      @unused id: SessionId,
      @unused request: SessionRequest,
      @unused ref: ContinuationRef,
  ): ZIO[Scope, HarnessFailure, HarnessSession] =
    ZIO.fail(HarnessFailure.Unsupported(HarnessFeature.Continuation))

  /** The continuation will not be resumed. Release whatever this harness stored for it. */
  def release(ref: ContinuationRef): UIO[Unit]
end Harness

trait HarnessSession:
  def model: Option[ModelKey]

  /** The reference at admission. A turn can advance it through its `TurnOutput`. */
  def continuation: SavedContinuation

  /** Transfers provisional resources after publication. Implement this as an infallible local state update. */
  def commitAdmission(@unused receipt: CheckpointReceipt): UIO[Unit] = ZIO.unit
  def prepare(ref: TurnRef, prompt: Prompt, output: TurnOutput): ZIO[Scope, HarnessFailure, HarnessTurn]

  def hydrate(@unused mode: HydrationMode): ZIO[Scope, HarnessFailure, Chunk[Event.Output]] =
    ZIO.fail(HarnessFailure.Unsupported(HarnessFeature.HistoryReplay))

  def checkRetirement: ZIO[Scope, HarnessFailure, Unit] = ZIO.unit

  /** Stop this session's provider child, then release its continuation. The journal stays. */
  def release: UIO[Unit]
end HarnessSession

/** A prepared turn executes once. Stop signals this turn; closing its scope joins its resources. */
trait HarnessTurn:
  def stop: UIO[Unit]
  def run: IO[TurnFailure, HarnessOutcome]

trait TurnOutput:
  def emit(event: Event.Output): UIO[Unit]
  def checkpoint(ref: ContinuationRef): IO[TurnFailure, CheckpointReceipt]

enum HarnessOutcome:
  case Completed, Cancelled
  case Failed(failure: HarnessFailure)

enum TurnFailure:
  case Adapter(failure: HarnessFailure)
  case Checkpoint(error: SessionIndexError)

enum HydrationMode:
  case Stage(bound: JournalBound)
  case Discard

final case class SessionRequest(
    workspace: Workspace,
    ceiling: Ceiling,
    policy: PermissionPolicy,
    model: Option[ModelKey],
    tools: SessionTools,
):
  def validate(capabilities: HarnessCapabilities): IO[HarnessFailure, Unit] =
    import HarnessFeature as Feature
    if capabilities.execution == ExecutionSupport.TrustedOnly &&
      (policy != PermissionPolicy.Inherit || ceiling != Ceiling.all)
    then ZIO.fail(HarnessFailure.Unsupported(Feature.RestrictedExecution))
    else if capabilities.model == ModelSelection.DefaultOnly && model.nonEmpty then
      ZIO.fail(HarnessFailure.Unsupported(Feature.ModelSelection))
    else if capabilities.tools == ToolSelection.DefaultsOnly && tools != SessionTools.Unset then
      ZIO.fail(HarnessFailure.Unsupported(Feature.ToolSelection))
    else ZIO.unit

final case class HarnessCapabilities(
    execution: ExecutionSupport,
    model: ModelSelection,
    tools: ToolSelection,
    continuation: ContinuationSupport,
    replay: ReplaySupport,
)

enum ExecutionSupport:
  case TrustedOnly, Restricted

enum ModelSelection:
  case DefaultOnly, Selectable

enum ToolSelection:
  case DefaultsOnly, Selectable

enum ContinuationSupport:
  case ProcessLocal, Durable

enum ReplaySupport:
  case RetainedOnly, Provider

enum HarnessFeature:
  case RestrictedExecution, ModelSelection, ToolSelection, Continuation, HistoryReplay
