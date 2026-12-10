package terret.memory

import terret.event.{Event, TurnOutcome}
import terret.harness.*
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy, SessionTools}
import terret.prompt.Prompt
import terret.session.{SessionId, TurnRef}
import terret.transcript.Retain
import terret.workspace.Workspace
import zio.stream.ZStream
import zio.{Chunk, IO, Promise, Ref, Scope, UIO, ZIO, ZLayer}

final case class Script(onPrompt: (SessionId, Prompt) => ZStream[Any, HarnessFailure, Event])

object Script:
  val echo: Script = Script: (_, prompt) =>
    ZStream(Event.Assistant(prompt.text), Event.TurnFinished(TurnOutcome.Completed))

final case class Applied(
    workspace: Workspace,
    ceiling: Ceiling,
    policy: PermissionPolicy,
    model: Option[ModelKey],
    tools: SessionTools,
)

final class InMemory private (
    sessions: Ref[Map[SessionId, Applied]],
    cancelledIds: Ref[Chunk[SessionId]],
    script: Script,
) extends Harness:
  val key: HarnessKey                   = HarnessKey("memory")
  val capabilities: HarnessCapabilities = HarnessCapabilities(
    ExecutionSupport.Restricted,
    ModelSelection.Selectable,
    ToolSelection.Selectable,
    ContinuationSupport.Durable,
    ReplaySupport.RetainedOnly,
  )

  def cancelled: UIO[Chunk[SessionId]] = cancelledIds.get

  def applied(id: SessionId): IO[HarnessFailure, Applied] =
    sessions.get.flatMap(rows => ZIO.fromOption(rows.get(id)).orElseFail(HarnessFailure.UnknownSession(id)))

  def open(id: SessionId, request: SessionRequest): ZIO[Scope, HarnessFailure, HarnessSession] =
    ZIO
      .fromEither(ContinuationRef.from(key, 1, id.value))
      .orElseFail(HarnessFailure.BadResume)
      .flatMap(ref => bind(id, request, ref))

  def release(ref: ContinuationRef): UIO[Unit] = ZIO.unit

  override def attach(
      id: SessionId,
      request: SessionRequest,
      ref: ContinuationRef,
  ): ZIO[Scope, HarnessFailure, HarnessSession] =
    if ref.harness == key && ref.version == 1 && ref.payload == id.value then bind(id, request, ref)
    else ZIO.fail(HarnessFailure.BadResume)

  private def bind(id: SessionId, request: SessionRequest, ref: ContinuationRef): ZIO[Scope, Nothing, HarnessSession] =
    val applied = Applied(request.workspace, request.ceiling, request.policy, request.model, request.tools)
    ZIO.acquireRelease(sessions.update(_.updated(id, applied)))(_ => sessions.update(_.removed(id))).as {
      new HarnessSession:
        def model: Option[ModelKey]         = request.model
        def continuation: SavedContinuation = SavedContinuation.Saved(ref)
        def release: UIO[Unit]              = ZIO.unit
        def prepare(turn: TurnRef, prompt: Prompt, output: TurnOutput): ZIO[Scope, HarnessFailure, HarnessTurn] =
          for
            gate    <- Promise.make[Nothing, Unit]
            outcome <- Ref.make(Option.empty[HarnessOutcome])
          yield new HarnessTurn:
            def stop: UIO[Unit] = gate.succeed(()).flatMap { first =>
              cancelledIds.update(ids => if ids.contains(id) then ids else ids :+ id).when(first).unit
            }

            def run: IO[TurnFailure, HarnessOutcome] =
              def emit(event: Event): UIO[Unit] = event match
                case value: Event.Output                             => output.emit(value)
                case Event.TurnFinished(TurnOutcome.Completed)       => outcome.set(Some(HarnessOutcome.Completed))
                case Event.TurnFinished(TurnOutcome.Cancelled)       => outcome.set(Some(HarnessOutcome.Cancelled))
                case Event.TurnFinished(TurnOutcome.Failed(failure)) =>
                  outcome.set(Some(HarnessOutcome.Failed(failure)))
                case Event.TurnFinished(TurnOutcome.CheckpointFailed(_)) => ZIO.unit
                case _: (Event.SteerQueued | Event.SteerSent | Event.TurnCancelled | Event.SessionResumed |
                      Event.SessionOpened | Event.Pushed) =>
                  ZIO.unit
              Retain
                .coalesce(script.onPrompt(id, prompt).interruptWhen(gate.await))(emit)
                .runForeach(emit)
                .mapError(TurnFailure.Adapter(_)) *> outcome.get.zipWith(gate.isDone) { (found, stopped) =>
                found.getOrElse(if stopped then HarnessOutcome.Cancelled else HarnessOutcome.Completed)
              }
    }
  end bind
end InMemory

object InMemory:
  def make(script: Script): UIO[InMemory] =
    for
      sessions  <- Ref.make(Map.empty[SessionId, Applied])
      cancelled <- Ref.make(Chunk.empty[SessionId])
    yield InMemory(sessions, cancelled, script)

  def layer(script: Script): ZLayer[Any, Nothing, Harness] = ZLayer.fromZIO(make(script))
end InMemory
