package terret.grok

import terret.Terret
import terret.config.TerretConfig
import terret.event.{Event, TurnOutcome}
import terret.harness.*
import terret.hooks.Hooks
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy, SessionTools}
import terret.prompt.Prompt
import terret.session.{CheckpointReceipt, SessionId, TurnRef}
import terret.workspace.Workspace
import zio.{Chunk, IO, Ref, Scope, UIO, ZIO}

private[grok] object AdapterFixture:
  val publicId: SessionId = SessionId("terret-fixture")

  def local(
      workspace: Workspace,
      ceiling: Ceiling = Ceiling.closed,
      policy: PermissionPolicy = PermissionPolicy.Closed,
      model: Option[ModelKey] = None,
      tools: SessionTools = SessionTools.Unset,
  ): SessionRequest = SessionRequest(workspace, ceiling, policy, model, tools)

  def trusted(workspace: Workspace): SessionRequest = local(workspace, Ceiling.all, PermissionPolicy.Inherit)

  def server(harness: Harness, policy: PermissionPolicy = PermissionPolicy.Closed): ZIO[Scope, Nothing, Terret] =
    Terret.make(harness, TerretConfig(policy, None), Hooks.identity)

  def provider(session: HarnessSession, config: GrokConfig): IO[HarnessFailure, GrokContinuation] =
    session.continuation match
      case SavedContinuation.Saved(ref) => ZIO.fromEither(GrokContinuation.decode(ref, config))
      case SavedContinuation.Pending | SavedContinuation.ProcessLocal => ZIO.fail(HarnessFailure.BadResume)

  def prior(remote: String): IO[HarnessFailure, ContinuationRef] =
    ZIO
      .fromEither(
        ContinuationRef
          .from(GrokContinuation.key, 0, s"""{"sessionId":"$remote","history":"${GrokHomeSpec.historyId}"}""")
      )
      .orElseFail(HarnessFailure.BadResume)

  final case class Prepared(turn: HarnessTurn, output: Ref[Chunk[Event.Output]]):
    def collect: IO[TurnFailure, Chunk[Event]] =
      turn.run.flatMap { result =>
        val terminal = result match
          case HarnessOutcome.Completed     => TurnOutcome.Completed
          case HarnessOutcome.Cancelled     => TurnOutcome.Cancelled
          case HarnessOutcome.Failed(error) => TurnOutcome.Failed(error)
        output.get.map(events => (events: Chunk[Event]) :+ Event.TurnFinished(terminal))
      }

  def prepare(
      session: HarnessSession,
      prompt: Prompt,
      id: SessionId = publicId,
      observe: Event.Output => UIO[Unit] = _ => ZIO.unit,
  ): ZIO[Scope, HarnessFailure, Prepared] =
    for
      recorded <- Ref.make(Chunk.empty[Event.Output])
      output = new TurnOutput:
        def emit(event: Event.Output): UIO[Unit] = recorded.update(_ :+ event) *> observe(event)
        def checkpoint(ref: ContinuationRef): IO[TurnFailure, CheckpointReceipt] =
          ZIO.succeed(CheckpointReceipt.ProcessLocal)
      turn <- session.prepare(TurnRef(id, 1L), prompt, output)
    yield Prepared(turn, recorded)

  def collect(session: HarnessSession, prompt: Prompt): IO[HarnessFailure, Chunk[Event]] =
    ZIO.scoped(prepare(session, prompt).flatMap(prepared => adapter(prepared.collect)))

  def adapter[A](effect: IO[TurnFailure, A]): IO[HarnessFailure, A] =
    effect.catchAll {
      case TurnFailure.Adapter(failure) => ZIO.fail(failure)
      case TurnFailure.Checkpoint(_)    => ZIO.dieMessage("unexpected checkpoint failure")
    }
end AdapterFixture
