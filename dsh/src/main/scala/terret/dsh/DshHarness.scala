package terret.dsh

import heddle.LinePipe
import terret.harness.{
  ContinuationRef,
  ContinuationSupport,
  ExecutionSupport,
  Harness,
  HarnessCapabilities,
  HarnessFailure,
  HarnessKey,
  HarnessOutcome,
  HarnessSession,
  HarnessTurn,
  ModelSelection,
  ProtocolFault,
  ReplaySupport,
  SavedContinuation,
  SessionRequest,
  ToolSelection,
  TurnFailure,
  TurnOutput,
}
import terret.model.ModelKey
import terret.prompt.Prompt
import terret.session.{SessionId, TurnRef}
import terret.workspace.Workspace
import zio.{Exit, IO, Promise, Ref, Scope, UIO, ULayer, ZIO, ZLayer}

final class DshHarness private (config: DshConfig, spawner: Spawner) extends Harness:
  val key: HarnessKey = HarnessKey("dsh")

  val capabilities: HarnessCapabilities = HarnessCapabilities(
    ExecutionSupport.TrustedOnly,
    ModelSelection.DefaultOnly,
    ToolSelection.DefaultsOnly,
    ContinuationSupport.ProcessLocal,
    ReplaySupport.RetainedOnly,
  )

  def release(ref: ContinuationRef): UIO[Unit] = ZIO.unit

  def open(id: SessionId, request: SessionRequest): ZIO[Scope, HarnessFailure, HarnessSession] =
    for
      _        <- request.validate(capabilities)
      lifetime <- ZIO.scope
      remote   <- Ref.make(Option.empty[String])
    yield Session(request.workspace, lifetime, remote)

  private final class Session(workspace: Workspace, lifetime: Scope, remote: Ref[Option[String]])
      extends HarnessSession:
    val model: Option[ModelKey]         = None
    val continuation: SavedContinuation = SavedContinuation.ProcessLocal
    def release: UIO[Unit]              = ZIO.unit

    def prepare(ref: TurnRef, prompt: Prompt, output: TurnOutput): ZIO[Scope, HarnessFailure, HarnessTurn] =
      // A lone "-" is headless's stdin marker; there is no stdin task source for a turn.
      if prompt.text == "-" then ZIO.fail(HarnessFailure.Protocol(ProtocolFault.Malformed))
      else
        for
          owner   <- ZIO.acquireRelease(lifetime.fork)(_.close(Exit.unit))
          start   <- Promise.make[Nothing, Unit]
          stopped <- Promise.make[Nothing, Unit]
          cancel  = ZIO.succeed(HarnessOutcome.Cancelled)
          execute = ZIO.ifZIO(stopped.isDone)(cancel, drive(workspace, prompt, remote, output))
          fiber <- (start.await *> execute.raceFirst(stopped.await *> cancel)).interruptible.forkIn(owner)
        yield new HarnessTurn:
          def stop: UIO[Unit]                      = stopped.succeed(()).unit
          def run: IO[TurnFailure, HarnessOutcome] =
            (start.succeed(()) *> fiber.join).mapError(TurnFailure.Adapter(_)).onInterrupt(stop)
  end Session

  private def drive(
      workspace: Workspace,
      prompt: Prompt,
      remote: Ref[Option[String]],
      output: TurnOutput,
  ): IO[HarnessFailure, HarnessOutcome] =
    ZIO.scoped {
      ZIO.uninterruptibleMask { restore =>
        for
          expected <- remote.get
          argv = Launch.argv(config, prompt, expected)
          process <- Scope.make
          readers <- Scope.make
          // Shutdown releases parked process I/O before the reader scope joins its fibers.
          _     <- ZIO.addFinalizer(process.close(Exit.unit).ensuring(readers.close(Exit.unit)))
          child <- restore(process.extend(spawner.spawn(argv.command, argv.args, workspace)))
          _     <- restore(Spawner.drain(child.stderr)).forkIn(readers)
          pipe = LinePipe.streams(child.stdout, child.stdin)
          read <- restore(DshTurn.run(pipe, child.exit, remote, output)).forkIn(readers)
          done <- restore(read.join)
        yield done
      }
    }
end DshHarness

object DshHarness:
  def make(config: DshConfig, spawner: Spawner): DshHarness = DshHarness(config, spawner)

  def layer(config: DshConfig): ULayer[Harness] = ZLayer.succeed[Harness](make(config, Spawner.jdk))
end DshHarness
