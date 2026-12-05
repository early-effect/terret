package terret.grok

import heddle.LinePipe
import terret.harness.{HarnessFailure, ProtocolFault}
import zio.json.*
import zio.json.ast.Json
import zio.stm.{STM, TPromise, TQueue, TRef}
import zio.{Exit, IO, Scope, UIO, ZIO}

trait RpcPipe:
  def read: IO[HarnessFailure, Option[Json]]
  def write(json: Json): IO[HarnessFailure, Unit]
  def close: UIO[Unit]

object LineRpc:
  private val incomplete = HarnessFailure.Protocol(ProtocolFault.Incomplete)

  private[grok] def stdio(spawn: ZIO[Scope, SpawnError, Spawned]): ZIO[Scope, SpawnError, RpcPipe] =
    withChild(spawn) { (child, stop) =>
      make(LinePipe.streams(child.stdout, child.stdin), stop, Spawner.drain(child.stderr))
    }

  private[grok] def cli(spawn: ZIO[Scope, SpawnError, Spawned]): ZIO[Scope, SpawnError, CliOutput] =
    withChild(spawn) { (child, stop) =>
      for
        input <- Input.make
        _     <- pumps(input.terminate.commit, stop) {
          input.pump(LinePipe.streams(child.stdout, child.stdin)) :: Spawner.drain(child.stderr) :: Nil
        }
      yield CliOutput(input.read, child.exit)
    }

  private[grok] final case class CliOutput(
      read: IO[HarnessFailure, Option[String]],
      exit: IO[ProcessGroupExitError, Int],
  )

  private def withChild[A](spawn: ZIO[Scope, SpawnError, Spawned])(
      use: (Spawned, UIO[Unit]) => ZIO[Scope, Nothing, A]
  ): ZIO[Scope, SpawnError, A] =
    ZIO.uninterruptibleMask { restore =>
      for
        physical <- ZIO.scopeWith(_.fork)
        child    <- restore(physical.extend(spawn)).onExit {
          case Exit.Success(_) => ZIO.unit
          case failed          => physical.close(failed)
        }
        result <- use(child, physical.close(Exit.unit))
      yield result
    }

  def make(pipe: LinePipe, shutdown: UIO[Unit]): ZIO[Scope, Nothing, RpcPipe] =
    make(pipe, shutdown, ZIO.unit)

  private def make(pipe: LinePipe, shutdown: UIO[Unit], drain: UIO[Unit]): ZIO[Scope, Nothing, RpcPipe] =
    for
      input  <- Input.make
      output <- Output.make
      stop   <- pumps((output.terminate *> input.terminate).commit, shutdown)(
        input.pump(pipe) :: output.pump(pipe) :: drain :: Nil
      )
    yield new RpcPipe:
      def read: IO[HarnessFailure, Option[Json]] =
        input.read.flatMap {
          case None                       => ZIO.none
          case Some(line) if line.isBlank => read
          case Some(line)                 =>
            ZIO.fromEither(line.fromJson[Json]).mapBoth(_ => HarnessFailure.Protocol(ProtocolFault.Malformed), Some(_))
        }

      def write(json: Json): IO[HarnessFailure, Unit] = output.write(json.toJson)

      def close: UIO[Unit] = stop

  private def pumps(terminate: UIO[Unit], shutdown: UIO[Unit])(run: List[UIO[Unit]]): ZIO[Scope, Nothing, UIO[Unit]] =
    ZIO.uninterruptible {
      for
        workers <- Scope.make
        // Closing the physical channel releases blocking I/O before the worker scope joins its fibers.
        once <- (terminate *> shutdown).ensuring(workers.close(Exit.unit)).memoize
        stop = once.uninterruptible
        _ <- ZIO.addFinalizer(stop)
        _ <- ZIO.foreachDiscard(run)(_.interruptible.forkIn(workers))
      yield stop
    }

  private enum ReadState:
    case Open, Ended
    case Failed(failure: HarnessFailure)

  private final class Input(lines: TQueue[String], state: TRef[ReadState]):
    def read: IO[HarnessFailure, Option[String]] = lines.poll.flatMap {
      case Some(line) => STM.succeed(Some(line))
      case None       =>
        state.get.flatMap {
          case ReadState.Open            => STM.retry
          case ReadState.Ended           => STM.succeed(None)
          case ReadState.Failed(failure) => STM.fail(failure)
        }
    }.commit

    def terminate: STM[Nothing, Unit] = lines.takeAll *> state.set(ReadState.Ended)

    def pump(pipe: LinePipe): UIO[Unit] =
      def finish(terminal: ReadState): UIO[Unit] =
        state.update(current => if current == ReadState.Open then terminal else current).commit
      def readNext: UIO[Unit] =
        pipe.readLine.foldZIO(
          _ => finish(ReadState.Failed(incomplete)),
          {
            case Some(line) =>
              state.get
                .flatMap {
                  case ReadState.Open                        => lines.offer(line).as(true)
                  case ReadState.Ended | ReadState.Failed(_) => STM.succeed(false)
                }
                .commit
                .flatMap(more => readNext.when(more).unit)
            case None => finish(ReadState.Ended)
          },
        )
      readNext.ensuring(finish(ReadState.Failed(incomplete)))
  end Input

  private object Input:
    def make: UIO[Input] = (for
      lines <- TQueue.bounded[String](64)
      state <- TRef.make[ReadState](ReadState.Open)
    yield Input(lines, state)).commit

  private final case class Write(line: String, ack: TPromise[HarnessFailure, Unit])

  private enum WriteState:
    case Open(inFlight: Option[Write])
    case Closed

  private final class Output(writes: TQueue[Write], state: TRef[WriteState]):
    def write(line: String): IO[HarnessFailure, Unit] =
      for
        ack <- (for
          current <- state.get
          _       <- STM.fail(incomplete).when(current == WriteState.Closed)
          ack     <- TPromise.make[HarnessFailure, Unit]
          _       <- writes.offer(Write(line, ack))
        yield ack).commit
        _ <- ack.await.commit
      yield ()

    def terminate: STM[Nothing, Unit] =
      for
        previous <- state.getAndSet(WriteState.Closed)
        pending  <- writes.takeAll
        _        <- previous match
          case WriteState.Open(inFlight) => STM.foreachDiscard(inFlight.toList ++ pending)(_.ack.fail(incomplete))
          case WriteState.Closed         => STM.unit
      yield ()

    def pump(pipe: LinePipe): UIO[Unit] =
      def writeNext: UIO[Unit] = take.commit.flatMap {
        case None          => ZIO.unit
        case Some(writing) =>
          pipe.writeLine(writing.line).foldZIO(_ => ZIO.unit, _ => complete(writing).commit *> writeNext)
      }
      writeNext.ensuring(terminate.commit)

    private val take: STM[Nothing, Option[Write]] = state.get.flatMap {
      case WriteState.Closed  => STM.succeed(None)
      case WriteState.Open(_) => writes.take.tap(next => state.set(WriteState.Open(Some(next)))).map(Some(_))
    }

    private def complete(writing: Write): STM[Nothing, Unit] = state.get.flatMap {
      case WriteState.Closed  => STM.unit
      case WriteState.Open(_) => (state.set(WriteState.Open(None)) *> writing.ack.succeed(())).unit
    }
  end Output

  private object Output:
    def make: UIO[Output] = (for
      writes <- TQueue.bounded[Write](1)
      state  <- TRef.make[WriteState](WriteState.Open(None))
    yield Output(writes, state)).commit
end LineRpc
