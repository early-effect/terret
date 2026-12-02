package terret.grok

import heddle.LinePipe
import terret.harness.{HarnessFailure, ProtocolFault}
import zio.json.*
import zio.json.ast.Json
import zio.stm.{STM, TPromise, TQueue}
import zio.{IO, Scope, Task, UIO, ZIO}

trait RpcPipe:
  def read: IO[HarnessFailure, Option[Json]]
  def write(json: Json): IO[HarnessFailure, Unit]
  def close: UIO[Unit]

final class LineRpc private (pipe: LinePipe, shutdown: UIO[Unit]) extends RpcPipe:
  def read: IO[HarnessFailure, Option[Json]] =
    pipe.readLine.orElseSucceed(None).flatMap {
      case None                       => ZIO.none
      case Some(line) if line.isBlank => read
      case Some(line)                 =>
        ZIO.fromEither(line.fromJson[Json]).mapBoth(_ => HarnessFailure.Protocol(ProtocolFault.Malformed), Some(_))
    }

  def write(json: Json): IO[HarnessFailure, Unit] =
    pipe.writeLine(json.toJson).mapError(_ => HarnessFailure.Protocol(ProtocolFault.Incomplete))

  def close: UIO[Unit] = shutdown
end LineRpc

object LineRpc:
  def make(pipe: LinePipe, shutdown: UIO[Unit]): ZIO[Scope, Nothing, RpcPipe] =
    buffered(pipe).map(LineRpc(_, shutdown))

  // The blocking reader exits when the child is destroyed. A turn can interrupt its queue take first.
  private[grok] def buffered(pipe: LinePipe): ZIO[Scope, Nothing, LinePipe] =
    for
      lines <- TQueue.bounded[String](64).commit
      end   <- TPromise.make[Throwable, Option[String]].commit
      _     <- Spawner.interruptOnClose(pump(pipe, lines, end))
    yield new LinePipe:
      def readLine: Task[Option[String]] = lines.poll.flatMap {
        case Some(line) => STM.succeed(Some(line))
        case None       => end.await
      }.commit
      def writeLine(line: String): Task[Unit] = pipe.writeLine(line)

  private def pump(pipe: LinePipe, lines: TQueue[String], end: TPromise[Throwable, Option[String]]): UIO[Unit] =
    pipe.readLine.either.flatMap {
      case Right(Some(line)) => lines.offer(line).commit *> pump(pipe, lines, end)
      case terminal          => end.done(terminal).commit.unit
    }
end LineRpc
