package terret.grok

import terret.harness.{HarnessFailure, ProtocolFault}
import terret.workspace.Workspace
import zio.{Chunk, Exit, IO, Schedule, Scope, UIO, ZIO, ZLayer}

import java.io.{InputStream, OutputStream}
import java.nio.file.Path
import scala.jdk.CollectionConverters.*

trait Spawned:
  def stdin: OutputStream
  def stdout: InputStream
  def stderr: InputStream
  def exit: IO[HarnessFailure, Int]
  def destroy: UIO[Unit]

trait Spawner:
  def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path): IO[HarnessFailure, Spawned]

object Spawner:
  // The child owns the blocking I/O. Signal the reader first; destroying the process releases the read.
  private[grok] def interruptOnClose(read: UIO[Unit]): ZIO[Scope, Nothing, Unit] =
    ZIO.acquireRelease(read.interruptible.forkDaemon)(_.interruptFork).unit

  def drain(in: InputStream): UIO[Unit] =
    ZIO.attemptBlocking(in.read()).repeat(Schedule.recurWhile(_ >= 0)).unit.catchAll(_ => ZIO.unit)

  val layer: ZLayer[ProcessGroupLauncher, Nothing, Spawner] =
    ZLayer.fromFunction(live(_))

  private val incomplete = HarnessFailure.Protocol(ProtocolFault.Incomplete)

  private def live(launcher: ProcessGroupLauncher): Spawner =
    // Child inheritance comes from the JVM, including when tests replace ZIO's System service.
    withEnv(launcher, ZIO.attempt(java.lang.System.getenv().asScala.toMap).mapError(_ => incomplete))

  private[grok] def withEnv(
      launcher: ProcessGroupLauncher,
      inherited: IO[HarnessFailure, Map[String, String]],
  ): Spawner = new:
    def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path): IO[HarnessFailure, Spawned] =
      owned {
        for
          made   <- ZIO.acquireRelease(SessionTemp.openDefault.mapError(_ => incomplete))(SessionTemp.remove)
          temp   <- ZIO.fromEither(AbsPath.from(made.toString)).mapError(_ => incomplete)
          parent <- inherited
          pinned = SessionLaunch.env(temp, parent.get(SessionLaunch.JdkOptions))
          child  = SessionLaunch.child(parent, pinned, home)
          group <- launcher.launch(ProcessGroupLauncher.Request(Argv(command, args), cwd, child)).mapError {
            case LaunchError.SetupFailed | LaunchError.StartFailed | LaunchError.NotReady => incomplete
          }
        yield group
      }

  private def owned(start: ZIO[Scope, HarnessFailure, ProcessGroup]): IO[HarnessFailure, Spawned] =
    ZIO.uninterruptibleMask { restore =>
      for
        lifetime <- Scope.make
        running  <- restore(lifetime.extend(start)).onExit {
          case Exit.Success(_) => ZIO.unit
          case failed          => lifetime.close(failed)
        }
        stop <- lifetime.close(Exit.unit).memoize
      yield new Spawned:
        def stdin: OutputStream           = running.stdin
        def stdout: InputStream           = running.stdout
        def stderr: InputStream           = running.stderr
        def exit: IO[HarnessFailure, Int] = running.exit.mapError { case ProcessGroupExitError.StatusUnavailable =>
          HarnessFailure.Exited(-1)
        }
        def destroy: UIO[Unit] = stop.uninterruptible
    }
end Spawner
