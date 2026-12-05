package terret.grok

import terret.workspace.Workspace
import zio.{Chunk, ExecutionStrategy, Exit, IO, Schedule, Scope, UIO, ZIO, ZLayer}

import java.io.{InputStream, OutputStream}
import java.nio.file.Path
import scala.jdk.CollectionConverters.*

final case class Spawned(
    stdin: OutputStream,
    stdout: InputStream,
    stderr: InputStream,
    exit: IO[ProcessGroupExitError, Int],
)

enum SpawnError:
  case TempUnavailable, EnvironmentUnavailable
  case Launch(error: LaunchError)

trait Spawner:
  /** Return a ready child whose process group and streams belong to the caller's scope. */
  def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path): ZIO[Scope, SpawnError, Spawned]

object Spawner:
  private[grok] def drain(in: InputStream): UIO[Unit] =
    ZIO.attemptBlocking(in.read()).repeat(Schedule.recurWhile(_ >= 0)).unit.orElseSucceed(())

  val layer: ZLayer[ProcessGroupLauncher, Nothing, Spawner] =
    ZLayer.fromFunction(live(_))

  private def live(launcher: ProcessGroupLauncher): Spawner =
    // Child inheritance comes from the JVM, including when tests replace ZIO's System service.
    withEnv(
      launcher,
      ZIO.attempt(java.lang.System.getenv().asScala.toMap).mapError(_ => SpawnError.EnvironmentUnavailable),
    )

  private[grok] def withEnv(
      launcher: ProcessGroupLauncher,
      inherited: IO[SpawnError, Map[String, String]],
  ): Spawner = new:
    def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path): ZIO[Scope, SpawnError, Spawned] =
      val start = for
        made <- ZIO.acquireRelease(SessionTemp.openDefault.mapError(_ => SpawnError.TempUnavailable))(
          SessionTemp.remove
        )
        temp   <- ZIO.fromEither(AbsPath.from(made.toString)).mapError(_ => SpawnError.TempUnavailable)
        parent <- inherited
        pinned = SessionLaunch.env(temp, parent.get(SessionLaunch.JdkOptions))
        child  = SessionLaunch.child(parent, pinned, home)
        group <- launcher
          .launch(ProcessGroupLauncher.Request(Argv(command, args), cwd, child))
          .mapError(SpawnError.Launch(_))
      yield Spawned(group.stdin, group.stdout, group.stderr, group.exit)

      ZIO.uninterruptibleMask { restore =>
        for
          lifetime <- ZIO.scopeWith(_.forkWith(ExecutionStrategy.Sequential))
          spawned  <- restore(lifetime.extend(start)).onExit {
            case Exit.Success(_) => ZIO.unit
            case failed          => lifetime.close(failed)
          }
        yield spawned
      }
    end spawn
end Spawner
