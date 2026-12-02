package terret.grok

import terret.harness.{HarnessFailure, ProtocolFault}
import terret.workspace.Workspace
import zio.{Chunk, Exit, IO, Schedule, Scope, UIO, ZIO, ZLayer}

import java.io.{InputStream, OutputStream}
import java.nio.file.Path
import java.util.Map as JMap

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

  /** Each spawn gets a private temp directory. The directory is removed when the process is destroyed. */
  def jdk: Spawner = Isolated

  /** `assigned` is applied on every spawn. Terret's temp keys in that map replace inherited ones, and
    * `JAVA_TOOL_OPTIONS` is removed.
    */
  private[grok] def withEnv(assigned: UIO[Map[String, String]]): Spawner = new:
    def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path): IO[HarnessFailure, Spawned] =
      assigned.flatMap { extra =>
        launch(command, args, cwd) { env => SessionLaunch.installChild(env, extra, home) }
      }

  val layer: ZLayer[Any, Nothing, Spawner] =
    ZLayer.succeed(jdk)

  private def launch(
      command: String,
      args: Chunk[String],
      cwd: Workspace,
  )(prepare: JMap[String, String] => Unit): IO[HarnessFailure, Spawned] =
    ZIO
      .attemptBlocking {
        val builder = new ProcessBuilder((command +: args).toList*).directory(cwd.path.toFile)
        val env     = builder.environment()
        prepare(env)
        val process = builder.start()
        spawned(process)
      }
      .mapError(_ => HarnessFailure.Protocol(ProtocolFault.Incomplete))

  private def spawned(process: Process): Spawned = new:
    def stdin: OutputStream           = process.getOutputStream
    def stdout: InputStream           = process.getInputStream
    def stderr: InputStream           = process.getErrorStream
    def exit: IO[HarnessFailure, Int] =
      ZIO.attemptBlockingInterrupt(process.waitFor()).mapError(_ => HarnessFailure.Exited(-1))
    def destroy: UIO[Unit] =
      ZIO.attemptBlocking(process.destroyForcibly().waitFor()).ignore

  private def refused(error: SandboxError): HarnessFailure =
    error match
      case SandboxError.Unavailable | SandboxError.BadPath(_) | SandboxError.Rejected | SandboxError.TooLarge |
          SandboxError.TimedOut =>
        HarnessFailure.Protocol(ProtocolFault.Incomplete)

  private object Isolated extends Spawner:
    def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path): IO[HarnessFailure, Spawned] =
      SessionTemp.openDefault.mapError(refused).flatMap { made =>
        val started =
          for
            temp <- ZIO.fromEither(AbsPath.from(made.toString)).mapError {
              case AbsPathError.NotAbsolute => refused(SandboxError.BadPath(made.toString))
              case AbsPathError.Illegal     => refused(SandboxError.BadPath(made.toString))
            }
            child <- launch(command, args, cwd) { env =>
              SessionLaunch.installChild(env, SessionLaunch.env(temp, SessionLaunch.inherited(env)), home)
            }
          yield held(child, made)
        started.onExit {
          case Exit.Success(_) => ZIO.unit
          case _               => SessionTemp.remove(made)
        }
      }

    private def held(inner: Spawned, dir: Path): Spawned = new:
      def stdin: OutputStream           = inner.stdin
      def stdout: InputStream           = inner.stdout
      def stderr: InputStream           = inner.stderr
      def exit: IO[HarnessFailure, Int] = inner.exit
      def destroy: UIO[Unit]            = inner.destroy *> SessionTemp.remove(dir)
  end Isolated
end Spawner
