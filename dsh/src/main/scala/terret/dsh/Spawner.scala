package terret.dsh

import terret.harness.{HarnessFailure, ProtocolFault}
import terret.proc.{ChildEnv, PrivateDir, PrivateDirError}
import terret.workspace.Workspace
import zio.{Chunk, IO, Schedule, Scope, UIO, ZIO}

import java.io.{InputStream, OutputStream}

trait Spawned:
  def stdin: OutputStream
  def stdout: InputStream
  def stderr: InputStream
  def exit: IO[HarnessFailure, Int]
  def destroy: UIO[Unit]
end Spawned

trait Spawner:
  def spawn(command: String, args: Chunk[String], cwd: Workspace): ZIO[Scope, HarnessFailure, Spawned]
end Spawner

object Spawner:
  def drain(in: InputStream): UIO[Unit] =
    ZIO.attemptBlocking(in.read()).repeat(Schedule.recurWhile(_ >= 0)).unit.catchAll(_ => ZIO.unit)

  /** Each spawn gets a private temp directory in the caller's scope. The child environment is the session allowlist. */
  val jdk: Spawner = Jdk

  private object Jdk extends Spawner:
    def spawn(command: String, args: Chunk[String], cwd: Workspace): ZIO[Scope, HarnessFailure, Spawned] =
      PrivateDir.scoped.mapError(refused).flatMap { dir =>
        ZIO.acquireRelease(ZIO.uninterruptible(start(command, args, cwd, dir.toString)))(_.destroy)
      }

    private def start(
        command: String,
        args: Chunk[String],
        cwd: Workspace,
        temp: String,
    ): IO[HarnessFailure, Spawned] =
      ZIO
        .attemptBlocking {
          val builder = new ProcessBuilder((command +: args).toList*).directory(cwd.path.toFile)
          val env     = builder.environment()
          val child   = ChildEnv.allowlist(
            Option(env.get(ChildEnv.Path)).filter(_.nonEmpty),
            ChildEnv.inherited(env),
            temp,
          )
          ChildEnv.replace(env, child)
          held(builder.start())
        }
        .mapError(_ => HarnessFailure.Protocol(ProtocolFault.Incomplete))

    private def held(process: Process): Spawned = new:
      def stdin: OutputStream           = process.getOutputStream
      def stdout: InputStream           = process.getInputStream
      def stderr: InputStream           = process.getErrorStream
      def exit: IO[HarnessFailure, Int] =
        ZIO.attemptBlocking(process.waitFor()).mapError(_ => HarnessFailure.Exited(-1))
      def destroy: UIO[Unit] = ZIO.attemptBlocking(process.destroy()).ignore

    private def refused(error: PrivateDirError): HarnessFailure =
      error match
        case PrivateDirError.Unavailable => HarnessFailure.Protocol(ProtocolFault.Incomplete)
  end Jdk
end Spawner
