package terret.dsh

import terret.harness.{HarnessFailure, ProtocolFault}
import terret.proc.{ChildEnv, PrivateDir, PrivateDirError}
import terret.workspace.Workspace
import zio.{Chunk, IO, Schedule, Scope, UIO, ZIO}

import java.io.{InputStream, OutputStream}
import scala.jdk.CollectionConverters.*

trait Spawned:
  def stdin: OutputStream
  def stdout: InputStream
  def stderr: InputStream
  def exit: IO[HarnessFailure, Int]

trait Spawner:
  /** The scope owns the child and must unblock its streams before downstream readers can be joined. */
  def spawn(command: String, args: Chunk[String], cwd: Workspace): ZIO[Scope, HarnessFailure, Spawned]

object Spawner:
  def drain(in: InputStream): UIO[Unit] =
    ZIO.attemptBlocking(in.read()).repeat(Schedule.recurWhile(_ >= 0)).unit.catchAll(_ => ZIO.unit)

  /** Each spawn gets a private temp directory in the caller's scope. The child environment is the session allowlist. */
  val jdk: Spawner = Jdk

  private object Jdk extends Spawner:
    def spawn(command: String, args: Chunk[String], cwd: Workspace): ZIO[Scope, HarnessFailure, Spawned] =
      for
        dir     <- PrivateDir.scoped.mapError(refused)
        process <- ZIO.acquireRelease(start(command, args, cwd, dir.toString))(stop)
      yield held(process)

    private def start(
        command: String,
        args: Chunk[String],
        cwd: Workspace,
        temp: String,
    ): IO[HarnessFailure, Process] =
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
          builder.start()
        }
        .mapError(_ => HarnessFailure.Protocol(ProtocolFault.Incomplete))

    private def held(process: Process): Spawned = new:
      def stdin: OutputStream           = process.getOutputStream
      def stdout: InputStream           = process.getInputStream
      def stderr: InputStream           = process.getErrorStream
      def exit: IO[HarnessFailure, Int] =
        ZIO.attemptBlockingInterrupt(process.waitFor()).mapError(_ => HarnessFailure.Exited(-1))

    private def stop(process: Process): UIO[Unit] =
      val stopChildren = ZIO.attemptBlocking {
        val descendants = process.descendants()
        try descendants.iterator().asScala.foreach(_.destroyForcibly())
        finally descendants.close()
      }.ignore
      // Process.destroy also closes its pipes, which can wait on a reader still holding a pipe monitor.
      val stopProcess = ZIO.attemptBlocking(process.toHandle.destroyForcibly()).ignore
      val closePipes  = close(process.getOutputStream) *> close(process.getInputStream) *>
        close(process.getErrorStream)
      (stopChildren *> stopProcess *> ZIO.attemptBlockingInterrupt(process.waitFor()).ignore).ensuring(closePipes)

    private def close(pipe: AutoCloseable): UIO[Unit] =
      ZIO.attemptBlocking(pipe.close()).ignore

    private def refused(error: PrivateDirError): HarnessFailure =
      error match
        case PrivateDirError.Unavailable => HarnessFailure.Protocol(ProtocolFault.Incomplete)
  end Jdk
end Spawner
