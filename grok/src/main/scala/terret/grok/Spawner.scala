package terret.grok

import terret.harness.{HarnessFailure, ProtocolFault}
import terret.workspace.Workspace
import zio.{Chunk, IO, Schedule, UIO, ZIO, ZLayer}

import java.io.{InputStream, OutputStream}

trait Spawned:
  def stdin: OutputStream
  def stdout: InputStream
  def stderr: InputStream
  def exit: IO[HarnessFailure, Int]
  def destroy: UIO[Unit]

trait Spawner:
  def spawn(command: String, args: Chunk[String], cwd: Workspace): IO[HarnessFailure, Spawned]

object Spawner:
  def drain(in: InputStream): UIO[Unit] =
    ZIO.attemptBlocking(in.read()).repeat(Schedule.recurWhile(_ >= 0)).unit.catchAll(_ => ZIO.unit)

  def jdk: Spawner = withEnv(ZIO.succeed(Map.empty))

  /** `launchEnv` is applied on every spawn and replaces inherited temp variables. */
  private[grok] def withEnv(launchEnv: UIO[Map[String, String]]): Spawner = new:
    def spawn(command: String, args: Chunk[String], cwd: Workspace): IO[HarnessFailure, Spawned] =
      launchEnv.flatMap { extra =>
        ZIO
          .attemptBlocking {
            val builder = new ProcessBuilder((command +: args).toList*).directory(cwd.path.toFile)
            val env     = builder.environment()
            extra.foreach { (key, value) => env.put(key, value) }
            val process = builder.start()
            new Spawned:
              def stdin: OutputStream           = process.getOutputStream
              def stdout: InputStream           = process.getInputStream
              def stderr: InputStream           = process.getErrorStream
              def exit: IO[HarnessFailure, Int] =
                ZIO.attemptBlocking(process.waitFor()).mapError(_ => HarnessFailure.Exited(-1))
              def destroy: UIO[Unit] = ZIO.attemptBlocking(process.destroy()).ignore
          }
          .mapError(_ => HarnessFailure.Protocol(ProtocolFault.Incomplete))
      }

  val layer: ZLayer[ShellSandbox, Nothing, Spawner] =
    ZLayer.fromFunction((sandbox: ShellSandbox) => withEnv(sandbox.launchEnv))
end Spawner
