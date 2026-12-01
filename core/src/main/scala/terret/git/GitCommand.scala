package terret.git

import terret.proc.ChildEnv
import zio.{Chunk, Duration, IO, Ref, UIO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.Path
import scala.jdk.CollectionConverters.*

private[git] object GitCommand:
  final case class Output(code: Int, text: String)

  private val Deadline = Duration.fromSeconds(15)

  def run[E](cwd: Path, args: Chunk[String], cap: Int, failed: E): IO[E, Output] =
    ZIO.scoped {
      for
        process <- ZIO.acquireRelease(start(cwd, args, failed))(stop)
        expired <- Ref.make(false)
        _       <- (ZIO.sleep(Deadline).interruptible *> expired.set(true) *> stop(process)).forkScoped
        output  <- ZIO
          .attemptBlockingCancelable(capture(process, cap))(stop(process))
          .refineOrDie { case _: IOException | _: SecurityException => failed }
        ran <- ZIO.fromOption(output).orElseFail(failed)
        _   <- ZIO.fail(failed).whenZIO(expired.get)
      yield ran
    }

  def scrub(env: java.util.Map[String, String]): Unit =
    val path = Option(env.get(ChildEnv.Path)).filter(_.nonEmpty).getOrElse(ChildEnv.DefaultPath)
    env.clear()
    env.put(ChildEnv.Path, path)
    ChildEnv.isolateGit(env)
    env.put("GIT_TERMINAL_PROMPT", "0")
    env.put("GIT_NO_REPLACE_OBJECTS", "1")
    env.put("GIT_NO_LAZY_FETCH", "1")
    env.put("GIT_ALLOW_PROTOCOL", "")
    env.put("GIT_ATTR_NOSYSTEM", "1")
    env.put("LC_ALL", "C")
    ()

  private def start[E](cwd: Path, args: Chunk[String], failed: E): IO[E, Process] =
    ZIO
      .attemptBlocking {
        val command = Chunk(
          "git",
          "--no-pager",
          "--no-optional-locks",
          "-c",
          "core.hooksPath=/dev/null",
          "-c",
          "core.fsmonitor=false",
          "-c",
          "core.attributesFile=/dev/null",
          "-c",
          "core.ignoreStat=false",
          "-c",
          "core.trustctime=true",
          "-c",
          "core.checkStat=default",
          "-c",
          "submodule.recurse=false",
          "-c",
          "maintenance.auto=false",
          "-c",
          "gc.auto=0",
          "-C",
          cwd.toString,
        ) ++ args
        val builder = new ProcessBuilder(command.toList*)
        scrub(builder.environment())
        builder.redirectError(ProcessBuilder.Redirect.DISCARD)
        builder.start()
      }
      .refineOrDie { case _: IOException | _: SecurityException => failed }

  private def capture(process: Process, cap: Int): Option[Output] =
    process.getOutputStream.close()
    val bytes = process.getInputStream.readNBytes(cap + 1)
    Option.when(bytes.length <= cap)(Output(process.waitFor(), new String(bytes, StandardCharsets.UTF_8)))

  private def stop(process: Process): UIO[Unit] =
    ZIO.attemptBlocking {
      val descendants = process.descendants()
      try descendants.iterator().asScala.foreach(_.destroyForcibly())
      finally descendants.close()
      process.destroyForcibly().waitFor()
      process.getOutputStream.close()
      process.getInputStream.close()
    }.ignore
end GitCommand
