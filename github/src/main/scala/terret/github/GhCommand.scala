package terret.github

import terret.git.{GitLayout, WorktreeGit}
import terret.workspace.Workspace
import zio.{Chunk, IO, ZIO, ZLayer}

import java.nio.charset.StandardCharsets
import java.nio.file.Path
import scala.jdk.CollectionConverters.*

final case class GhOutput(code: Int, stdout: String, stderr: String)

/** Runs one argument vector in a workspace. A non-zero exit is data. Failure to start is `Unavailable`. */
trait GhCommand:
  def execute(argv: Chunk[String], cwd: Workspace, stdin: Option[String]): IO[GhError, GhOutput]

  /** `gh` against github.com. Git config stays. Token env does not. */
  def executePinned(argv: Chunk[String], cwd: Workspace, stdin: Option[String]): IO[GhError, GhOutput]

  /** `gh` with the service environment. Git location variables are removed. `repo` is `GH_REPO`.
    *
    * The cwd is the caller's. A push lookup passes a directory that is not the session workspace, so the workspace
    * remote is not opened. This does not run under the session sandbox.
    */
  def executeHost(
      argv: Chunk[String],
      cwd: Workspace,
      stdin: Option[String],
      repo: String,
      extra: Map[String, String],
  ): IO[GhError, GhOutput]

  /** Git with workspace config and global config removed. `extra` may set `GIT_DIR`. The service token stays. */
  def executeIsolated(
      argv: Chunk[String],
      cwd: Workspace,
      stdin: Option[String],
      extra: Map[String, String],
  ): IO[GhError, GhOutput]
end GhCommand

object GhCommand:
  def make(project: Option[Path], worktreeRoot: Option[Path] = None): GhCommand = Jdk(project, worktreeRoot)

  val jdk: GhCommand = make(None)

  def layer(project: Option[Path] = None, worktreeRoot: Option[Path] = None): ZLayer[Any, Nothing, GhCommand] =
    ZLayer.succeed(make(project, worktreeRoot))

  private val Cap: Int = 1000000

  /** Clears inherited git location variables, then points a linked worktree at its own admin and common dirs. */
  private enum Mode:
    case Plain
    case Pinned
    case Host(repo: String, extra: Map[String, String])
    case Isolated(extra: Map[String, String])

  private final class Jdk(project: Option[Path], worktreeRoot: Option[Path]) extends GhCommand:
    def execute(argv: Chunk[String], cwd: Workspace, stdin: Option[String]): IO[GhError, GhOutput] =
      spawn(argv, cwd, stdin, Mode.Plain)

    def executePinned(argv: Chunk[String], cwd: Workspace, stdin: Option[String]): IO[GhError, GhOutput] =
      spawn(argv, cwd, stdin, Mode.Pinned)

    def executeHost(
        argv: Chunk[String],
        cwd: Workspace,
        stdin: Option[String],
        repo: String,
        extra: Map[String, String],
    ): IO[GhError, GhOutput] =
      spawn(argv, cwd, stdin, Mode.Host(repo, extra))

    def executeIsolated(
        argv: Chunk[String],
        cwd: Workspace,
        stdin: Option[String],
        extra: Map[String, String],
    ): IO[GhError, GhOutput] =
      spawn(argv, cwd, stdin, Mode.Isolated(extra))

    private def spawn(
        argv: Chunk[String],
        cwd: Workspace,
        stdin: Option[String],
        mode: Mode,
    ): IO[GhError, GhOutput] =
      val checkout = mode match
        case Mode.Host(_, _)                             => None
        case Mode.Plain | Mode.Pinned | Mode.Isolated(_) => worktreeRoot
      GitLayout.locate(cwd.path, project, checkout).mapError(_ => GhError.BadRequest(GhProblem.GitDir)).flatMap {
        place =>
          ZIO.scoped:
            ZIO.acquireRelease(start(argv, cwd, place, mode))(stop).flatMap(run(_, stdin))
      }

    private def start(
        argv: Chunk[String],
        cwd: Workspace,
        place: Option[WorktreeGit],
        mode: Mode,
    ): IO[GhError, Process] =
      ZIO
        .attemptBlockingInterrupt {
          val builder = new ProcessBuilder(argv.toList*)
          builder.directory(cwd.path.toFile)
          val env = builder.environment()
          env.remove("GIT_DIR")
          env.remove("GIT_WORK_TREE")
          env.remove("GIT_COMMON_DIR")
          env.remove("GH_REPO")
          place match
            case Some(git) =>
              env.put("GIT_DIR", git.admin.toString)
              env.put("GIT_COMMON_DIR", git.common.toString)
              env.put("GIT_WORK_TREE", cwd.path.toString)
            case None => ()
          env.remove("GH_FORCE_TTY")
          PushEnv.plain.foreach((key, value) => env.put(key, value))
          mode match
            case Mode.Plain =>
              // A global insteadOf must not retarget the session repository. gh auth does not read this file.
              env.put("GIT_CONFIG_GLOBAL", "/dev/null")
              env.put("GIT_CONFIG_SYSTEM", "/dev/null")
              env.put("GIT_CONFIG_NOSYSTEM", "1")
            case Mode.Pinned =>
              val pinned = PushEnv.pinGh(Map.from(env.asScala))
              env.clear()
              pinned.foreach((key, value) => env.put(key, value))
            case Mode.Host(repo, extra) =>
              val hosted = PushEnv.host(Map.from(env.asScala), repo, extra)
              env.clear()
              hosted.foreach((key, value) => env.put(key, value))
            case Mode.Isolated(extra) =>
              val isolated = PushEnv.isolate(Map.from(env.asScala), extra)
              env.clear()
              isolated.foreach((key, value) => env.put(key, value))
          builder.start()
        }
        .refineToOrDie[java.io.IOException]
        .mapError(_ => GhError.Unavailable)

    private def stop(process: Process): zio.UIO[Unit] =
      ZIO.attemptBlocking(process.destroy()).ignore

    private def run(process: Process, stdin: Option[String]): IO[GhError, GhOutput] =
      val code: IO[GhError, Int] =
        write(process.getOutputStream, stdin) *>
          ZIO.attemptBlockingInterrupt(process.waitFor()).orDie
      val pipes: IO[GhError, (String, String)] =
        slurp(process.getInputStream).zipWithPar(slurp(process.getErrorStream))((out, err) => (out, err))
      pipes.zipWithPar(code) { (texts, status) =>
        val (out, err) = texts
        GhOutput(status, out, err)
      }

    private def write(stream: java.io.OutputStream, stdin: Option[String]): IO[GhError, Unit] =
      ZIO
        .attemptBlockingInterrupt {
          stdin match
            case Some(body) => stream.write(body.getBytes(StandardCharsets.UTF_8))
            case None       => ()
          stream.close()
        }
        .refineToOrDie[java.io.IOException]
        .mapError(_ => GhError.Unavailable)

    private def slurp(in: java.io.InputStream): IO[GhError, String] =
      ZIO
        .attemptBlockingInterrupt {
          val bytes = in.readNBytes(Cap + 1)
          if bytes.length > Cap then None
          else Some(new String(bytes, StandardCharsets.UTF_8))
        }
        .refineToOrDie[java.io.IOException]
        .mapError(_ => GhError.Unavailable)
        .flatMap {
          case Some(text) => ZIO.succeed(text)
          case None       => ZIO.fail(GhError.TooLarge)
        }
  end Jdk
end GhCommand
