package terret.github

import terret.git.{GitLayout, WorktreeGit}
import terret.redact.Redact
import terret.workspace.Workspace
import zio.{IO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermission
import scala.jdk.CollectionConverters.*

/** The git and gh calls a push needs. Tests substitute a fake. The live value reads `origin` from the workspace. */
trait PushGit:
  def origin(workspace: Workspace): IO[GhError, GhCoordinates]
  def inspect(workspace: Workspace): IO[GhError, PushHead]
  def repository(workspace: Workspace): IO[GhError, PushRepo]
  def remote(workspace: Workspace, repo: PushRepo, branch: String): IO[GhError, GhJson.RemoteBranch]
  def isAncestor(
      workspace: Workspace,
      repo: PushRepo,
      branch: String,
      ancestor: String,
      descendant: String,
  ): IO[GhError, Boolean]
  def send(workspace: Workspace, branch: String, sha: String, invoke: PushInvoke): IO[GhError, Unit]

object PushGit:
  def jdk(command: GhCommand, project: Option[Path], worktreeRoot: Option[Path] = None): PushGit =
    Jdk(command, project, worktreeRoot)

  private final class Jdk(command: GhCommand, project: Option[Path], worktreeRoot: Option[Path]) extends PushGit:
    def origin(workspace: Workspace): IO[GhError, GhCoordinates] =
      OriginRepo.read(workspace.path, project, worktreeRoot)

    def inspect(workspace: Workspace): IO[GhError, PushHead] =
      layout(workspace).flatMap {
        case Some(git) => HeadFile.load(git.admin, git.common)
        case None      =>
          val dot = workspace.path.resolve(".git")
          HeadFile.load(dot, dot)
      }

    def repository(workspace: Workspace): IO[GhError, PushRepo] =
      origin(workspace).flatMap { coords =>
        val argv = PushCommand.defaultArgs(coords)
        blank(workspace) { dir =>
          command.executeHost(argv, dir, None, coords.slug, hosted(dir)).flatMap { output =>
            if output.code != 0 then
              ZIO.fail(GhError.BadRequest(GhProblem.Unresolved(GhProblem.detail(output.stderr, output.stdout))))
            else
              parsed(
                GhJson.defaultBranch(output.stdout, coords),
                GhProblem.Unresolved(GhProblem.detail("", output.stdout)),
              )
          }
        }
      }

    def remote(workspace: Workspace, repo: PushRepo, branch: String): IO[GhError, GhJson.RemoteBranch] =
      ZIO.fromEither(PushCommand.remoteArgs(repo, branch)).mapError(GhError.BadRequest(_)).flatMap { argv =>
        val slug = s"${repo.owner}/${repo.name}"
        blank(workspace) { dir =>
          command.executeHost(argv, dir, None, slug, hosted(dir)).flatMap { output =>
            if output.code != 0 then
              ZIO.fail(GhError.BadRequest(GhProblem.Lookup(GhProblem.detail(output.stderr, output.stdout))))
            else parsed(GhJson.remote(output.stdout), GhProblem.Lookup(GhProblem.detail("", output.stdout)))
          }
        }
      }

    def isAncestor(
        workspace: Workspace,
        repo: PushRepo,
        branch: String,
        ancestor: String,
        descendant: String,
    ): IO[GhError, Boolean] =
      for
        fetch  <- ZIO.fromEither(PushCommand.fetch(repo, branch)).mapError(GhError.BadRequest(_))
        check  <- ZIO.fromEither(PushCommand.ancestor(ancestor, descendant)).mapError(GhError.BadRequest(_))
        store  <- objects(workspace)
        answer <- bare(workspace, store) { repoDir =>
          val env = Map("GIT_DIR" -> repoDir.toString)
          command.executeIsolated(fetch, workspace, None, env).flatMap { fetched =>
            if fetched.code != 0 then
              ZIO.fail(GhError.BadRequest(GhProblem.Lookup(GhProblem.detail(fetched.stderr, fetched.stdout))))
            else
              command.executeIsolated(check, workspace, None, env).flatMap { compared =>
                compared.code match
                  case 0 => ZIO.succeed(true)
                  case 1 => ZIO.succeed(false)
                  case _ =>
                    ZIO.fail(GhError.BadRequest(GhProblem.Lookup(GhProblem.detail(compared.stderr, compared.stdout))))
              }
          }
        }
      yield answer

    def send(workspace: Workspace, branch: String, sha: String, invoke: PushInvoke): IO[GhError, Unit] =
      for
        commit <- ZIO.fromEither(Sha.check(sha)).mapError(GhError.BadRequest(_))
        _      <- ZIO.fromEither(canonical(invoke.url)).mapError(GhError.BadRequest(_))
        store  <- objects(workspace)
        _      <- bare(workspace, store) { repoDir =>
          writeRef(repoDir, branch, commit) *>
            command.executeIsolated(invoke.argv, workspace, None, Map("GIT_DIR" -> repoDir.toString)).flatMap {
              output =>
                if output.code == 0 then ZIO.unit
                else
                  val detail = Redact.text(if output.stderr.nonEmpty then output.stderr else output.stdout)
                  ZIO.fail(GhError.Failed(output.code, detail))
            }
        }
      yield ()

    private def objects(workspace: Workspace): IO[GhError, Path] =
      layout(workspace).flatMap {
        case Some(git) => directory(git.common.resolve("objects"), git.project)
        case None      => directory(workspace.path.resolve(".git").resolve("objects"), workspace.path)
      }

    private def layout(workspace: Workspace): IO[GhError, Option[WorktreeGit]] =
      GitLayout.locate(workspace.path, project, worktreeRoot).mapError(_ => GhError.BadRequest(GhProblem.GitDir))

    private def directory(path: Path, fence: Path): IO[GhError, Path] =
      ZIO
        .attemptBlocking(path.toRealPath())
        .refineToOrDie[IOException]
        .mapError(_ => GhError.BadRequest(GhProblem.GitDir))
        .flatMap { real =>
          ZIO
            .attemptBlocking(Files.isDirectory(real))
            .refineOrDie { case _: IOException | _: java.lang.SecurityException =>
              GhError.BadRequest(GhProblem.GitDir)
            }
            .flatMap { directory =>
              if GitLayout.strictlyInside(fence, real) && directory then ZIO.succeed(real)
              else ZIO.fail(GhError.BadRequest(GhProblem.GitDir))
            }
        }

    private def bare[A](workspace: Workspace, store: Path)(use: Path => IO[GhError, A]): IO[GhError, A] =
      ZIO.scoped {
        ZIO.acquireRelease(temp("terret-push"))(remove).flatMap { root =>
          val repo     = root.resolve("repo")
          val template = root.resolve("template")
          for
            _       <- io(Files.createDirectories(template))
            created <- command.executeIsolated(
              PushCommand.init(template.toString, repo.toString),
              workspace,
              None,
              Map.empty,
            )
            _ <- ZIO.when(created.code != 0)(
              ZIO.fail(GhError.BadRequest(GhProblem.GitDir))
            )
            _   <- alternates(repo, store)
            out <- use(repo)
          yield out
        }
      }

    private def hosted(dir: Workspace): Map[String, String] =
      Map(PushEnv.ceiling -> dir.path.toString)

    /** Terminal formatting stays a distinct problem. Any other parse failure keeps the redacted body. */
    private def parsed[A](value: Either[GhProblem, A], generic: GhProblem): IO[GhError, A] =
      ZIO.fromEither(value).mapError(problem => GhError.BadRequest(keep(problem, generic)))

    private def keep(problem: GhProblem, generic: GhProblem): GhProblem =
      problem match
        case GhProblem.Formatted => problem
        case GhProblem.Limit(_) | GhProblem.Number(_) | GhProblem.Run(_) | GhProblem.Title | GhProblem.Body |
            GhProblem.Branch(_) | GhProblem.Detached | GhProblem.GitDir | GhProblem.Main | GhProblem.DefaultBranch |
            GhProblem.Protected | GhProblem.NotFastForward | GhProblem.Force | GhProblem.Lookup(_) |
            GhProblem.Unresolved(_) | GhProblem.Repo | GhProblem.Origin | GhProblem.NotAllowed | GhProblem.Sha =>
          generic

    private def blank[A](workspace: Workspace)(use: Workspace => IO[GhError, A]): IO[GhError, A] =
      ZIO.scoped {
        ZIO.acquireRelease(temp("terret-gh"))(remove).flatMap { root =>
          // A colon splits `GIT_CEILING_DIRECTORIES`. A temp dir inside the workspace would let git walk to it.
          val text = root.toString
          if text.contains(':') || GitLayout.strictlyInside(workspace.path, root) then ZIO.fail(GhError.Unavailable)
          else
            ZIO
              .fromEither(Workspace.from(text))
              .mapError(_ => GhError.BadRequest(GhProblem.GitDir))
              .flatMap(use)
        }
      }

    private def temp(prefix: String): IO[GhError, Path] =
      ZIO
        .attemptBlocking {
          val raw  = Option(System.getProperty("java.io.tmpdir")).filter(_.nonEmpty).getOrElse("/tmp")
          val root = Files.createTempDirectory(Path.of(raw), prefix)
          Files.setPosixFilePermissions(
            root,
            java.util.Set.of(
              PosixFilePermission.OWNER_READ,
              PosixFilePermission.OWNER_WRITE,
              PosixFilePermission.OWNER_EXECUTE,
            ),
          )
          root
        }
        .refineToOrDie[IOException]
        .mapError(_ => GhError.Unavailable)

    private def alternates(repo: Path, store: Path): IO[GhError, Unit] =
      if store.toString.exists(char => char == '\n' || char == '\r' || char == '\u0000') then
        ZIO.fail(GhError.BadRequest(GhProblem.GitDir))
      else
        io {
          val info = repo.resolve("objects").resolve("info")
          Files.createDirectories(info)
          Files.writeString(info.resolve("alternates"), store.toString + "\n", StandardCharsets.UTF_8)
        }

    private def writeRef(repo: Path, branch: String, sha: String): IO[GhError, Unit] =
      val path = branch.split("/", -1).foldLeft(repo.resolve("refs").resolve("heads"))(_.resolve(_))
      val real = path.normalize
      if !GitLayout.strictlyInside(repo, real) then ZIO.fail(GhError.BadRequest(GhProblem.GitDir))
      else
        Option(real.getParent) match
          case None         => ZIO.fail(GhError.BadRequest(GhProblem.GitDir))
          case Some(parent) =>
            io {
              Files.createDirectories(parent)
              Files.writeString(real, sha + "\n", StandardCharsets.UTF_8)
            }

    private def canonical(url: String): Either[GhProblem, Unit] =
      RemoteUrl.parse(url).flatMap { coords =>
        if url == s"https://github.com/${coords.owner}/${coords.name}.git" then Right(())
        else Left(GhProblem.Repo)
      }

    private def io(body: => Unit): IO[GhError, Unit] =
      ZIO.attemptBlocking(body).refineToOrDie[IOException].mapError(_ => GhError.BadRequest(GhProblem.GitDir))

    private def remove(root: Path): zio.UIO[Unit] =
      ZIO.attemptBlocking {
        if Files.exists(root) then
          val stream = Files.walk(root)
          try
            val paths = stream.iterator().asScala.toList.sortBy(_.getNameCount).reverse
            paths.foreach(path => Files.deleteIfExists(path))
          finally stream.close()
      }.ignore
  end Jdk
end PushGit
