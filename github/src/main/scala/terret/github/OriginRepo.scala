package terret.github

import terret.git.GitLayout
import zio.{IO, ZIO}

import java.io.IOException
import java.nio.ByteBuffer
import java.nio.charset.{CodingErrorAction, StandardCharsets}
import java.nio.file.{Files, LinkOption, Path}

/** The repository a session workspace belongs to, read from its own `origin`.
  *
  * The fetch URL is parsed from the git config file. `pushurl` is accepted only when it names that same repository.
  * `git remote get-url` is not used, so `insteadOf` is not applied. A `.git` symlink that leaves the workspace, or a
  * workspace symlink that leaves the configured project, is refused before the file is read. A registered linked
  * worktree may live under the configured worktree root, but its common config must remain inside the project.
  */
private[github] object OriginRepo:
  private val Cap = 262144

  def read(workspace: Path, project: Option[Path], worktreeRoot: Option[Path] = None): IO[GhError, GhCoordinates] =
    GitLayout.locate(workspace, project, worktreeRoot).mapError(_ => gitDir).flatMap {
      case Some(git) => load(git.common.resolve("config"), git.project)
      case None      => plain(workspace, project)
    }

  private def plain(workspace: Path, project: Option[Path]): IO[GhError, GhCoordinates] =
    real(workspace, missing).flatMap { actual =>
      held(actual, project) *> readDot(actual)
    }

  private def held(actual: Path, project: Option[Path]): IO[GhError, Unit] =
    project match
      case None       => ZIO.unit
      case Some(root) =>
        real(root, gitDir).flatMap { bound =>
          if GitLayout.strictlyInside(bound, actual) then ZIO.unit else ZIO.fail(gitDir)
        }

  private def readDot(root: Path): IO[GhError, GhCoordinates] =
    val dot = root.resolve(".git")
    isLink(dot).flatMap {
      case true =>
        real(dot, gitDir).flatMap { target =>
          if GitLayout.strictlyInside(root, target) then load(target.resolve("config"), root)
          else ZIO.fail(gitDir)
        }
      case false =>
        isDir(dot).flatMap {
          case true  => load(dot.resolve("config"), root)
          case false => ZIO.fail(missing)
        }
    }

  private def load(path: Path, fence: Path): IO[GhError, GhCoordinates] =
    isLink(path).flatMap {
      case true  => ZIO.fail(gitDir)
      case false =>
        real(path, missing).flatMap { file =>
          if !GitLayout.strictlyInside(fence, file) then ZIO.fail(gitDir)
          else
            slurp(file).flatMap { text =>
              ZIO.fromEither(GitConfigUrl.origin(text).flatMap(chosen)).mapError(GhError.BadRequest(_))
            }
        }
    }

  private def chosen(urls: OriginUrls): Either[GhProblem, GhCoordinates] =
    RemoteUrl.parse(urls.fetch).flatMap { coords =>
      urls.push match
        case None      => Right(coords)
        case Some(raw) =>
          RemoteUrl.parse(raw).flatMap { pushed =>
            if pushed == coords then Right(coords) else Left(GhProblem.NotAllowed)
          }
    }

  private def slurp(path: Path): IO[GhError, String] =
    ZIO
      .attemptBlocking {
        val bytes = Files.readAllBytes(path)
        if bytes.length > Cap then None
        else
          val decoder = StandardCharsets.UTF_8.newDecoder()
          decoder.onMalformedInput(CodingErrorAction.REPORT)
          decoder.onUnmappableCharacter(CodingErrorAction.REPORT)
          Some(decoder.decode(ByteBuffer.wrap(bytes)).toString)
      }
      .refineToOrDie[IOException]
      .mapError(_ => missing)
      .flatMap {
        case Some(text) => ZIO.succeed(text)
        case None       => ZIO.fail(missing)
      }

  private def real(path: Path, problem: GhError): IO[GhError, Path] =
    ZIO.attemptBlocking(path.toRealPath()).refineToOrDie[IOException].mapError(_ => problem)

  private def isLink(path: Path): IO[GhError, Boolean] =
    ZIO.attemptBlocking(Files.isSymbolicLink(path)).refineToOrDie[IOException].mapError(_ => missing)

  private def isDir(path: Path): IO[GhError, Boolean] =
    ZIO
      .attemptBlocking(Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS))
      .refineToOrDie[IOException]
      .mapError(_ => missing)

  private val missing: GhError = GhError.BadRequest(GhProblem.Origin)
  private val gitDir: GhError  = GhError.BadRequest(GhProblem.GitDir)
end OriginRepo
