package terret.github

import terret.git.GitLayout
import zio.{IO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, LinkOption, Path}

/** `HEAD` and the branch ref, read as files. A symlink is refused, and `..` is not resolved. */
object HeadFile:
  private val Cap: Int = 4096

  def load(admin: Path, common: Path): IO[GhError, PushHead] =
    pointer(admin.resolve("HEAD")).flatMap {
      case HeadText.Detached    => ZIO.succeed(PushHead.Detached)
      case HeadText.Named(name) =>
        BranchName.check(name) match
          case Left(_)       => ZIO.succeed(PushHead.Branch(name, ""))
          case Right(branch) =>
            sha(admin, common, branch).map(commit => PushHead.Branch(branch, commit))
    }

  private def sha(admin: Path, common: Path, branch: String): IO[GhError, String] =
    loose(admin, branch).flatMap {
      case Some(commit) => ZIO.succeed(commit)
      case None         =>
        loose(common, branch).flatMap {
          case Some(commit) => ZIO.succeed(commit)
          case None         => packed(common, branch)
        }
    }

  private def loose(root: Path, branch: String): IO[GhError, Option[String]] =
    val path = branch.split("/", -1).foldLeft(root.resolve("refs").resolve("heads"))(_.resolve(_))
    val real = path.normalize
    if !GitLayout.strictlyInside(root, real) then ZIO.fail(GhError.BadRequest(GhProblem.GitDir))
    else
      linked(real).flatMap {
        case true  => ZIO.fail(GhError.BadRequest(GhProblem.GitDir))
        case false =>
          regular(real).flatMap {
            case false => ZIO.succeed(None)
            case true  =>
              read(real).map {
                case Some(text) => Sha.check(text).toOption
                case None       => None
              }
          }
      }

  private def packed(root: Path, branch: String): IO[GhError, String] =
    val path = root.resolve("packed-refs")
    val want = s"refs/heads/$branch"
    linked(path).flatMap {
      case true  => ZIO.fail(GhError.BadRequest(GhProblem.GitDir))
      case false =>
        regular(path).flatMap {
          case false => ZIO.fail(GhError.BadRequest(GhProblem.GitDir))
          case true  => packedText(path, want)
        }
    }

  private def packedText(path: Path, want: String): IO[GhError, String] =
    read(path).flatMap {
      case None       => ZIO.fail(GhError.BadRequest(GhProblem.GitDir))
      case Some(text) =>
        val found = text.split("\n", -1).foldLeft(Option.empty[String]) { (acc, line) =>
          if line.startsWith("#") || line.startsWith("^") then acc
          else
            line.split(" ", 2) match
              case Array(commit, name) if name == want => Sha.check(commit).toOption.orElse(acc)
              case _                                   => acc
        }
        found match
          case Some(commit) => ZIO.succeed(commit)
          case None         => ZIO.fail(GhError.BadRequest(GhProblem.GitDir))
    }

  private def pointer(path: Path): IO[GhError, HeadText] =
    linked(path).zip(regular(path)).flatMap {
      case (true, _) | (_, false) => ZIO.fail(GhError.BadRequest(GhProblem.GitDir))
      case _                      => readPointer(path)
    }

  private def readPointer(path: Path): IO[GhError, HeadText] =
    read(path).flatMap {
      case None       => ZIO.fail(GhError.BadRequest(GhProblem.GitDir))
      case Some(text) => ZIO.fromEither(HeadText.parse(text)).mapError(GhError.BadRequest(_))
    }

  private def linked(path: Path): IO[GhError, Boolean] =
    probe(Files.isSymbolicLink(path))

  private def regular(path: Path): IO[GhError, Boolean] =
    probe(Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS))

  private def probe(body: => Boolean): IO[GhError, Boolean] =
    ZIO.attemptBlocking(body).refineOrDie { case _: IOException | _: java.lang.SecurityException =>
      GhError.BadRequest(GhProblem.GitDir)
    }

  private def read(path: Path): IO[GhError, Option[String]] =
    ZIO
      .attemptBlocking {
        val in = Files.newInputStream(path)
        try
          val bytes = in.readNBytes(Cap + 1)
          if bytes.length > Cap then None
          else Some(new String(bytes, StandardCharsets.UTF_8))
        finally in.close()
      }
      .refineOrDie { case _: IOException | _: java.lang.SecurityException =>
        GhError.BadRequest(GhProblem.GitDir)
      }
end HeadFile

enum PushHead:
  case Detached
  case Branch(name: String, sha: String)

enum HeadText:
  case Detached
  case Named(name: String)

object HeadText:
  def parse(text: String): Either[GhProblem, HeadText] =
    if text.count(_ == '\n') > 1 then Left(GhProblem.GitDir)
    else
      val line = text.stripSuffix("\n").stripSuffix("\r")
      if line.exists(char => char < ' ' || char == '\u007f') then Left(GhProblem.GitDir)
      else if line.startsWith("ref: ") then
        val ref = line.drop("ref: ".length)
        if ref.startsWith("refs/heads/") && ref.length > "refs/heads/".length then
          Right(HeadText.Named(ref.drop("refs/heads/".length)))
        else Left(GhProblem.GitDir)
      else
        Sha.check(line) match
          case Right(_) => Right(HeadText.Detached)
          case Left(_)  => Left(GhProblem.GitDir)
