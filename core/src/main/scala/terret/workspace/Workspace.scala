package terret.workspace

import zio.{UIO, ZIO}

import java.io.IOException
import java.nio.file.{Files, InvalidPathException, LinkOption, NoSuchFileException, Path}

final case class Workspace private (path: Path)

object Workspace:
  def from(raw: String): Either[WorkspaceError, Workspace] =
    if raw.isEmpty then Left(WorkspaceError.Empty)
    else
      try
        val path = Path.of(raw)
        if path.isAbsolute then Right(Workspace(path.normalize))
        else Left(WorkspaceError.Relative(raw))
      catch case _: InvalidPathException => Left(WorkspaceError.Invalid(raw))

  private[terret] def resolvesWithin(workspace: Path, root: Path): UIO[Boolean] =
    ZIO
      .attemptBlocking {
        (prospective(workspace), prospective(root)) match
          case (Some(child), Some(parent)) => child.startsWith(parent)
          case _                           => false
      }
      .fold(_ => false, identity)

  private def prospective(path: Path): Option[Path] =
    try Some(path.toRealPath())
    catch
      case _: NoSuchFileException if Files.notExists(path, LinkOption.NOFOLLOW_LINKS) =>
        for
          parent <- Option(path.getParent).flatMap(prospective)
          name   <- Option(path.getFileName)
        yield parent.resolve(name)
      case _: IOException | _: SecurityException => None
end Workspace

enum WorkspaceError:
  case Empty
  case Relative(raw: String)
  case Invalid(raw: String)
