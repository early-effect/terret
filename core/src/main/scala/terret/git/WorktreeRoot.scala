package terret.git

import zio.{IO, ZIO}

import java.io.IOException
import java.nio.file.attribute.{BasicFileAttributes, PosixFileAttributes, PosixFilePermission, PosixFilePermissions}
import java.nio.file.{FileAlreadyExistsException, Files, InvalidPathException, LinkOption, NoSuchFileException, Path}

/** Why a directory cannot serve as the managed checkout boundary. */
enum WorktreeRootError:
  case BadPath, NotDirectory, SymbolicLink, OverlapsProject, UnsafePermissions, Unavailable

  def render: String = this match
    case BadPath           => "worktree root must be a dedicated absolute directory path"
    case NotDirectory      => "worktree root or one of its ancestors is not a directory"
    case SymbolicLink      => "worktree root may not be a symbolic link"
    case OverlapsProject   => "worktree root and project directory must not overlap"
    case UnsafePermissions => "worktree root must be owned by the service user and writable only by that user"
    case Unavailable       => "could not resolve or create the worktree root"
end WorktreeRootError

/** A directory reserved for managed checkouts, disjoint from the project. */
final class WorktreeRoot private (val path: Path):
  /** Checks existing ancestors without creating the root. */
  def validate(project: Option[Path]): IO[WorktreeRootError, Unit] = canonical(project).unit

  private[git] def canonical(project: Option[Path]): IO[WorktreeRootError, Path] =
    WorktreeRoot.io {
      if project.exists(root => WorktreeRoot.overlaps(root.toAbsolutePath.normalize, path)) then
        Left(WorktreeRootError.OverlapsProject)
      else
        for
          resolved <- WorktreeRoot.prospective(path, rejectLink = true)
          _        <- project match
            case None       => Right(())
            case Some(root) =>
              WorktreeRoot.prospective(root.toAbsolutePath.normalize, rejectLink = false).flatMap { source =>
                if WorktreeRoot.overlaps(source, resolved) then Left(WorktreeRootError.OverlapsProject) else Right(())
              }
          _ <- Either.cond(WorktreeRoot.ownedOrAbsent(resolved), (), WorktreeRootError.UnsafePermissions)
        yield resolved
    }

  private[git] def materialize(project: Option[Path], expected: Path): IO[WorktreeRootError, Path] =
    for
      _      <- WorktreeRoot.io(WorktreeRoot.createParents(expected))
      actual <- canonical(project)
      _      <- ZIO.fail(WorktreeRootError.Unavailable).unless(actual == expected)
    yield actual

  override def equals(other: Any): Boolean = other match
    case root: WorktreeRoot => path == root.path
    case _                  => false

  override def hashCode(): Int = path.hashCode()

  override def toString: String = path.toString
end WorktreeRoot

object WorktreeRoot:
  def default: WorktreeRoot =
    new WorktreeRoot(Path.of(System.getProperty("java.io.tmpdir")).toAbsolutePath.normalize.resolve("terret-worktrees"))

  def from(raw: String): Either[WorktreeRootError, WorktreeRoot] =
    try
      val path = Path.of(raw)
      if path.isAbsolute && Option(path.getParent).nonEmpty && GitLayout.plain(path) then Right(new WorktreeRoot(path))
      else Left(WorktreeRootError.BadPath)
    catch case _: InvalidPathException => Left(WorktreeRootError.BadPath)

  private[git] def privateDirectory(path: Path): Unit =
    val permissions = PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rwx------"))
    try Files.createDirectory(path, permissions)
    catch case _: UnsupportedOperationException => Files.createDirectory(path)
    ()

  /** Resolve only configured and canonical root spellings, then reject links below that boundary. */
  private[git] def descendant(root: Path, canonical: Path, candidate: Path): Either[WorktreeError, Path] =
    val relative =
      if GitLayout.strictlyInside(canonical, candidate) then Some(canonical.relativize(candidate))
      else if GitLayout.strictlyInside(root, candidate) then Some(root.relativize(candidate))
      else None
    relative.toRight(WorktreeError.Escaped).flatMap { suffix =>
      import scala.jdk.CollectionConverters.*
      suffix.iterator().asScala.foldLeft[Either[WorktreeError, Path]](Right(canonical)) { (acc, name) =>
        acc.flatMap { parent =>
          val next = parent.resolve(name)
          if Files.isSymbolicLink(next) || !ownedOrAbsent(next) then Left(WorktreeError.Escaped) else Right(next)
        }
      }
    }

  private def prospective(path: Path, rejectLink: Boolean): Either[WorktreeRootError, Path] =
    entry(path) match
      case Some(info) if rejectLink && info.isSymbolicLink => Left(WorktreeRootError.SymbolicLink)
      case Some(_)                                         =>
        val real = path.toRealPath()
        if Files.isDirectory(real, LinkOption.NOFOLLOW_LINKS) then Right(real)
        else Left(WorktreeRootError.NotDirectory)
      case None =>
        Option(path.getParent).zip(Option(path.getFileName)).toRight(WorktreeRootError.Unavailable).flatMap {
          (parent, name) => prospective(parent, rejectLink = false).map(_.resolve(name))
        }

  private def createParents(path: Path): Either[WorktreeRootError, Unit] =
    entry(path) match
      case Some(info) if info.isSymbolicLink => Left(WorktreeRootError.SymbolicLink)
      case Some(info) if info.isDirectory    => Right(())
      case Some(_)                           => Left(WorktreeRootError.NotDirectory)
      case None                              =>
        Option(path.getParent).toRight(WorktreeRootError.Unavailable).flatMap { parent =>
          createParents(parent).flatMap { _ =>
            try
              privateDirectory(path)
              Right(())
            catch case _: FileAlreadyExistsException => createParents(path)
          }
        }

  private def entry(path: Path): Option[BasicFileAttributes] =
    try Some(Files.readAttributes(path, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS))
    catch case _: NoSuchFileException => None

  private def ownedOrAbsent(path: Path): Boolean =
    try
      val info = Files.readAttributes(path, classOf[PosixFileAttributes], LinkOption.NOFOLLOW_LINKS)
      info.owner().getName == System.getProperty("user.name") &&
      !info.permissions().contains(PosixFilePermission.GROUP_WRITE) &&
      !info.permissions().contains(PosixFilePermission.OTHERS_WRITE)
    catch case _: NoSuchFileException | _: UnsupportedOperationException => true

  private def overlaps(first: Path, second: Path): Boolean =
    first.startsWith(second) || second.startsWith(first) || contains(first, second) || contains(second, first)

  // Some filesystems preserve the spelling of a case-insensitive lookup in toRealPath.
  private def contains(parent: Path, child: Path): Boolean =
    def loop(cursor: Path): Boolean =
      (Files.exists(cursor) && Files.isSameFile(parent, cursor)) || Option(cursor.getParent).exists(loop)
    Files.exists(parent) && loop(child)

  private def io[A](effect: => Either[WorktreeRootError, A]): IO[WorktreeRootError, A] =
    ZIO
      .attemptBlocking(effect)
      .refineOrDie { case _: IOException | _: SecurityException | _: InvalidPathException =>
        WorktreeRootError.Unavailable
      }
      .flatMap(ZIO.fromEither)
end WorktreeRoot
