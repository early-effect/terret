package terret.proc

import zio.{IO, Scope, UIO, ZIO}

import java.io.IOException
import java.nio.file.attribute.{PosixFileAttributes, PosixFilePermissions}
import java.nio.file.{Files, InvalidPathException, LinkOption, Path}

/** Why a private directory was not created. */
enum PrivateDirError:
  case Unavailable

/** One private directory. The parent is resolved, so a link such as `/tmp` yields a directory in the real parent. The
  * created directory is made at mode 0700 and is not followed when it is a link.
  */
object PrivateDir:
  private val ownerOnly = PosixFilePermissions.fromString("rwx------")

  def open(parent: Path): IO[PrivateDirError, Path] =
    ZIO.attemptBlocking(create(parent)).refineOrDie(failed).flatMap(ZIO.fromEither)

  def openDefault: IO[PrivateDirError, Path] =
    ZIO
      .attemptBlocking {
        val raw = Option(System.getProperty("java.io.tmpdir")).filter(_.nonEmpty).getOrElse("/tmp")
        Path.of(raw)
      }
      .refineOrDie(failed)
      .flatMap(open)

  /** The directory is removed when `Scope` closes, including when the acquire is interrupted. */
  def scoped: ZIO[Scope, PrivateDirError, Path] =
    ZIO.acquireRelease(openDefault)(remove)

  def remove(dir: Path): UIO[Unit] =
    ZIO.attemptBlocking(DirTree.remove(dir)).catchAll { _ =>
      ZIO.logWarning(s"private directory was not removed: $dir")
    }

  private def create(parent: Path): Either[PrivateDirError, Path] =
    val made =
      try
        Files.createDirectories(parent)
        val parentReal = parent.toRealPath()
        val attrs      = PosixFilePermissions.asFileAttribute(ownerOnly)
        val dir        = Files.createTempDirectory(parentReal, "terret-", attrs)
        Right((parentReal, dir))
      catch case err if failed.isDefinedAt(err) => Left(failed(err))
    made.flatMap(accept)

  /** Mode 0700 is the create mode. A later chmod is a window, and `toRealPath` would follow a swapped link. */
  private def accept(made: (Path, Path)): Either[PrivateDirError, Path] =
    val (parent, dir) = made
    read(dir) match
      case None =>
        DirTree.remove(dir)
        Left(PrivateDirError.Unavailable)
      case Some(stat) =>
        val ok = !stat.isSymbolicLink && stat.isDirectory && stat.permissions == ownerOnly && inside(parent, dir)
        if ok then Right(dir)
        else
          DirTree.remove(dir)
          Left(PrivateDirError.Unavailable)

  private def read(dir: Path): Option[PosixFileAttributes] =
    try Some(Files.readAttributes(dir, classOf[PosixFileAttributes], LinkOption.NOFOLLOW_LINKS))
    catch case _: IOException | _: SecurityException | _: UnsupportedOperationException => None

  private def inside(parent: Path, child: Path): Boolean =
    child.startsWith(parent) && child.getNameCount > parent.getNameCount

  private val failed: PartialFunction[Throwable, PrivateDirError] =
    case _: IOException | _: SecurityException | _: InvalidPathException | _: UnsupportedOperationException =>
      PrivateDirError.Unavailable
end PrivateDir
