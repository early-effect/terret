package terret.proc

import zio.{Exit, IO, Scope, UIO, ZIO}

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
    create(parent).flatMap(accept)

  def openDefault: IO[PrivateDirError, Path] =
    ZIO
      .attemptBlocking {
        val raw = Option(System.getProperty("java.io.tmpdir")).filter(_.nonEmpty).getOrElse("/tmp")
        Path.of(raw)
      }
      .refineOrDie(refused)
      .flatMap(open)

  /** The directory is removed when `Scope` closes, including when the acquire is interrupted. */
  def scoped: ZIO[Scope, PrivateDirError, Path] =
    ZIO.acquireRelease(openDefault)(remove)

  def remove(dir: Path): UIO[Unit] =
    ZIO.attemptBlocking(DirTree.remove(dir)).catchAll { _ =>
      ZIO.logWarning(s"private directory was not removed: $dir")
    }

  private def create(parent: Path): IO[PrivateDirError, (Path, Path)] =
    ZIO
      .attemptBlocking {
        Files.createDirectories(parent)
        val parentReal = parent.toRealPath()
        val attrs      = PosixFilePermissions.asFileAttribute(ownerOnly)
        val dir        = Files.createTempDirectory(parentReal, "terret-", attrs)
        (parentReal, dir)
      }
      .refineOrDie(refused)

  /** Mode 0700 is the create mode. A later chmod is a window, and `toRealPath` would follow a swapped link. */
  private def accept(made: (Path, Path)): IO[PrivateDirError, Path] =
    val (parent, dir) = made
    val checked       =
      read(dir).flatMap { stat =>
        if sound(stat) && inside(parent, dir) then ZIO.succeed(dir)
        else ZIO.fail(PrivateDirError.Unavailable)
      }
    checked.onExit {
      case Exit.Success(_) => ZIO.unit
      case Exit.Failure(_) => remove(dir)
    }

  private def read(dir: Path): IO[PrivateDirError, PosixFileAttributes] =
    ZIO
      .attemptBlocking(Files.readAttributes(dir, classOf[PosixFileAttributes], LinkOption.NOFOLLOW_LINKS))
      .refineOrDie(refused)

  private def sound(stat: PosixFileAttributes): Boolean =
    !stat.isSymbolicLink && stat.isDirectory && stat.permissions == ownerOnly

  private def inside(parent: Path, child: Path): Boolean =
    child.startsWith(parent) && child.getNameCount > parent.getNameCount

  private val refused: PartialFunction[Throwable, PrivateDirError] =
    case _: IOException | _: SecurityException | _: InvalidPathException | _: UnsupportedOperationException =>
      PrivateDirError.Unavailable
end PrivateDir
