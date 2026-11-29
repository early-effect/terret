package terret.grok

import zio.{IO, UIO, ZIO}

import java.io.IOException
import java.nio.file.attribute.{BasicFileAttributes, PosixFilePermissions}
import java.nio.file.{Files, InvalidPathException, LinkOption, Path}

/** One private directory for a sandbox. The parent is not part of the grant. */
private[grok] object SessionTemp:
  private val ownerOnly = PosixFilePermissions.fromString("rwx------")

  def open(parent: Path): IO[SandboxError, Path] =
    ZIO
      .attemptBlocking {
        Files.createDirectories(parent)
        val parentReal = parent.toRealPath()
        val made       = Files.createTempDirectory(parentReal, "terret-")
        (parentReal, made)
      }
      .refineOrDie(failed)
      .flatMap { (parentReal, made) =>
        secure(parentReal, made).tapError(_ => remove(made)).onInterrupt(remove(made))
      }

  def openDefault: IO[SandboxError, Path] =
    ZIO
      .attemptBlocking {
        val raw = Option(System.getProperty("java.io.tmpdir")).filter(_.nonEmpty).getOrElse("/tmp")
        Path.of(raw)
      }
      .refineOrDie(failed)
      .flatMap(open)

  def remove(dir: Path): UIO[Unit] =
    ZIO.attemptBlocking(DirTree.remove(dir)).catchAll { _ =>
      ZIO.logWarning(s"session temp directory was not removed: $dir")
    }

  private def secure(parent: Path, made: Path): IO[SandboxError, Path] =
    ZIO
      .attemptBlocking(checked(parent, made))
      .refineOrDie(failed)
      .flatMap(ZIO.fromEither)

  /** The created directory must still be a real directory strictly inside `parent`. A swapped link is not granted. */
  private def checked(parent: Path, made: Path): Either[SandboxError, Path] =
    val before = Files.readAttributes(made, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)
    if before.isSymbolicLink || !before.isDirectory then Left(SandboxError.Unavailable)
    else
      Files.setPosixFilePermissions(made, ownerOnly)
      val real  = made.toRealPath()
      val after = Files.readAttributes(made, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)
      val same  =
        (Option(before.fileKey), Option(after.fileKey)) match
          case (Some(left), Some(right)) => left == right
          case _                          => true
      if after.isSymbolicLink || !after.isDirectory || !same || !inside(parent, real) then
        Left(SandboxError.Unavailable)
      else Right(real)

  private def inside(parent: Path, child: Path): Boolean =
    child.startsWith(parent) && child.getNameCount > parent.getNameCount

  private val failed: PartialFunction[Throwable, SandboxError] =
    case _: IOException | _: SecurityException | _: InvalidPathException | _: UnsupportedOperationException =>
      SandboxError.Unavailable
end SessionTemp
