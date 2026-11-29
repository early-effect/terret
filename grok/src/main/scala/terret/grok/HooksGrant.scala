package terret.grok

import zio.{IO, ZIO}

import java.io.IOException
import java.nio.file.{Files, InvalidPathException, LinkOption, Path}

/** Why `~/.config/early-effect-githooks` was not granted. */
enum HooksRefuse:
  case Absent
  case Outside
  case Moved
  case Dangling
  case Loop
  case BadPath
  case Unreadable
  case NotDirectory

  def explain: String =
    val name = HooksGrant.relative
    this match
      case Absent       => s"$name is absent"
      case Outside      => s"$name resolves outside home"
      case Moved        => s"$name is a symlink to somewhere else"
      case Dangling     => s"$name link is dangling"
      case Loop         => s"$name link loops"
      case BadPath      => s"$name path is rejected"
      case Unreadable   => s"$name path is unreadable"
      case NotDirectory => s"$name is not a directory"
end HooksRefuse

/** The real directory `home/.config/early-effect-githooks`, when it is exactly that directory.
  *
  * `HooksGrant.decide(home)` grants that directory for reading. A missing directory is `Absent`. A symlink, including
  * one that stays inside home, is not granted. `~/.config` itself is not granted. The result is never a write.
  */
object HooksGrant:
  private val segments: List[String] = List(".config", "early-effect-githooks")

  /** `home` plus this relative path. Not `~/.config`, and not a path read from git config. */
  def relative: String = segments.mkString("/")

  def decide(home: Path): IO[HooksRefuse, AbsPath] =
    ZIO
      .attemptBlocking(inspect(home))
      .refineOrDie { case _: IOException | _: SecurityException | _: InvalidPathException =>
        HooksRefuse.Unreadable
      }
      .flatMap(ZIO.fromEither)

  private def inspect(home: Path): Either[HooksRefuse, AbsPath] =
    if !home.isAbsolute then Left(HooksRefuse.BadPath)
    else
      for
        base <- walked(home, Set.empty)
        _    <- directory(base)
        lexical = segments.foldLeft(base)((acc, name) => acc.resolve(name))
        _        <- present(lexical)
        resolved <- walked(lexical, Set.empty)
        _        <- placed(base, resolved)
        _        <- directory(resolved)
        _        <- same(lexical, resolved)
        root     <- abs(resolved)
      yield root

  private def walked(start: Path, seen: Set[String]): Either[HooksRefuse, Path] =
    HomePath.real(start, seen).left.map {
      case WalkFault.Outside  => HooksRefuse.Outside
      case WalkFault.Dangling => HooksRefuse.Dangling
      case WalkFault.Loop     => HooksRefuse.Loop
      case WalkFault.BadPath  => HooksRefuse.BadPath
    }

  /** The hooks directory is that directory, not a symlink to somewhere else. */
  private def same(lexical: Path, resolved: Path): Either[HooksRefuse, Unit] =
    HomePath.unmoved(lexical, resolved).left.map {
      case WalkFault.Outside  => HooksRefuse.Moved
      case WalkFault.Dangling => HooksRefuse.Moved
      case WalkFault.Loop     => HooksRefuse.Moved
      case WalkFault.BadPath  => HooksRefuse.Moved
    }

  private def placed(parent: Path, child: Path): Either[HooksRefuse, Unit] =
    HomePath.within(parent, child).left.map {
      case WalkFault.Outside  => HooksRefuse.Outside
      case WalkFault.Dangling => HooksRefuse.Outside
      case WalkFault.Loop     => HooksRefuse.Outside
      case WalkFault.BadPath  => HooksRefuse.Outside
    }

  private def present(path: Path): Either[HooksRefuse, Unit] =
    if Files.exists(path, LinkOption.NOFOLLOW_LINKS) || Files.isSymbolicLink(path) then Right(())
    else Left(HooksRefuse.Absent)

  private def directory(path: Path): Either[HooksRefuse, Unit] =
    if Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS) then Right(())
    else Left(HooksRefuse.NotDirectory)

  private def abs(path: Path): Either[HooksRefuse, AbsPath] =
    AbsPath.from(path.toString) match
      case Right(value)                   => Right(value)
      case Left(AbsPathError.NotAbsolute) => Left(HooksRefuse.BadPath)
      case Left(AbsPathError.Illegal)     => Left(HooksRefuse.BadPath)
end HooksGrant
