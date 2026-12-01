package terret.git

import zio.{Chunk, IO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, InvalidPathException, LinkOption, Path}

/** Why a linked worktree did not yield git directories inside the project root. */
enum GitFault:
  case Escaped
  case Unreadable
  case BadPointer
  case Mismatch
  case BadPath

  def explain: String = this match
    case Escaped    => "git dir resolves outside the project root"
    case Unreadable => "git dir is unreadable"
    case BadPointer => "git dir pointer is rejected"
    case Mismatch   => "git dir does not match the common dir"
    case BadPath    => "git dir path cannot be granted"
end GitFault

/** Real admin directory and real common directory of one linked worktree. Both sit strictly inside `project`. */
final case class WorktreeGit(admin: Path, common: Path, project: Path)

/** Resolves the registered admin and common directories of a linked checkout.
  *
  * `locate(checkout, Some(project), Some(managedRoot))` permits the checkout in either boundary, but Git metadata must
  * stay inside the project. A normal repository is `None`.
  */
object GitLayout:
  def locate(
      workspace: Path,
      configured: Option[Path],
      worktreeRoot: Option[Path] = None,
  ): IO[GitFault, Option[WorktreeGit]] =
    pointer(workspace).flatMap {
      case None      => ZIO.succeed(None)
      case Some(raw) => linked(workspace, raw, configured, worktreeRoot).map(Some(_))
    }

  /** `child` is strictly inside `parent`. `/` and a path with `.` or `..` are outside. */
  def strictlyInside(parent: Path, child: Path): Boolean =
    parent.getNameCount > 0 && child != parent && child.startsWith(parent) && plain(parent) && plain(child)

  private[git] def plain(path: Path): Boolean = path == path.normalize

  private def linked(
      workspace: Path,
      raw: Path,
      configured: Option[Path],
      worktreeRoot: Option[Path],
  ): IO[GitFault, WorktreeGit] =
    for
      root     <- real(workspace)
      fromFile <- pointed(raw, workspace, configured)
      bound    <- configured match
        case Some(path) => real(path).map(Some(_))
        case None       => ZIO.succeed(None)
      _       <- ZIO.fail(GitFault.Escaped).when(bound.exists(path => !strictlyInside(path, fromFile)))
      admin   <- revParse(workspace, "--git-dir").flatMap(real)
      _       <- same(fromFile, admin)
      common  <- revParse(workspace, "--git-common-dir").flatMap(real)
      project <- boundary(root, bound, admin, common)
      _       <- checkoutBoundary(workspace, root, project, worktreeRoot)
      _       <- ZIO.fail(GitFault.Escaped).unless(strictlyInside(project, admin) && strictlyInside(project, common))
      _       <- ZIO.fromEither(underWorktrees(common, admin))
      _       <- backlink(admin, root.resolve(".git"))
      top     <- revParse(workspace, "--show-toplevel").flatMap(real)
      _       <- same(top, root)
    yield WorktreeGit(admin, common, project)

  private def same(file: Path, parsed: Path): IO[GitFault, Unit] =
    read(Files.isSameFile(file, parsed)).flatMap(matches => ZIO.fail(GitFault.Mismatch).unless(matches).unit)

  private def checkoutBoundary(
      workspace: Path,
      canonical: Path,
      project: Path,
      worktreeRoot: Option[Path],
  ): IO[GitFault, Unit] =
    if strictlyInside(project, canonical) then ZIO.unit
    else
      for
        path <- ZIO.fromOption(worktreeRoot).orElseFail(GitFault.Escaped)
        root <- ZIO.fromEither(WorktreeRoot.from(path.toString)).mapError(_ => GitFault.Escaped)
        base <- root.canonical(Some(project)).mapError(_ => GitFault.Escaped)
        _    <- ZIO.fail(GitFault.Escaped).unless(strictlyInside(base, canonical))
        safe <- read(WorktreeRoot.descendant(path, base, workspace)).flatMap { result =>
          ZIO.fromEither(result).mapError(_ => GitFault.Escaped)
        }
        _ <- same(safe, canonical)
      yield ()

  private def backlink(admin: Path, dot: Path): IO[GitFault, Unit] =
    val path = admin.resolve("gitdir")
    read(readSmall(path)).flatMap(ZIO.fromEither).flatMap { text =>
      ZIO.fromEither(parsePath(text)).flatMap { raw =>
        val pointed = admin.resolve(raw)
        read(Files.isSymbolicLink(pointed)).flatMap { link =>
          if link then ZIO.fail(GitFault.Mismatch)
          else
            real(pointed).flatMap { actual =>
              val parent = Option(actual.getParent).zip(Option(dot.getParent))
              ZIO.fail(GitFault.Mismatch).unless(actual.getFileName == dot.getFileName) *>
                ZIO.fromOption(parent).orElseFail(GitFault.Mismatch).flatMap((left, right) => same(left, right))
            }
        }
      }
    }

  private def boundary(
      workspace: Path,
      configured: Option[Path],
      admin: Path,
      common: Path,
  ): IO[GitFault, Path] =
    configured match
      case Some(root) => ZIO.succeed(root)
      case None       => ZIO.fromEither(nearest(workspace, admin, common))

  /** Nearest ancestor of `workspace` that strictly contains the workspace and both git dirs. `/` is refused. */
  private def nearest(workspace: Path, admin: Path, common: Path): Either[GitFault, Path] =
    def go(current: Path): Either[GitFault, Path] =
      if current.toString == "/" then Left(GitFault.Escaped)
      else if holds(current, workspace, admin, common) then Right(current)
      else
        Option(current.getParent) match
          case Some(parent) => go(parent)
          case None         => Left(GitFault.Escaped)
    Option(workspace.getParent) match
      case Some(parent) => go(parent)
      case None         => Left(GitFault.Escaped)

  private def holds(root: Path, workspace: Path, admin: Path, common: Path): Boolean =
    strictlyInside(root, workspace) && strictlyInside(root, admin) && strictlyInside(root, common)

  private def underWorktrees(common: Path, admin: Path): Either[GitFault, Unit] =
    if Option(admin.getParent).contains(common.resolve("worktrees")) then Right(()) else Left(GitFault.Mismatch)

  private def pointer(workspace: Path): IO[GitFault, Option[Path]] =
    val dot = workspace.resolve(".git")
    read {
      if !Files.isRegularFile(dot, LinkOption.NOFOLLOW_LINKS) then Right(None)
      else readSmall(dot).flatMap(parseGitdir(_, workspace))
    }.flatMap(ZIO.fromEither)

  private def readSmall(path: Path): Either[GitFault, String] =
    if !Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS) then Left(GitFault.BadPointer)
    else
      val input = Files.newInputStream(path, LinkOption.NOFOLLOW_LINKS)
      try
        val bytes = input.readNBytes(Cap + 1)
        if bytes.length > Cap then Left(GitFault.BadPointer) else Right(new String(bytes, StandardCharsets.UTF_8))
      finally input.close()

  // A relative `gitdir:` is relative to the `.git` file, which lives in the workspace.
  private def parseGitdir(text: String, workspace: Path): Either[GitFault, Option[Path]] =
    val stripped = text.stripSuffix("\n").stripSuffix("\r")
    if stripped.exists(illegal) then Left(GitFault.BadPointer)
    else if !stripped.startsWith("gitdir:") then Left(GitFault.BadPointer)
    else
      val raw = stripped.drop("gitdir:".length).trim
      if raw.isEmpty then Left(GitFault.BadPointer)
      else
        try
          val path = Path.of(raw)
          val abs  = if path.isAbsolute then path else workspace.resolve(path)
          Right(Some(abs))
        catch case _: InvalidPathException => Left(GitFault.BadPath)

  private def revParse(workspace: Path, flag: String): IO[GitFault, Path] =
    runGit(workspace, Chunk("--path-format=absolute", flag)).catchSome { case GitFault.BadPointer =>
      // Git before `--path-format` prints a path relative to the workspace.
      runGit(workspace, Chunk(flag)).map { path =>
        if path.isAbsolute then path else workspace.resolve(path)
      }
    }

  private def runGit(workspace: Path, args: Chunk[String]): IO[GitFault, Path] =
    GitCommand.run(workspace, Chunk("rev-parse") ++ args, Cap, GitFault.Unreadable: GitFault).flatMap { output =>
      if output.code != 0 then ZIO.fail(GitFault.BadPointer)
      else ZIO.fromEither(parsePath(output.text))
    }

  private def parsePath(raw: String): Either[GitFault, Path] =
    val text = raw.stripSuffix("\n").stripSuffix("\r")
    if text.isEmpty || text.exists(illegal) then Left(GitFault.BadPointer)
    else
      try Right(Path.of(text))
      catch case _: InvalidPathException => Left(GitFault.BadPath)

  /** A missing target is `Escaped` when its resolved path is outside the fence, and `Unreadable` when it stays inside.
    */
  private def pointed(path: Path, workspace: Path, configured: Option[Path]): IO[GitFault, Path] =
    val fence = configured match
      case Some(root) => root
      case None       => workspace
    real(fence).flatMap { bound =>
      ZIO
        .attemptBlocking(reveal(path, bound))
        .refineOrDie { case _: IOException | _: SecurityException | _: InvalidPathException =>
          GitFault.Unreadable
        }
        .flatMap(ZIO.fromEither)
    }

  private def reveal(path: Path, bound: Path): Either[GitFault, Path] =
    try Right(path.toRealPath())
    catch
      case _: java.nio.file.NoSuchFileException =>
        absent(path.toAbsolutePath.normalize, path.toAbsolutePath.normalize, bound, 0)
      case _: IOException | _: SecurityException | _: InvalidPathException =>
        absent(path.toAbsolutePath.normalize, path.toAbsolutePath.normalize, bound, 0) match
          case Left(GitFault.Escaped) => Left(GitFault.Escaped)
          case _                      => Left(GitFault.Unreadable)

  private def absent(original: Path, cursor: Path, bound: Path, depth: Int): Either[GitFault, Path] =
    if depth > 40 || !plain(original) then Left(GitFault.BadPath)
    else if Files.isSymbolicLink(cursor) then
      val link = Files.readSymbolicLink(cursor)
      val base = Option(cursor.getParent).map(parent => parent.resolve(link)).getOrElse(link)
      val next = (if link.isAbsolute then link else base).normalize
      if next == cursor.normalize then Left(GitFault.BadPath)
      else absent(next, next, bound, depth + 1)
    else if Files.exists(cursor, LinkOption.NOFOLLOW_LINKS) then
      try
        val suffix   = cursor.relativize(original)
        val resolved = cursor.toRealPath().resolve(suffix).normalize
        if !plain(resolved) then Left(GitFault.BadPath)
        else place(resolved, bound)
      catch case _: IOException | _: SecurityException | _: InvalidPathException => Left(GitFault.Unreadable)
    else
      Option(cursor.getParent) match
        case Some(parent) => absent(original, parent, bound, depth + 1)
        case None         => place(original, bound)

  private def place(path: Path, bound: Path): Either[GitFault, Path] =
    if strictlyInside(bound, path) then Left(GitFault.Unreadable) else Left(GitFault.Escaped)

  private def real(path: Path): IO[GitFault, Path] = read(path.toRealPath())

  private def read[A](value: => A): IO[GitFault, A] =
    ZIO.attemptBlocking(value).refineOrDie { case _: IOException | _: SecurityException | _: InvalidPathException =>
      GitFault.Unreadable
    }

  private def illegal(ch: Char): Boolean =
    ch < ' ' || ch == '\u007f'

  private val Cap: Int = 4096
end GitLayout
