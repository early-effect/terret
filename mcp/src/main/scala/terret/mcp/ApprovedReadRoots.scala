package terret.mcp

import terret.workspace.PersonalDirectories
import zio.{Chunk, IO, UIO, ZIO}

import java.nio.file.{Files, Path}
import java.util.Locale

/** Each startup approval pins both the configured spelling and its resolved directory. */
final class ApprovedReadRoots private (
    workspaceRoots: Chunk[ApprovedReadRoots.Root],
    toolRoot: Option[ApprovedReadRoots.Root],
    homes: Set[Path],
):
  import ApprovedReadRoots.*

  private[mcp] def workspace(path: Path): UIO[Boolean] =
    within(path, workspaceRoots, exact = false)

  private[mcp] def tools(path: Path): UIO[Boolean] =
    within(path, Chunk.fromIterable(toolRoot), exact = true)

  private def within(path: Path, roots: Chunk[Root], exact: Boolean): UIO[Boolean] =
    def covers(child: Path, parent: Path): Boolean =
      if exact then child == parent else child.startsWith(parent)
    val literal    = path.normalize
    val candidates = roots.filter(root => covers(literal, root.literal) || covers(literal, root.resolved))
    if candidates.isEmpty || forbidden(literal, homes) then ZIO.succeed(false)
    else
      realDirectory(literal).fold(
        _ => false,
        actual =>
          !forbidden(actual, homes) && candidates.exists { root =>
            val expected =
              if covers(literal, root.literal) then root.resolved.resolve(root.literal.relativize(literal))
              else literal
            actual == expected && covers(actual, root.resolved)
          },
      )
end ApprovedReadRoots

object ApprovedReadRoots:
  enum Error(val path: Path):
    case BroadOrProtected(override val path: Path) extends Error(path)
    case Unresolvable(override val path: Path)     extends Error(path)

    def detail: String = this match
      case BroadOrProtected(_) => "expected a narrow project directory outside protected personal directories"
      case Unresolvable(_)     => "expected an existing, resolvable directory"
  end Error

  private final case class Root(literal: Path, resolved: Path)

  val empty: ApprovedReadRoots = new ApprovedReadRoots(Chunk.empty, None, Set.empty)

  def validate(
      workspaceRoots: Chunk[Path],
      toolRoot: Option[Path],
      home: Path,
  ): IO[Error, ApprovedReadRoots] =
    if workspaceRoots.isEmpty && toolRoot.isEmpty then ZIO.succeed(empty)
    else
      val literalHome = Option.when(home.isAbsolute)(home.normalize)
      for
        actualHome <- ZIO.foreach(literalHome)(path => realDirectory(path).option).map(_.flatten)
        homes = Set.from(literalHome ++ actualHome)
        workspace <- ZIO.foreach(workspaceRoots)(validateRoot(_, homes))
        tools     <- ZIO.foreach(toolRoot)(validateRoot(_, homes))
      yield new ApprovedReadRoots(workspace, tools, homes)

  private def validateRoot(path: Path, homes: Set[Path]): IO[Error, Root] =
    val literal = path.normalize
    for
      _      <- ZIO.fail(Error.BroadOrProtected(path)).when(forbidden(literal, homes))
      actual <- realDirectory(literal).mapError(_ => Error.Unresolvable(path))
      _      <- ZIO.fail(Error.BroadOrProtected(path)).when(forbidden(actual, homes))
    yield Root(literal, actual)

  private def realDirectory(path: Path): IO[Throwable, Path] =
    ZIO.attemptBlocking {
      val real = path.toRealPath()
      if !Files.isDirectory(real) then throw new java.nio.file.NotDirectoryException(path.toString)
      real
    }

  private val dataVolume     = Path.of("/system/volumes/data")
  private val homeParents    = Set(Path.of("/users"), Path.of("/home"))
  private val networkVolumes = Set(Path.of("/volumes"), Path.of("/network"), Path.of("/net"))
  private val personal       = PersonalDirectories.macOS ++ Chunk(
    "Library/CloudStorage",
    "Library/Application Support/Chromium",
    "Library/Application Support/Microsoft Edge",
    "Library/Application Support/Arc",
    "Library/Application Support/Vivaldi",
    "Library/Application Support/com.operasoftware.Opera",
    "Library/Containers/com.apple.Safari",
    ".mozilla",
    ".config/chromium",
    ".config/google-chrome",
    ".config/BraveSoftware",
    ".config/microsoft-edge",
  )

  private def forbidden(path: Path, configuredHomes: Set[Path]): Boolean =
    def portable(value: Path): Path =
      val folded = Path.of(value.toString.toLowerCase(Locale.ROOT))
      if folded.startsWith(dataVolume) then Path.of("/").resolve(dataVolume.relativize(folded)) else folded
    def overlaps(left: Path, right: Path): Boolean = left.startsWith(right) || right.startsWith(left)

    val plain         = portable(path)
    val inferredHomes = homeParents.collect {
      case parent if plain.startsWith(parent) && plain.getNameCount > parent.getNameCount =>
        parent.resolve(plain.getName(parent.getNameCount))
    }
    val homes = configuredHomes.map(portable) ++ inferredHomes
    !plain.isAbsolute || plain.getNameCount == 0 ||
    homeParents.exists(_.startsWith(plain)) || networkVolumes.exists(overlaps(plain, _)) ||
    homes.exists { home =>
      home.startsWith(plain) || personal.exists(name => overlaps(plain, home.resolve(name.toLowerCase(Locale.ROOT))))
    }
  end forbidden
end ApprovedReadRoots
