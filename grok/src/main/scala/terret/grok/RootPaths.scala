package terret.grok

import zio.{Chunk, IO, NonEmptyChunk, ZIO}

import java.nio.file.{
  AccessDeniedException,
  FileSystemLoopException,
  Files,
  InvalidPathException,
  LinkOption,
  NoSuchFileException,
  NotDirectoryException,
  Path,
}
import java.nio.file.attribute.BasicFileAttributes
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*

/** Validated root spellings and the metadata needed to traverse their symlink chain. */
final class RootPaths private (
    val literal: AbsPath,
    val resolved: AbsPath,
    val ancestors: Chunk[AbsPath],
    val links: Chunk[AbsPath],
):
  val aliases: NonEmptyChunk[AbsPath] =
    if literal == resolved then NonEmptyChunk(literal)
    else NonEmptyChunk(literal, resolved)

object RootPaths:
  private val MaxLinks = 40

  private final case class Evidence(ancestors: Chunk[AbsPath], links: Chunk[AbsPath]):
    def parents(path: Path): Either[RootPathError, Evidence] =
      @tailrec
      def collect(current: Path, found: Chunk[AbsPath]): Either[RootPathError, Chunk[AbsPath]] =
        Option(current.getParent) match
          case None         => Right(found)
          case Some(parent) =>
            validated(parent) match
              case Left(error) => Left(error)
              case Right(abs)  => collect(parent, append(found, abs))
      collect(path, ancestors).map(found => copy(ancestors = found))

    def ancestor(path: Path): Either[RootPathError, Evidence] =
      validated(path).map(abs => copy(ancestors = append(ancestors, abs)))

    def link(path: AbsPath): Evidence = copy(links = append(links, path))
  end Evidence

  private final case class Traversal(
      current: Path,
      remaining: List[Path],
      evidence: Evidence,
      seen: Set[Path],
      hops: Int,
  )

  /** Retains the literal alias and permits absent descendants only below a known directory. Intermediate links and
    * ancestors carry metadata access, not subtree grants. The initial spelling is normalized lexically; link targets
    * apply `..` only after preceding components resolve. Parent traversal through an absent prefix is refused.
    *
    * For example, `/alias/new` retains that spelling and its final target, plus every link traversed between them.
    */
  def resolve(path: Path): IO[RootPathError, RootPaths] =
    for
      _ <- ZIO.fromEither(AbsPath.from(path.toString)).mapError(RootPathError.InvalidLiteral(path.toString, _))
      normalized = path.normalize
      literal <- ZIO
        .fromEither(AbsPath.from(normalized.toString))
        .mapError(RootPathError.InvalidLiteral(normalized.toString, _))
      evidence <- ZIO.fromEither(Evidence(Chunk.empty, Chunk.empty).parents(normalized))
      root     <- ZIO
        .fromOption(Option(normalized.getRoot))
        .orElseFail(RootPathError.InvalidLiteral(path.toString, AbsPathError.NotAbsolute))
      attrs  <- attributes(root).someOrFail(RootPathError.ResolutionFailed(root))
      _      <- ZIO.fail(RootPathError.NotDirectory(root)).unless(attrs.isDirectory)
      result <- walk(Traversal(root, normalized.iterator.asScala.toList, evidence, Set.empty, 0))
      (resolved, found) = result
    yield new RootPaths(literal, resolved, found.ancestors, found.links)

  private def walk(state: Traversal): IO[RootPathError, (AbsPath, Evidence)] =
    state.remaining match
      case Nil                                                           => finish(state.current, state.evidence)
      case name :: rest if name.toString == "." || name.toString == ".." =>
        val candidate = state.current.resolve(name)
        attributes(candidate).someOrFail(RootPathError.ResolutionFailed(candidate)).flatMap { attrs =>
          if !attrs.isDirectory then ZIO.fail(RootPathError.NotDirectory(candidate))
          else
            val current =
              if name.toString == ".." then Option(state.current.getParent).getOrElse(state.current)
              else state.current
            walk(state.copy(current = current, remaining = rest))
        }
      case name :: rest =>
        val candidate = state.current.resolve(name)
        attributes(candidate).flatMap:
          case None if rest.exists(_.toString == "..") =>
            ZIO.fail(RootPathError.MissingPrefix(candidate))
          case None =>
            val suffix = rest.filterNot(_.toString == ".")
            finish(suffix.foldLeft(candidate)(_.resolve(_)), state.evidence)
          case Some(attrs) if attrs.isSymbolicLink                => follow(candidate, rest, state)
          case Some(attrs) if rest.nonEmpty && !attrs.isDirectory =>
            ZIO.fail(RootPathError.NotDirectory(candidate))
          case Some(_) =>
            val evidence =
              if rest.nonEmpty then ZIO.fromEither(state.evidence.ancestor(candidate))
              else ZIO.succeed(state.evidence)
            evidence.flatMap(found => walk(state.copy(current = candidate, remaining = rest, evidence = found)))

  private def follow(candidate: Path, rest: List[Path], state: Traversal): IO[RootPathError, (AbsPath, Evidence)] =
    val pending = rest.foldLeft(candidate)(_.resolve(_))
    if state.hops >= MaxLinks || state.seen.contains(pending) then ZIO.fail(RootPathError.Loop(candidate))
    else
      for
        link   <- ZIO.fromEither(validated(candidate))
        target <- ZIO.attemptBlocking(Files.readSymbolicLink(candidate)).mapError(error => failure(candidate, error))
        absolute = if target.isAbsolute then target else state.current.resolve(target)
        expanded = rest.foldLeft(absolute)(_.resolve(_))
        _    <- ZIO.fromEither(validated(expanded))
        root <- ZIO
          .fromOption(Option(expanded.getRoot))
          .orElseFail(RootPathError.InvalidResolved(expanded.toString, AbsPathError.NotAbsolute))
        result <- walk(
          Traversal(
            root,
            expanded.iterator.asScala.toList,
            state.evidence.link(link),
            state.seen + pending,
            state.hops + 1,
          )
        )
      yield result

  private def finish(path: Path, evidence: Evidence): IO[RootPathError, (AbsPath, Evidence)] =
    ZIO.fromEither:
      for
        resolved <- validated(path)
        found    <- evidence.parents(path)
      yield (resolved, found)

  private def attributes(path: Path): IO[RootPathError, Option[BasicFileAttributes]] =
    val read = ZIO.attemptBlocking:
      try Some(Files.readAttributes(path, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS))
      catch case _: NoSuchFileException => None
    read.mapError(error => failure(path, error))

  private def failure(path: Path, error: Throwable): RootPathError = error match
    case _: AccessDeniedException | _: SecurityException => RootPathError.AccessDenied(path)
    case _: FileSystemLoopException                      => RootPathError.Loop(path)
    case _: NotDirectoryException                        => RootPathError.NotDirectory(path)
    case _: InvalidPathException                         => RootPathError.InvalidPath(path.toString)
    case _                                               => RootPathError.ResolutionFailed(path)

  private def validated(path: Path): Either[RootPathError, AbsPath] =
    AbsPath.from(path.toString).left.map(RootPathError.InvalidResolved(path.toString, _))

  private def append(paths: Chunk[AbsPath], path: AbsPath): Chunk[AbsPath] =
    if paths.contains(path) then paths else paths :+ path
end RootPaths

enum RootPathError:
  case InvalidLiteral(path: String, error: AbsPathError)
  case InvalidResolved(path: String, error: AbsPathError)
  case ResolutionFailed(path: Path)
  case AccessDenied(path: Path)
  case Loop(path: Path)
  case NotDirectory(path: Path)
  case MissingPrefix(path: Path)
  case InvalidPath(path: String)

  def render: String = this match
    case InvalidLiteral(path, error)  => s"invalid literal root ${escaped(path)}: ${reason(error)}"
    case InvalidResolved(path, error) => s"invalid resolved root ${escaped(path)}: ${reason(error)}"
    case ResolutionFailed(path)       => s"could not resolve root ${escaped(path.toString)}: filesystem IO failure"
    case AccessDenied(path)           => s"could not resolve root ${escaped(path.toString)}: access denied"
    case Loop(path)          => s"could not resolve root ${escaped(path.toString)}: symlink cycle or traversal limit"
    case NotDirectory(path)  => s"could not resolve root ${escaped(path.toString)}: path prefix is not a directory"
    case MissingPrefix(path) =>
      s"could not resolve root ${escaped(path.toString)}: cannot traverse .. through a missing prefix"
    case InvalidPath(path) => s"could not resolve root ${escaped(path)}: invalid filesystem path"

  private def reason(error: AbsPathError): String = error match
    case AbsPathError.NotAbsolute => "path must be absolute and nonempty"
    case AbsPathError.Illegal     => "path contains control characters"

  private def escaped(path: String): String =
    path.flatMap(ch => if ch < ' ' || ch == '\u007f' then f"\\u${ch.toInt}%04x" else ch.toString)
end RootPathError
