package terret.session

import terret.model.ModelKey
import terret.permission.{Ceiling, Permission}
import terret.workspace.Workspace
import zio.json.*
import zio.{Chunk, IO, Ref, Semaphore, UIO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path, StandardCopyOption}

/** One terret session and the Grok session a restart resumes. `allow` is the effective ceiling. */
final case class SessionRow(
    session: SessionId,
    grok: SessionId,
    workspace: Workspace,
    allow: Ceiling,
    model: Option[ModelKey],
)

enum SessionIndexError:
  case Unreadable
  case Unwritable
  case Malformed

/** The session map. A missing file is empty. The file holds no transcript and no secrets. */
trait SessionIndex:
  def save(row: SessionRow): IO[SessionIndexError, Unit]
  def get(id: SessionId): IO[SessionIndexError, Option[SessionRow]]
  def byGrok(grok: SessionId): IO[SessionIndexError, Option[SessionRow]]

object SessionIndex:
  val FileName = "sessions.json"

  val empty: SessionIndex = new:
    def save(row: SessionRow): IO[SessionIndexError, Unit]                 = ZIO.unit
    def get(id: SessionId): IO[SessionIndexError, Option[SessionRow]]      = ZIO.succeed(None)
    def byGrok(grok: SessionId): IO[SessionIndexError, Option[SessionRow]] = ZIO.succeed(None)

  def file(path: Path): UIO[SessionIndex] =
    for
      lock <- Semaphore.make(1)
      rows <- Ref.make[Option[Chunk[SessionRow]]](None)
    yield FileIndex(path, lock, rows)

  private val mode = PosixFilePermissions.fromString("rw-------")

  private final case class Stored(
      session: String,
      grok: String,
      workspace: String,
      allow: Chunk[String],
      model: Option[String],
  ) derives JsonCodec

  private final case class Document(sessions: Chunk[Stored]) derives JsonCodec

  private final class FileIndex(
      path: Path,
      lock: Semaphore,
      cache: Ref[Option[Chunk[SessionRow]]],
  ) extends SessionIndex:
    def save(row: SessionRow): IO[SessionIndexError, Unit] =
      lock.withPermit {
        load.flatMap { current =>
          val next = current.filter(kept => kept.session != row.session && kept.grok != row.grok) :+ row
          ZIO.fromEither(write(next)) *> cache.set(Some(next))
        }
      }

    def get(id: SessionId): IO[SessionIndexError, Option[SessionRow]] =
      lock.withPermit(load.map(_.find(_.session == id)))

    def byGrok(grok: SessionId): IO[SessionIndexError, Option[SessionRow]] =
      lock.withPermit(load.map(_.find(_.grok == grok)))

    private def load: IO[SessionIndexError, Chunk[SessionRow]] =
      cache.get.flatMap {
        case Some(rows) => ZIO.succeed(rows)
        case None       => ZIO.fromEither(read).tap(rows => cache.set(Some(rows)))
      }

    /** Mode 0600 is set on the temp file before the rename, so the map is never created world-readable. */
    private def write(rows: Chunk[SessionRow]): Either[SessionIndexError, Unit] =
      val parent = Option(path.getParent).getOrElse(Path.of("."))
      try
        Files.createDirectories(parent)
        val tmp   = Files.createTempFile(parent, ".sessions-", ".tmp", PosixFilePermissions.asFileAttribute(mode))
        val wrote =
          try
            Files.writeString(tmp, Document(rows.map(stored)).toJson + "\n", StandardCharsets.UTF_8)
            Files.setPosixFilePermissions(tmp, mode)
            Files.move(tmp, path, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
            Files.setPosixFilePermissions(path, mode)
            Right(())
          catch
            case _: IOException | _: UnsupportedOperationException | _: SecurityException =>
              Left(SessionIndexError.Unwritable)
        wrote match
          case Left(_) =>
            try Files.deleteIfExists(tmp)
            catch case _: IOException => ()
            wrote
          case Right(_) => wrote
      catch
        case _: IOException | _: UnsupportedOperationException | _: SecurityException =>
          Left(SessionIndexError.Unwritable)

    private def read: Either[SessionIndexError, Chunk[SessionRow]] =
      try
        if !Files.exists(path) then Right(Chunk.empty)
        else
          Files.readString(path, StandardCharsets.UTF_8).fromJson[Document] match
            case Left(_)      => Left(SessionIndexError.Malformed)
            case Right(found) =>
              found.sessions
                .foldLeft[Either[SessionIndexError, Chunk[SessionRow]]](Right(Chunk.empty)) {
                  case (Left(error), _)    => Left(error)
                  case (Right(acc), entry) =>
                    decoded(entry) match
                      case Left(error) => Left(error)
                      case Right(row)  => Right(acc :+ row)
                }
                .flatMap(unique)
      catch case _: IOException | _: SecurityException => Left(SessionIndexError.Unreadable)

    private def unique(rows: Chunk[SessionRow]): Either[SessionIndexError, Chunk[SessionRow]] =
      val sessions = rows.map(_.session.value)
      val groks    = rows.map(_.grok.value)
      if sessions.distinct.length == sessions.length && groks.distinct.length == groks.length then Right(rows)
      else Left(SessionIndexError.Malformed)
  end FileIndex

  private def stored(row: SessionRow): Stored =
    Stored(
      row.session.value,
      row.grok.value,
      row.workspace.path.toString,
      Chunk.fromIterable(Permission.values.filter(row.allow.allow.contains).map(_.productPrefix)),
      row.model.map(_.value),
    )

  private def decoded(entry: Stored): Either[SessionIndexError, SessionRow] =
    for
      session   <- SessionId.from(entry.session).left.map(_ => SessionIndexError.Malformed)
      grok      <- SessionId.from(entry.grok).left.map(_ => SessionIndexError.Malformed)
      workspace <- Workspace.from(entry.workspace).left.map(_ => SessionIndexError.Malformed)
      allow     <- named(entry.allow)
      model     <- entry.model match
        case None        => Right(None)
        case Some("")    => Left(SessionIndexError.Malformed)
        case Some(value) => Right(Some(ModelKey(value)))
    yield SessionRow(session, grok, workspace, Ceiling(allow), model)

  private def named(allow: Chunk[String]): Either[SessionIndexError, Set[Permission]] =
    allow.foldLeft[Either[SessionIndexError, Set[Permission]]](Right(Set.empty)) {
      case (Left(error), _)   => Left(error)
      case (Right(acc), name) =>
        Permission.values.find(_.productPrefix == name) match
          case None        => Left(SessionIndexError.Malformed)
          case Some(found) => Right(acc + found)
    }
end SessionIndex
