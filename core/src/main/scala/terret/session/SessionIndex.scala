package terret.session

import terret.model.ModelKey
import terret.permission.{Ceiling, Permission, SessionTools, ToolGrant}
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.{Chunk, IO, Ref, Semaphore, UIO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.UUID

/** What a restart needs to point grok at one session. Grok stores the conversation. */
final case class SessionRow(
    session: SessionId,
    workspace: Workspace,
    allow: Ceiling,
    model: Option[ModelKey],
    tools: SessionTools,
    grokHistory: Option[UUID] = None,
)

enum SessionIndexError:
  case Unreadable
  case Unwritable
  case Malformed

/** The session map. A missing file is empty. One bad row is skipped. The file holds no transcript and no secrets. */
trait SessionIndex:
  def save(row: SessionRow): IO[SessionIndexError, Unit]
  def get(id: SessionId): IO[SessionIndexError, Option[SessionRow]]
  def forget(workspace: Workspace): IO[SessionIndexError, Unit]

object SessionIndex:
  val FileName = "sessions.json"

  val empty: SessionIndex = new:
    def save(row: SessionRow): IO[SessionIndexError, Unit]            = ZIO.unit
    def get(id: SessionId): IO[SessionIndexError, Option[SessionRow]] = ZIO.succeed(None)
    def forget(workspace: Workspace): IO[SessionIndexError, Unit]     = ZIO.unit

  def file(path: Path): UIO[SessionIndex] =
    for
      lock <- Semaphore.make(1)
      rows <- Ref.make[Option[Chunk[SessionRow]]](None)
    yield FileIndex(path, lock, rows)

  private val dirMode  = PosixFilePermissions.fromString("rwx------")
  private val fileMode = PosixFilePermissions.fromString("rw-------")

  /** `narrowed` false is `Unset`. `narrowed` true is this session's grant, and an empty chunk refuses every server. */
  private final case class StoredTools(grants: Chunk[StoredGrant], narrowed: Boolean) derives JsonCodec

  private final case class StoredGrant(server: String, tools: Option[Chunk[String]]) derives JsonCodec

  private final case class Stored(
      session: String,
      workspace: String,
      allow: Chunk[String],
      model: Option[String],
      tools: StoredTools,
      grokHistory: Option[UUID],
  ) derives JsonCodec

  private final case class Document(sessions: Chunk[Json]) derives JsonCodec

  private enum RowFault:
    case Session
    case Workspace
    case Allow
    case Model
    case Tools
    case Row
    case Duplicate

  private final class FileIndex(
      path: Path,
      lock: Semaphore,
      cache: Ref[Option[Chunk[SessionRow]]],
  ) extends SessionIndex:
    def save(row: SessionRow): IO[SessionIndexError, Unit] =
      lock.withPermit {
        load.flatMap { current =>
          val next = current.filter(_.session != row.session) :+ row
          write(next) *> cache.set(Some(next))
        }
      }

    def get(id: SessionId): IO[SessionIndexError, Option[SessionRow]] =
      lock.withPermit(load.map(_.find(_.session == id)))

    def forget(workspace: Workspace): IO[SessionIndexError, Unit] =
      lock.withPermit {
        load.flatMap { current =>
          val kept = current.filterNot(_.workspace.path.startsWith(workspace.path))
          if kept == current then ZIO.unit else write(kept) *> cache.set(Some(kept))
        }
      }

    private def load: IO[SessionIndexError, Chunk[SessionRow]] =
      cache.get.flatMap {
        case Some(rows) => ZIO.succeed(rows)
        case None       => read.tap(rows => cache.set(Some(rows)))
      }

    /** The state directory is created at 0700. The temp file is 0600 before the rename. */
    private def write(rows: Chunk[SessionRow]): IO[SessionIndexError, Unit] =
      Option(path.getParent) match
        case None         => ZIO.fail(SessionIndexError.Unwritable)
        case Some(parent) =>
          prepare(parent) *>
            ZIO
              .attemptBlocking(
                Files.createTempFile(parent, ".sessions-", ".tmp", PosixFilePermissions.asFileAttribute(fileMode))
              )
              .refineOrDie(unwritable)
              .flatMap { tmp =>
                val body = ZIO
                  .attemptBlocking {
                    Files.writeString(tmp, render(rows), StandardCharsets.UTF_8)
                    Files.setPosixFilePermissions(tmp, fileMode)
                    Files.move(tmp, path, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
                    Files.setPosixFilePermissions(path, fileMode)
                  }
                  .refineOrDie(unwritable)
                  .unit
                body.catchAll { error =>
                  discard(tmp) *> ZIO.fail(error)
                }
              }

    private def read: IO[SessionIndexError, Chunk[SessionRow]] =
      ZIO.attemptBlocking(Files.exists(path)).refineOrDie(unreadable).flatMap {
        case false => ZIO.succeed(Chunk.empty)
        case true  =>
          ZIO
            .attemptBlocking(Files.readString(path, StandardCharsets.UTF_8))
            .refineOrDie(unreadable)
            .flatMap { text =>
              ZIO.fromEither(text.fromJson[Document]).orElseFail(SessionIndexError.Malformed).flatMap { found =>
                ZIO.foldLeft(found.sessions)(Chunk.empty[SessionRow]) { (acc, entry) =>
                  accept(acc, entry)
                }
              }
            }
      }

    private def accept(acc: Chunk[SessionRow], entry: Json): UIO[Chunk[SessionRow]] =
      decoded(entry) match
        case Left(fault) =>
          ZIO.logWarning(s"skipped session row: ${fault.productPrefix}").as(acc)
        case Right(row) if acc.exists(_.session == row.session) =>
          ZIO.logWarning(s"skipped session row: ${RowFault.Duplicate.productPrefix}").as(acc)
        case Right(row) =>
          ZIO.succeed(acc :+ row)
  end FileIndex

  private def prepare(parent: Path): IO[SessionIndexError, Unit] =
    ZIO.attemptBlocking(Files.exists(parent)).refineOrDie(unwritable).flatMap { exists =>
      val created =
        if exists then ZIO.unit
        else
          ZIO
            .attemptBlocking(Files.createDirectories(parent, PosixFilePermissions.asFileAttribute(dirMode)))
            .refineOrDie(unwritable)
            .unit
      created *> ZIO.attemptBlocking(Files.setPosixFilePermissions(parent, dirMode)).refineOrDie(unwritable).unit
    }

  private def discard(tmp: Path): IO[SessionIndexError, Unit] =
    ZIO.attemptBlocking(Files.deleteIfExists(tmp)).refineOrDie(unwritable).unit

  private val unwritable: PartialFunction[Throwable, SessionIndexError] =
    case _: IOException | _: SecurityException | _: UnsupportedOperationException =>
      SessionIndexError.Unwritable

  private val unreadable: PartialFunction[Throwable, SessionIndexError] =
    case _: IOException | _: SecurityException =>
      SessionIndexError.Unreadable

  private def render(rows: Chunk[SessionRow]): String =
    val body = rows.map(row => stored(row).toJson).mkString(",")
    s"""{"sessions":[$body]}\n"""

  private def stored(row: SessionRow): Stored =
    val tools = row.tools match
      case SessionTools.Unset          => StoredTools(Chunk.empty, narrowed = false)
      case SessionTools.Chosen(grants) =>
        StoredTools(
          grants.map(grant => StoredGrant(grant.server, grant.tools.map(Chunk.fromIterable))),
          narrowed = true,
        )
    Stored(
      row.session.value,
      row.workspace.path.toString,
      Chunk.fromIterable(Permission.values.filter(row.allow.allow.contains).map(_.productPrefix)),
      row.model.map(_.value),
      tools,
      row.grokHistory,
    )

  private def decoded(entry: Json): Either[RowFault, SessionRow] =
    entry.as[Stored].left.map(_ => RowFault.Row).flatMap { found =>
      for
        session   <- SessionId.from(found.session).left.map(_ => RowFault.Session)
        workspace <- Workspace.from(found.workspace).left.map(_ => RowFault.Workspace)
        allow     <- named(found.allow)
        model     <- found.model match
          case None        => Right(None)
          case Some("")    => Left(RowFault.Model)
          case Some(value) => Right(Some(ModelKey(value)))
        tools <- toolsOf(found.tools)
      yield SessionRow(session, workspace, Ceiling(allow), model, tools, found.grokHistory)
    }

  private def toolsOf(tools: StoredTools): Either[RowFault, SessionTools] =
    if !tools.narrowed && tools.grants.nonEmpty then Left(RowFault.Tools)
    else if !tools.narrowed then Right(SessionTools.Unset)
    else
      tools.grants
        .foldLeft[Either[RowFault, Chunk[ToolGrant]]](Right(Chunk.empty)) {
          case (Left(fault), _)    => Left(fault)
          case (Right(acc), grant) =>
            if grant.server.isEmpty then Left(RowFault.Tools)
            else Right(acc :+ ToolGrant(grant.server, grant.tools.map(_.toSet)))
        }
        .map(SessionTools.Chosen(_))

  private def named(allow: Chunk[String]): Either[RowFault, Set[Permission]] =
    allow.foldLeft[Either[RowFault, Set[Permission]]](Right(Set.empty)) {
      case (Left(fault), _)   => Left(fault)
      case (Right(acc), name) =>
        Permission.values.find(_.productPrefix == name) match
          case None        => Left(RowFault.Allow)
          case Some(found) => Right(acc + found)
    }
end SessionIndex
