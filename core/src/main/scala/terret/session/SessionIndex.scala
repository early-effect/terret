package terret.session

import terret.harness.{ContinuationRef, HarnessKey, SavedContinuation}
import terret.model.ModelKey
import terret.permission.{Ceiling, Permission, SessionTools, ToolGrant}
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.{Chunk, IO, Ref, Semaphore, UIO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, NoSuchFileException, Path, StandardCopyOption, StandardOpenOption}
import java.util.UUID
import scala.collection.immutable.VectorMap

final case class SessionRow(
    session: SessionId,
    workspace: Workspace,
    allow: Ceiling,
    model: Option[ModelKey],
    tools: SessionTools,
    continuation: SavedContinuation = SavedContinuation.ProcessLocal,
    closure: Option[SessionClosure] = None,
)

enum SessionIndexError:
  case Unreadable, Unwritable, Malformed

enum CheckpointReceipt:
  case Durable, ProcessLocal

/** Stores session metadata and non-secret continuation references. A missing file is empty. */
trait SessionIndex:
  final def save(row: SessionRow): IO[SessionIndexError, Unit] = publish(row)(_ => ZIO.unit)

  /** `onCommit` runs at publication, under the commit mask. It must be short and must not call the index. */
  def publish(row: SessionRow)(onCommit: CheckpointReceipt => UIO[Unit]): IO[SessionIndexError, Unit]
  def checkpoint(id: SessionId, ref: ContinuationRef): IO[SessionIndexError, CheckpointReceipt]
  def get(id: SessionId): IO[SessionIndexError, Option[SessionRow]]
  def end(id: SessionId, closure: SessionClosure): IO[SessionIndexError, Unit]

  /** Removes one row. A missing id is already gone. */
  def drop(id: SessionId): IO[SessionIndexError, Unit]
  def forget(workspace: Workspace): IO[SessionIndexError, Chunk[SavedContinuation]]
end SessionIndex

object SessionIndex:
  val FileName = "sessions.json"

  val empty: SessionIndex = new:
    def publish(row: SessionRow)(onCommit: CheckpointReceipt => UIO[Unit]): IO[SessionIndexError, Unit] =
      ZIO.suspendSucceed(onCommit(CheckpointReceipt.ProcessLocal)).uninterruptible

    def checkpoint(id: SessionId, ref: ContinuationRef): IO[SessionIndexError, CheckpointReceipt] =
      ZIO.succeed(CheckpointReceipt.ProcessLocal)

    def get(id: SessionId): IO[SessionIndexError, Option[SessionRow]]                 = ZIO.none
    def end(id: SessionId, closure: SessionClosure): IO[SessionIndexError, Unit]      = ZIO.unit
    def drop(id: SessionId): IO[SessionIndexError, Unit]                              = ZIO.unit
    def forget(workspace: Workspace): IO[SessionIndexError, Chunk[SavedContinuation]] = ZIO.succeed(Chunk.empty)

  /** One index owns writes to `path`. A fresh index reads the latest committed file. */
  def file(path: Path): UIO[SessionIndex] =
    for
      lock <- Semaphore.make(1)
      rows <- Ref.make[Option[Rows]](None)
    yield FileIndex(path, lock, rows)

  private val dirMode  = PosixFilePermissions.fromString("rwx------")
  private val fileMode = PosixFilePermissions.fromString("rw-------")

  private final case class StoredTools(grants: Chunk[StoredGrant], narrowed: Boolean) derives JsonDecoder
  private final case class StoredGrant(server: String, tools: Option[Chunk[String]]) derives JsonDecoder
  private final case class Identity(session: String) derives JsonDecoder
  private final case class Stored(allow: Chunk[String], model: Option[String], tools: StoredTools) derives JsonDecoder
  private final case class StoredRef(harness: String, version: Int, payload: String) derives JsonDecoder
  private final case class LegacyPayload(sessionId: String, history: Option[UUID]) derives JsonEncoder

  private enum RowFault:
    case Session, Workspace, Allow, Model, Tools, Row, Duplicate, Continuation, Closure

  private final case class Indexed(workspace: Option[Workspace], metadata: Option[SessionRow], raw: Json.Obj)
  private type Rows = VectorMap[SessionId, Indexed]

  private final class FileIndex(path: Path, lock: Semaphore, cache: Ref[Option[Rows]]) extends SessionIndex:
    def publish(row: SessionRow)(onCommit: CheckpointReceipt => UIO[Unit]): IO[SessionIndexError, Unit] =
      lock.withPermit {
        for
          _       <- ensureWritable(row.continuation)
          current <- load
          _       <- ZIO.fail(SessionIndexError.Unwritable).when(current.get(row.session).exists(_.metadata.isEmpty))
          next = current.updated(row.session, Indexed(Some(row.workspace), Some(row), stored(row)))
          _ <- commit(next)(onCommit(CheckpointReceipt.Durable))
        yield ()
      }

    def checkpoint(id: SessionId, ref: ContinuationRef): IO[SessionIndexError, CheckpointReceipt] =
      lock.withPermit {
        val saved = SavedContinuation.Saved(ref)
        for
          _       <- ensureWritable(saved)
          current <- load
          entry   <- ZIO.fromOption(current.get(id)).orElseFail(SessionIndexError.Unwritable)
          row     <- ZIO.fromOption(entry.metadata).orElseFail(SessionIndexError.Unwritable)
          _       <- row.continuation match
            case SavedContinuation.Saved(prior) if prior.harness != ref.harness =>
              ZIO.fail(SessionIndexError.Unwritable)
            case SavedContinuation.ProcessLocal | SavedContinuation.Pending | SavedContinuation.Saved(_) => ZIO.unit
          next = entry.copy(metadata = Some(row.copy(continuation = saved)), raw = withContinuation(entry.raw, saved))
          _ <- commit(current.updated(id, next))(ZIO.unit)
        yield CheckpointReceipt.Durable
      }

    def get(id: SessionId): IO[SessionIndexError, Option[SessionRow]] =
      cache.get
        .flatMap {
          case Some(rows) => ZIO.succeed(rows)
          case None       => lock.withPermit(load)
        }
        .map(_.get(id).flatMap(_.metadata))

    def end(id: SessionId, closure: SessionClosure): IO[SessionIndexError, Unit] =
      lock.withPermit {
        for
          current <- load
          entry   <- ZIO.fromOption(current.get(id)).orElseFail(SessionIndexError.Unwritable)
          row     <- ZIO.fromOption(entry.metadata).orElseFail(SessionIndexError.Unwritable)
          next = row.copy(closure = Some(closure))
          _ <- commit(current.updated(id, entry.copy(metadata = Some(next), raw = withClosure(entry.raw, closure))))(
            ZIO.unit
          )
        yield ()
      }

    def drop(id: SessionId): IO[SessionIndexError, Unit] =
      lock.withPermit {
        load.flatMap { current =>
          if current.contains(id) then commit(current.removed(id))(ZIO.unit) else ZIO.unit
        }
      }

    def forget(workspace: Workspace): IO[SessionIndexError, Chunk[SavedContinuation]] =
      lock.withPermit {
        load.flatMap { current =>
          val dropped = current.filter { (_, entry) => entry.workspace.exists(_.path.startsWith(workspace.path)) }
          val kept    = current.filterNot { (id, _) => dropped.contains(id) }
          val saved   = Chunk.fromIterator(dropped.valuesIterator).flatMap { entry =>
            entry.metadata match
              case Some(row) =>
                row.continuation match
                  case saved @ SavedContinuation.Saved(_)                         => Chunk(saved)
                  case SavedContinuation.ProcessLocal | SavedContinuation.Pending => Chunk.empty
              case None => Chunk.empty
          }
          val write = if dropped.isEmpty then ZIO.unit else commit(kept)(ZIO.unit)
          write.as(saved)
        }
      }

    private def load: IO[SessionIndexError, Rows] =
      cache.get.flatMap {
        case Some(rows) => ZIO.succeed(rows)
        case None       => read.tap(rows => cache.set(Some(rows)))
      }

    private def commit(rows: Rows)(onCommit: => UIO[Unit]): IO[SessionIndexError, Unit] =
      Option(path.getParent) match
        case None         => ZIO.fail(SessionIndexError.Unwritable)
        case Some(parent) =>
          ZIO.scoped {
            for
              _   <- prepare(parent)
              tmp <- ZIO.acquireRelease(
                ZIO
                  .attemptBlocking(
                    Files.createTempFile(parent, ".sessions-", ".tmp", PosixFilePermissions.asFileAttribute(fileMode))
                  )
                  .refineOrDie(unwritable)
              )(discard)
              text <- ZIO.succeed(render(rows))
              // The scope can unlink an interrupted write's file before the blocking operation returns.
              _ <- ZIO
                .attemptBlocking {
                  Files.setPosixFilePermissions(tmp, fileMode)
                  Files.writeString(tmp, text, UTF_8, StandardOpenOption.WRITE, StandardOpenOption.TRUNCATE_EXISTING)
                }
                .refineOrDie(unwritable)
              move = ZIO
                .attemptBlocking(
                  Files.move(tmp, path, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
                )
                .refineOrDie(unwritable)
              _ <- (move *> cache.set(Some(rows)) *> ZIO.suspendSucceed(onCommit)).uninterruptible
            yield ()
          }

    private def read: IO[SessionIndexError, Rows] =
      ZIO
        .attemptBlocking {
          try Some(Files.readString(path, UTF_8))
          catch case _: NoSuchFileException => None
        }
        .refineOrDie(unreadable)
        .flatMap {
          case None       => ZIO.succeed(VectorMap.empty)
          case Some(text) =>
            val sessions = text
              .fromJson[Json]
              .toOption
              .collect { case obj: Json.Obj => obj }
              .flatMap(obj => field(obj, "sessions").collect { case Json.Arr(entries) => entries })
            ZIO.fromOption(sessions).orElseFail(SessionIndexError.Malformed).flatMap { entries =>
              ZIO.foldLeft(entries)(VectorMap.empty[SessionId, Indexed])(accept)
            }
        }

    private def accept(acc: Rows, entry: Json): UIO[Rows] =
      indexed(entry) match
        case Left(fault) =>
          ZIO.logWarning(s"skipped session row: ${fault.productPrefix}").as(acc)
        case Right((id, _)) if acc.contains(id) =>
          ZIO.logWarning(s"skipped session row: ${RowFault.Duplicate.productPrefix}").as(acc)
        case Right((id, row)) => ZIO.succeed(acc.updated(id, row))
  end FileIndex

  private def ensureWritable(continuation: SavedContinuation): IO[SessionIndexError, Unit] =
    continuation match
      case SavedContinuation.Saved(ref) if ref.version == 0 => ZIO.fail(SessionIndexError.Unwritable)
      case SavedContinuation.ProcessLocal | SavedContinuation.Pending | SavedContinuation.Saved(_) => ZIO.unit

  private def prepare(parent: Path): IO[SessionIndexError, Unit] =
    ZIO
      .attemptBlocking {
        if !Files.exists(parent) then Files.createDirectories(parent, PosixFilePermissions.asFileAttribute(dirMode))
        Files.setPosixFilePermissions(parent, dirMode)
      }
      .refineOrDie(unwritable)
      .unit

  private def discard(tmp: Path): UIO[Unit] =
    ZIO
      .attemptBlocking(Files.deleteIfExists(tmp))
      .refineOrDie(unwritable)
      .catchAll { _ =>
        ZIO.logWarning("could not discard session index temp file").as(false)
      }
      .unit

  private val unwritable: PartialFunction[Throwable, SessionIndexError] =
    case _: IOException | _: SecurityException | _: UnsupportedOperationException => SessionIndexError.Unwritable

  private val unreadable: PartialFunction[Throwable, SessionIndexError] =
    case _: IOException | _: SecurityException => SessionIndexError.Unreadable

  private def render(rows: Rows): String =
    Json.Obj("sessions" -> Json.Arr(Chunk.fromIterator(rows.valuesIterator.map(_.raw)))).toJson + "\n"

  private def stored(row: SessionRow): Json.Obj =
    val allow  = Permission.values.iterator.filter(row.allow.allow.contains).map(p => Json.Str(p.productPrefix))
    val fields = Chunk(
      "session"      -> Json.Str(row.session.value),
      "workspace"    -> Json.Str(row.workspace.path.toString),
      "allow"        -> Json.Arr(Chunk.fromIterator(allow)),
      "model"        -> row.model.fold[Json](Json.Null)(key => Json.Str(key.value)),
      "tools"        -> storedTools(row.tools),
      "continuation" -> storedContinuation(row.continuation),
    ) ++ row.closure.map(closure => "closure" -> Json.Str(closure.productPrefix))
    Json.Obj(fields)

  private def storedTools(tools: SessionTools): Json.Obj = tools match
    case SessionTools.Unset          => Json.Obj("grants" -> Json.Arr(Chunk.empty), "narrowed" -> Json.Bool(false))
    case SessionTools.Chosen(grants) =>
      val stored = grants.map { grant =>
        val server = "server" -> Json.Str(grant.server)
        grant.tools match
          case None        => Json.Obj(server)
          case Some(names) =>
            Json.Obj(server, "tools" -> Json.Arr(Chunk.fromIterable(names.toList.sorted.map(Json.Str(_)))))
      }
      Json.Obj("grants" -> Json.Arr(stored), "narrowed" -> Json.Bool(true))

  private def storedContinuation(continuation: SavedContinuation): Json.Obj = continuation match
    case SavedContinuation.ProcessLocal => Json.Obj("kind" -> Json.Str("process-local"))
    case SavedContinuation.Pending      => Json.Obj("kind" -> Json.Str("pending"))
    case SavedContinuation.Saved(ref)   =>
      Json.Obj(
        "kind"    -> Json.Str("saved"),
        "harness" -> Json.Str(ref.harness.value),
        "version" -> Json.Num(ref.version),
        "payload" -> Json.Str(ref.payload),
      )

  private def field(obj: Json.Obj, name: String): Option[Json] =
    obj.fields.collectFirst { case (key, value) if key == name => value }

  private def withClosure(obj: Json.Obj, closure: SessionClosure): Json.Obj =
    Json.Obj(obj.fields.filterNot(_._1 == "closure") :+ ("closure" -> Json.Str(closure.productPrefix)))

  private def withContinuation(obj: Json.Obj, continuation: SavedContinuation): Json.Obj =
    Json.Obj(
      obj.fields.filterNot { (name, _) => name == "continuation" || name == "grokHistory" } :+
        ("continuation" -> storedContinuation(continuation))
    )

  private def indexed(entry: Json): Either[RowFault, (SessionId, Indexed)] = entry match
    case obj: Json.Obj =>
      val workspace = field(obj, "workspace") match
        case Some(Json.Str(raw)) => Workspace.from(raw).left.map(_ => RowFault.Workspace)
        case _                   => Left(RowFault.Workspace)
      for
        identity <- obj.as[Identity].left.map(_ => RowFault.Row)
        session  <- SessionId.from(identity.session).left.map(_ => RowFault.Session)
        row      <- field(obj, "continuation") match
          case Some(wire) =>
            val known = workspace.flatMap(root => decoded(obj, session, root, continuationOf(wire)))
            Right(Indexed(workspace.toOption, known.toOption, obj))
          case None =>
            workspace.flatMap { root =>
              legacyOf(obj, session) match
                case Right(continuation) =>
                  decoded(obj, session, root, Right(continuation)).map { legacy =>
                    Indexed(Some(root), Some(legacy), withContinuation(obj, continuation))
                  }
                case Left(_) => Right(Indexed(Some(root), None, obj))
            }
      yield session -> row
    case _ => Left(RowFault.Row)

  private def decoded(
      obj: Json.Obj,
      session: SessionId,
      workspace: Workspace,
      continuation: Either[RowFault, SavedContinuation],
  ): Either[RowFault, SessionRow] =
    for
      found <- obj.as[Stored].left.map(_ => RowFault.Row)
      allow <- named(found.allow)
      model <- found.model match
        case None        => Right(None)
        case Some(value) => ModelKey.from(value).left.map(_ => RowFault.Model).map(Some(_))
      tools   <- toolsOf(found.tools)
      saved   <- continuation
      closure <- field(obj, "closure") match
        case None | Some(Json.Null) => Right(None)
        case Some(Json.Str(name))   => closureOf(name).map(Some(_))
        case Some(_)                => Left(RowFault.Closure)
    yield SessionRow(session, workspace, Ceiling(allow), model, tools, saved, closure)

  private def legacyOf(obj: Json.Obj, session: SessionId): Either[RowFault, SavedContinuation] =
    val history = field(obj, "grokHistory") match
      case None | Some(Json.Null) => Right(None)
      case Some(json)             => json.as[UUID].left.map(_ => RowFault.Continuation).map(Some(_))
    history.flatMap { value =>
      ContinuationRef
        .from(HarnessKey("grok"), 0, LegacyPayload(session.value, value).toJson)
        .left
        .map(_ => RowFault.Continuation)
        .map(SavedContinuation.Saved(_))
    }

  private def closureOf(name: String): Either[RowFault, SessionClosure] =
    SessionClosure.values.find(_.productPrefix == name).toRight(RowFault.Closure)

  private def continuationOf(wire: Json): Either[RowFault, SavedContinuation] = wire match
    case obj: Json.Obj =>
      field(obj, "kind") match
        case Some(Json.Str("process-local")) => Right(SavedContinuation.ProcessLocal)
        case Some(Json.Str("pending"))       => Right(SavedContinuation.Pending)
        case Some(Json.Str("saved"))         =>
          for
            raw     <- obj.as[StoredRef].left.map(_ => RowFault.Continuation)
            harness <- HarnessKey.from(raw.harness).left.map(_ => RowFault.Continuation)
            ref     <- ContinuationRef.from(harness, raw.version, raw.payload).left.map(_ => RowFault.Continuation)
          yield SavedContinuation.Saved(ref)
        case _ => Left(RowFault.Continuation)
    case _ => Left(RowFault.Continuation)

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
