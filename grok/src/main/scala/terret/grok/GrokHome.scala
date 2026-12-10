package terret.grok

import terret.proc.DirTree
import zio.{Chunk, IO, Random, Ref, Scope, UIO, ZIO, ZLayer}

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, LinkOption, Path, StandardOpenOption}
import java.util.UUID
import scala.jdk.CollectionConverters.*

trait GrokHome:
  def reserve: ZIO[Scope, GrokHomeError, GrokHome.Reservation]
  def open(history: UUID): ZIO[Scope, GrokHomeError, GrokHome.Prepared]
  def resumable(history: UUID, session: GrokSessionId): IO[GrokHomeError, GrokHome.Resume]
  def remove(history: UUID): UIO[GrokHome.Removal]

object GrokHome:
  final case class Prepared(path: Path, history: UUID)

  /** A fresh backing tree belongs to admission until its reference is persisted. */
  final case class Reservation(history: UUID, retain: UIO[Unit])

  enum Removal:
    case Removed, Absent, Kept

  enum Resume:
    case Ready, Missing, SummaryLink, SessionLink

  private val directoryMode = PosixFilePermissions.fromString("rwx------")
  private val configMode    = PosixFilePermissions.fromString("rw-------")
  private val directoryAttr = PosixFilePermissions.asFileAttribute(directoryMode)
  private val configAttr    = PosixFilePermissions.asFileAttribute(configMode)
  private val historyDir    = "grok-history"
  private val sessionsName  = "sessions"
  private val summaryName   = "summary.json"
  private val configName    = "config.toml"
  private val authName      = "auth.json"
  private val noFollow      = LinkOption.NOFOLLOW_LINKS

  def layer(source: Path, state: Path): ZLayer[Any, Nothing, GrokHome] =
    ZLayer.succeed(live(source, state))

  def live(source: Path, state: Path): GrokHome =
    fromSource(source, GrokConfigSource.toml(source), state)

  private def fromSource(source: Path, config: GrokConfigSource, state: Path): GrokHome = new:
    private def settings = config.load.mapError {
      case GrokConfigSource.Error.Unreadable            => GrokHomeError.SourceUnreadable
      case GrokConfigSource.Error.Malformed(diagnostic) => GrokHomeError.SourceMalformed(diagnostic)
    }

    def reserve: ZIO[Scope, GrokHomeError, Reservation] =
      val unavailable = GrokHomeError.HomeUnavailable
      for
        _    <- settings
        root <- ZIO
          .attemptBlocking(Files.createDirectories(state, directoryAttr).toRealPath())
          .mapError(_ => unavailable)
        base = root.resolve(historyDir)
        _        <- ZIO.attemptBlocking(Files.createDirectories(base, directoryAttr)).mapError(_ => unavailable)
        _        <- privateDirectory(base, unavailable)
        id       <- Random.nextUUID
        retained <- Ref.make(false)
        store = base.resolve(id.toString)
        _ <- ZIO.acquireRelease(
          ZIO.attemptBlocking(Files.createDirectory(store, directoryAttr)).mapError(_ => unavailable)
        )(path => dropUncommitted(id, path).unlessZIO(retained.get).unit)
      yield Reservation(id, retained.set(true))

    def open(history: UUID): ZIO[Scope, GrokHomeError, Prepared] =
      for
        store <- restored(history)
        _     <- migrate(store)
        safe  <- settings.map(GrokToml.encode)
        _     <- replaceFile(store.resolve(configName), safe)
        _     <- linkAuth(store, source)
      yield Prepared(store, history)

    def resumable(history: UUID, session: GrokSessionId): IO[GrokHomeError, Resume] =
      restored(history).flatMap { store =>
        migrate(store) *> ZIO.attemptBlocking(classifySummary(store, session.value)).mapError(_ =>
          GrokHomeError.HistoryUnavailable
        )
      }

    def remove(history: UUID): UIO[Removal] =
      ZIO
        .attemptBlocking(classify(history))
        .flatMap {
          case Removal.Removed =>
            ZIO
              .attemptBlocking(DirTree.remove(home(history)))
              .foldZIO(
                _ => ZIO.logWarning(s"Grok home $history was not removed").as(Removal.Kept),
                _ => ZIO.succeed(Removal.Removed),
              )
          case other => ZIO.succeed(other)
        }
        .catchAll(_ => ZIO.logWarning(s"Grok home $history was not removed").as(Removal.Kept))

    private def restored(history: UUID): IO[GrokHomeError, Path] =
      val missing = GrokHomeError.HistoryUnavailable
      for
        root <- ZIO.attemptBlocking(state.toRealPath()).mapError(_ => missing)
        base  = root.resolve(historyDir)
        store = base.resolve(history.toString)
        _ <- privateDirectory(base, missing)
        _ <- privateDirectory(store, missing)
      yield store

    private def home(history: UUID): Path =
      state.toRealPath().resolve(historyDir).resolve(history.toString)

    private def classify(history: UUID): Removal =
      val root  = state.toRealPath()
      val base  = root.resolve(historyDir)
      val store = base.resolve(history.toString)
      if !Files.exists(store, noFollow) then Removal.Absent
      else if owned(base, store) && privateNow(store) then Removal.Removed
      else Removal.Kept

  private def dropUncommitted(id: UUID, path: Path): UIO[Unit] =
    ZIO
      .attemptBlocking(DirTree.remove(path))
      .foldZIO(
        _ => ZIO.logWarning(s"uncommitted Grok home $id was not removed"),
        _ => ZIO.logWarning(s"removed uncommitted Grok home $id"),
      )

  private def migrate(home: Path): IO[GrokHomeError, Unit] =
    ZIO
      .attemptBlocking(migration(home))
      .mapError(_ => GrokHomeError.HistoryUnavailable)
      .flatMap {
        case Migration.Ready              => ZIO.unit
        case Migration.Unsafe             =>
          ZIO.logWarning(s"Grok home ${home.getFileName} session layout was not moved") *>
            ZIO.fail(GrokHomeError.HistoryUnavailable)
        case Migration.Move(directories) =>
          ZIO
            .attemptBlocking {
              val sessions = home.resolve(sessionsName)
              Files.createDirectory(sessions, directoryAttr)
              directories.foreach { dir =>
                Files.move(dir, sessions.resolve(dir.getFileName))
              }
            }
            .tapError(_ => ZIO.logWarning(s"Grok home ${home.getFileName} session files were not moved"))
            .mapError(_ => GrokHomeError.HistoryUnavailable)
            .unit
      }

  private enum Migration:
    case Ready
    case Unsafe
    case Move(directories: Chunk[Path])

  private def migration(home: Path): Migration =
    val sessions = home.resolve(sessionsName)
    if Files.exists(sessions, noFollow) then
      if Files.isSymbolicLink(sessions) || !Files.isDirectory(sessions, noFollow) then Migration.Unsafe
      else Migration.Ready
    else
      val children = list(home)
      val dirs     = children.filter(path => Files.isDirectory(path, noFollow) || Files.isSymbolicLink(path))
      if dirs.exists(Files.isSymbolicLink) then Migration.Unsafe
      else if dirs.exists(nestedLink) then Migration.Unsafe
      else
        val sessions = dirs.filter(holdsSession)
        if sessions.isEmpty then Migration.Ready else Migration.Move(sessions)

  private def holdsSession(dir: Path): Boolean =
    list(dir).exists(path => Files.isDirectory(path, noFollow) && !Files.isSymbolicLink(path))

  private def nestedLink(dir: Path): Boolean =
    list(dir).exists(Files.isSymbolicLink)

  private def classifySummary(home: Path, session: String): Resume =
    val sessions = home.resolve(sessionsName)
    if !single(session) || Files.isSymbolicLink(sessions) || !Files.isDirectory(sessions, noFollow) then Resume.Missing
    else
      list(sessions).foldLeft(Resume.Missing: Resume) { (found, cwd) =>
        val sessionDir = cwd.resolve(session)
        val summary    = sessionDir.resolve(summaryName)
        val here       =
          if Files.isSymbolicLink(cwd) || !Files.isDirectory(cwd, noFollow) then Resume.Missing
          else if Files.isSymbolicLink(sessionDir) then Resume.SessionLink
          else if !Files.isDirectory(sessionDir, noFollow) then Resume.Missing
          else if Files.isSymbolicLink(summary) then Resume.SummaryLink
          else if Files.isRegularFile(summary, noFollow) then Resume.Ready
          else Resume.Missing
        prefer(found, here)
      }

  private def prefer(found: Resume, here: Resume): Resume =
    (found, here) match
      case (Resume.Ready, _) | (_, Resume.Ready) => Resume.Ready
      case (Resume.Missing, other)               => other
      case (kept, Resume.Missing)                => kept
      case (kept, _)                             => kept

  private def list(dir: Path): Chunk[Path] =
    val kids = Files.list(dir)
    try Chunk.from(kids.iterator.asScala)
    finally kids.close()

  private def single(name: String): Boolean =
    name.nonEmpty && name != "." && name != ".." && !name.contains("/") && !name.contains("\\")

  private def owned(base: Path, store: Path): Boolean =
    store.startsWith(base) && store.getNameCount == base.getNameCount + 1 && !Files.isSymbolicLink(store)

  private def privateNow(dir: Path): Boolean =
    Files.isDirectory(dir, noFollow) && Files.getPosixFilePermissions(dir, noFollow) == directoryMode

  private def privateDirectory(dir: Path, error: GrokHomeError): IO[GrokHomeError, Unit] =
    ZIO
      .attemptBlocking(privateNow(dir) && !Files.isSymbolicLink(dir))
      .mapError(_ => error)
      .filterOrFail(identity)(error)
      .unit

  private def linkAuth(home: Path, source: Path): IO[GrokHomeError, Unit] =
    val link = home.resolve(authName)
    credentialBeside(source).flatMap {
      case None         => deleteEntry(link)
      case Some(target) => deleteEntry(link) *> replaceLink(link, target)
    }

  private def credentialBeside(source: Path): IO[GrokHomeError, Option[Path]] =
    ZIO
      .attemptBlocking {
        // Stat the directory entry only. Never open, copy, or log the credential.
        Option(source.getParent).map(_.resolve(authName).toAbsolutePath).filter { target =>
          Files.exists(target, noFollow) &&
          (Files.isSymbolicLink(target) || Files.isRegularFile(target, noFollow))
        }
      }
      .mapError(_ => GrokHomeError.HomeUnavailable)

  private def replaceLink(link: Path, target: Path): IO[GrokHomeError, Unit] =
    ZIO
      .attemptBlocking(Files.createSymbolicLink(link, target))
      .mapError(_ => GrokHomeError.HomeUnavailable)
      .unit

  private def deleteEntry(path: Path): IO[GrokHomeError, Unit] =
    ZIO
      .attemptBlocking {
        if Files.exists(path, noFollow) || Files.isSymbolicLink(path) then Files.delete(path)
      }
      .mapError(_ => GrokHomeError.HomeUnavailable)
      .unit

  private def replaceFile(path: Path, safe: String): IO[GrokHomeError, Unit] =
    deleteEntry(path) *> ZIO
      .attemptBlocking {
        Files.createFile(path, configAttr)
        Files.writeString(path, safe, StandardOpenOption.WRITE)
      }
      .unit
      .mapError(_ => GrokHomeError.HomeUnavailable)
end GrokHome

enum GrokHomeError:
  case SourceUnreadable
  case SourceMalformed(diagnostic: GrokConfigDiagnostic)
  case HomeUnavailable, HistoryUnavailable
