package terret.grok

import terret.proc.PrivateDir
import zio.{IO, Random, Ref, Scope, UIO, ZIO, ZLayer}

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, LinkOption, Path, StandardOpenOption}
import java.util.UUID

trait GrokHome:
  def reserve: ZIO[Scope, GrokHomeError, GrokHome.Reservation]
  def open(history: UUID): ZIO[Scope, GrokHomeError, GrokHome.Prepared]
  def backing(history: UUID): IO[GrokHomeError, GrokHome.Backing]

object GrokHome:
  final case class Prepared(path: Path, history: UUID)

  /** A fresh backing tree belongs to admission until its reference is persisted. */
  final case class Reservation(history: UUID, retain: UIO[Unit])

  enum Backing:
    case Empty, Occupied

  private val directoryMode = PosixFilePermissions.fromString("rwx------")
  private val configMode    = PosixFilePermissions.fromString("rw-------")
  private val directoryAttr = PosixFilePermissions.asFileAttribute(directoryMode)
  private val configAttr    = PosixFilePermissions.asFileAttribute(configMode)
  private val historyDir    = "grok-history"

  def layer(source: Path, state: Path): ZLayer[Any, Nothing, GrokHome] =
    ZLayer.succeed(live(source, state))

  def live(source: Path, state: Path): GrokHome =
    fromSource(GrokConfigSource.toml(source), state)

  private def fromSource(source: GrokConfigSource, state: Path): GrokHome = new:
    private def settings = source.load.mapError {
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
        )(path => PrivateDir.remove(path).unlessZIO(retained.get).unit)
      yield Reservation(id, retained.set(true))

    def open(history: UUID): ZIO[Scope, GrokHomeError, Prepared] =
      for
        found <- restored(history)
        (root, store) = found
        safe <- settings.map(GrokToml.encode)
        dir  <- ZIO.acquireRelease(PrivateDir.open(root).mapError(_ => GrokHomeError.HomeUnavailable))(
          PrivateDir.remove
        )
        _ <- write(dir.resolve("config.toml"), safe)
        _ <- ZIO
          .attemptBlocking(Files.createSymbolicLink(dir.resolve("sessions"), store))
          .mapError(_ => GrokHomeError.HomeUnavailable)
      yield Prepared(dir, history)

    def backing(history: UUID): IO[GrokHomeError, Backing] =
      restored(history).flatMap { (_, store) =>
        ZIO
          .attemptBlocking {
            val children = Files.newDirectoryStream(store)
            try if children.iterator().hasNext then Backing.Occupied else Backing.Empty
            finally children.close()
          }
          .mapError(_ => GrokHomeError.HistoryUnavailable)
      }

    private def restored(history: UUID): IO[GrokHomeError, (Path, Path)] =
      val missing = GrokHomeError.HistoryUnavailable
      for
        root <- ZIO.attemptBlocking(state.toRealPath()).mapError(_ => missing)
        base  = root.resolve(historyDir)
        store = base.resolve(history.toString)
        _ <- privateDirectory(base, missing)
        _ <- privateDirectory(store, missing)
      yield (root, store)

  private def privateDirectory(dir: Path, error: GrokHomeError): IO[GrokHomeError, Unit] =
    val noLinks = LinkOption.NOFOLLOW_LINKS
    ZIO
      .attemptBlocking {
        Files.isDirectory(dir, noLinks) && Files.getPosixFilePermissions(dir, noLinks) == directoryMode
      }
      .mapError(_ => error)
      .filterOrFail(identity)(error)
      .unit

  private def write(path: Path, safe: String): IO[GrokHomeError, Unit] =
    ZIO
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
