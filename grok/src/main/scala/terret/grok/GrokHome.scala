package terret.grok

import terret.proc.PrivateDir
import zio.{IO, Random, Scope, ZIO, ZLayer}

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, LinkOption, Path, StandardOpenOption}
import java.util.UUID

/** A private launch home whose `sessions` tree outlives the scope. */
trait GrokHome:
  def open(history: GrokHome.History): ZIO[Scope, GrokHomeError, GrokHome.Prepared]

object GrokHome:
  enum History:
    case Fresh
    case Resume(id: UUID)

  final case class Prepared(path: Path, history: UUID)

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
    def open(history: History): ZIO[Scope, GrokHomeError, Prepared] =
      for
        settings <- source.load.mapError {
          case GrokConfigSource.Error.Unreadable            => GrokHomeError.SourceUnreadable
          case GrokConfigSource.Error.Malformed(diagnostic) => GrokHomeError.SourceMalformed(diagnostic)
        }
        safe = GrokToml.encode(settings)
        root <- directory(state, history)
        dir  <- ZIO.acquireRelease(PrivateDir.open(root).mapError(_ => GrokHomeError.HomeUnavailable))(
          PrivateDir.remove
        )
        _        <- write(dir.resolve("config.toml"), safe)
        prepared <- backing(root, history).flatMap { (id, store) =>
          writeLink(dir, store, history).as(Prepared(dir, id))
        }.uninterruptible
      yield prepared

  private def directory(state: Path, history: History): IO[GrokHomeError, Path] =
    ZIO
      .attemptBlocking {
        history match
          case History.Fresh     => Files.createDirectories(state, directoryAttr).toRealPath()
          case History.Resume(_) => state.toRealPath()
      }
      .mapError(_ => historyError(history))

  private def backing(root: Path, history: History): IO[GrokHomeError, (UUID, Path)] =
    val base = root.resolve(historyDir)
    history match
      case History.Fresh =>
        for
          _   <- ZIO.attemptBlocking(Files.createDirectories(base, directoryAttr)).mapError(_ => historyError(history))
          _   <- privateDirectory(base, history)
          id  <- Random.nextUUID
          dir <- ZIO
            .attemptBlocking(Files.createDirectory(base.resolve(id.toString), directoryAttr))
            .mapError(_ => historyError(history))
        yield (id, dir)
      case History.Resume(id) =>
        val dir = base.resolve(id.toString)
        (privateDirectory(base, history) *> privateDirectory(dir, history)).as((id, dir))

  private def privateDirectory(dir: Path, history: History): IO[GrokHomeError, Unit] =
    val noLinks = LinkOption.NOFOLLOW_LINKS
    ZIO
      .attemptBlocking {
        Files.isDirectory(dir, noLinks) && Files.getPosixFilePermissions(dir, noLinks) == directoryMode
      }
      .mapError(_ => historyError(history))
      .filterOrFail(identity)(historyError(history))
      .unit

  private def writeLink(dir: Path, store: Path, history: History): IO[GrokHomeError, Unit] =
    ZIO
      .attemptBlocking(Files.createSymbolicLink(dir.resolve("sessions"), store))
      .unit
      .catchAll { _ =>
        val discard = history match
          case History.Fresh     => PrivateDir.remove(store)
          case History.Resume(_) => ZIO.unit
        discard *> ZIO.fail(GrokHomeError.HomeUnavailable)
      }

  private def write(path: Path, safe: String): IO[GrokHomeError, Unit] =
    ZIO
      .attemptBlocking {
        Files.createFile(path, configAttr)
        Files.writeString(path, safe, StandardOpenOption.WRITE)
      }
      .unit
      .mapError(_ => GrokHomeError.HomeUnavailable)

  private def historyError(history: History): GrokHomeError = history match
    case History.Fresh     => GrokHomeError.HomeUnavailable
    case History.Resume(_) => GrokHomeError.HistoryUnavailable
end GrokHome

enum GrokHomeError:
  case SourceUnreadable
  case SourceMalformed(diagnostic: GrokConfigDiagnostic)
  case HomeUnavailable, HistoryUnavailable
