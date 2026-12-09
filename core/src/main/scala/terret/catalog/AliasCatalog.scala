package terret.catalog

import zio.json.*
import zio.{Chunk, IO, Ref, Semaphore, UIO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, NoSuchFileException, Path, StandardCopyOption, StandardOpenOption}
import scala.collection.immutable.VectorMap

/** One alias. The secret is not a field. `credential` is the name of a secret in the other file. */
final case class AliasRow(
    alias: Alias,
    provider: Provider,
    upstream: UpstreamModel,
    credential: CredentialName,
    worker: Worker,
    strategy: StrategyName,
)

/** What an editor may show. `keySaved` says the named secret exists. The secret does not. */
final case class RedactedAlias(
    alias: Alias,
    provider: Provider,
    upstream: UpstreamModel,
    credential: CredentialName,
    keySaved: Boolean,
    worker: Worker,
    strategy: StrategyName,
    names: Chunk[String],
)

enum Resolution:
  case Found(route: Route, row: AliasRow)
  case Unknown
  case IllFormed

enum CatalogFault:
  case Unreadable, Unwritable, Malformed, Rejected

/** Alias rows and the credentials they name.
  *
  * `list` is safe to render. `readCredential` is the only method that returns a secret.
  *
  * {{{
  * catalog.resolve("drive/sol")
  * }}}
  */
trait AliasCatalog:
  def list: IO[CatalogFault, Chunk[RedactedAlias]]
  def resolve(picker: String): IO[CatalogFault, Resolution]
  def upsert(row: AliasRow): IO[CatalogFault, Unit]
  def delete(alias: Alias): IO[CatalogFault, Unit]
  def readCredential(name: CredentialName): IO[CatalogFault, Option[Secret]]
  def writeCredential(name: CredentialName, secret: Secret): IO[CatalogFault, Unit]
  def deleteCredential(name: CredentialName): IO[CatalogFault, Unit]

object AliasCatalog:
  val ModelsFile      = "models.json"
  val CredentialsFile = "credentials.json"

  /** `directory` is the absolute state directory that also holds `sessions.json`. A relative path is refused. */
  def files(directory: Path): IO[CatalogFault, AliasCatalog] =
    if directory.isAbsolute then
      for
        lock    <- Semaphore.make(1)
        models  <- Ref.make[Option[Rows]](None)
        secrets <- Ref.make[Option[Secrets]](None)
      yield FileCatalog(directory.normalize, lock, models, secrets)
    else ZIO.fail(CatalogFault.Unwritable)

  private type Rows    = VectorMap[Alias, AliasRow]
  private type Secrets = VectorMap[CredentialName, Secret]

  private val dirMode  = PosixFilePermissions.fromString("rwx------")
  private val fileMode = PosixFilePermissions.fromString("rw-------")

  private final case class WireAlias(
      alias: String,
      provider: String,
      baseUrl: String,
      upstream: String,
      credential: String,
      worker: Option[String],
      strategy: String,
  ) derives JsonCodec

  private final case class WireModels(aliases: Chunk[WireAlias]) derives JsonCodec

  private final case class WireCredential(name: String, secret: String) derives JsonCodec

  private final case class WireCredentials(credentials: Chunk[WireCredential]) derives JsonCodec

  private final class FileCatalog(
      directory: Path,
      lock: Semaphore,
      models: Ref[Option[Rows]],
      secrets: Ref[Option[Secrets]],
  ) extends AliasCatalog:
    def list: IO[CatalogFault, Chunk[RedactedAlias]] =
      lock.withPermit {
        for
          rows  <- loadModels
          named <- loadSecrets
        yield Chunk.fromIterable(rows.values).map(row => redact(row, named.contains(row.credential)))
      }

    def resolve(picker: String): IO[CatalogFault, Resolution] =
      Route.parse(picker) match
        case Left(_)               => ZIO.succeed(Resolution.IllFormed)
        case Right((route, alias)) =>
          lock.withPermit {
            loadModels.map { rows =>
              rows.get(alias) match
                case Some(row) => Resolution.Found(route, row)
                case None      => Resolution.Unknown
            }
          }

    def upsert(row: AliasRow): IO[CatalogFault, Unit] =
      if Worker.accept(row.worker) then
        lock.withPermit {
          for
            current <- loadModels
            _       <- commitModels(current.updated(row.alias, row))
          yield ()
        }
      else ZIO.fail(CatalogFault.Rejected)

    def delete(alias: Alias): IO[CatalogFault, Unit] =
      lock.withPermit {
        loadModels.flatMap { current =>
          if current.contains(alias) then commitModels(current.removed(alias)) else ZIO.unit
        }
      }

    def readCredential(name: CredentialName): IO[CatalogFault, Option[Secret]] =
      lock.withPermit(loadSecrets.map(_.get(name)))

    def writeCredential(name: CredentialName, secret: Secret): IO[CatalogFault, Unit] =
      lock.withPermit {
        loadSecrets.flatMap(current => commitSecrets(current.updated(name, secret)))
      }

    def deleteCredential(name: CredentialName): IO[CatalogFault, Unit] =
      lock.withPermit {
        loadSecrets.flatMap { current =>
          if current.contains(name) then commitSecrets(current.removed(name)) else ZIO.unit
        }
      }

    private def redact(row: AliasRow, saved: Boolean): RedactedAlias =
      RedactedAlias(
        row.alias,
        row.provider,
        row.upstream,
        row.credential,
        saved,
        row.worker,
        row.strategy,
        Route.names(row.alias),
      )

    private def loadModels: IO[CatalogFault, Rows] =
      models.get.flatMap {
        case Some(rows) => ZIO.succeed(rows)
        case None       => readModels.tap(rows => models.set(Some(rows)))
      }

    private def loadSecrets: IO[CatalogFault, Secrets] =
      secrets.get.flatMap {
        case Some(named) => ZIO.succeed(named)
        case None        => readSecrets.tap(named => secrets.set(Some(named)))
      }

    private def readModels: IO[CatalogFault, Rows] =
      readText(modelsPath).flatMap {
        case None       => ZIO.succeed(VectorMap.empty)
        case Some(text) => ZIO.fromEither(decodeModels(text))
      }

    private def readSecrets: IO[CatalogFault, Secrets] =
      readText(credentialsPath).flatMap {
        case None       => ZIO.succeed(VectorMap.empty)
        case Some(text) => ZIO.fromEither(decodeSecrets(text))
      }

    private def commitModels(rows: Rows): IO[CatalogFault, Unit] =
      commit(modelsPath, encodeModels(rows))(models.set(Some(rows)))

    private def commitSecrets(named: Secrets): IO[CatalogFault, Unit] =
      commit(credentialsPath, encodeSecrets(named))(secrets.set(Some(named)))

    private def modelsPath: Path      = directory.resolve(ModelsFile)
    private def credentialsPath: Path = directory.resolve(CredentialsFile)
  end FileCatalog

  private def decodeModels(text: String): Either[CatalogFault, Rows] =
    text.fromJson[WireModels].left.map(_ => CatalogFault.Malformed).flatMap { doc =>
      doc.aliases.foldLeft[Either[CatalogFault, Rows]](Right(VectorMap.empty)) { (acc, wire) =>
        acc.flatMap { rows =>
          rowFrom(wire) match
            case None                                  => Left(CatalogFault.Malformed)
            case Some(row) if rows.contains(row.alias) => Left(CatalogFault.Malformed)
            case Some(row)                             => Right(rows.updated(row.alias, row))
        }
      }
    }

  private def rowFrom(wire: WireAlias): Option[AliasRow] =
    for
      alias      <- Alias.from(wire.alias).toOption
      provider   <- providerFrom(wire.provider, wire.baseUrl)
      upstream   <- UpstreamModel.from(wire.upstream).toOption
      credential <- CredentialName.from(wire.credential).toOption
      worker     <- workerFrom(wire.worker)
      strategy   <- strategyFrom(wire.strategy)
    yield AliasRow(alias, provider, upstream, credential, worker, strategy)

  private def providerFrom(kind: String, base: String): Option[Provider] =
    kind match
      case "openai" => BaseUrl.from(base).toOption.map(Provider.OpenAi(_))
      case _        => None

  private def workerFrom(raw: Option[String]): Option[Worker] =
    raw match
      case None        => Some(Worker.Unset)
      case Some(value) => Worker.select(value).toOption

  private def strategyFrom(raw: String): Option[StrategyName] =
    raw match
      case "fail-closed" => Some(StrategyName.FailClosed)
      case _             => None

  private def encodeModels(rows: Rows): String =
    WireModels(Chunk.fromIterable(rows.values).map(wireOf)).toJson + "\n"

  private def wireOf(row: AliasRow): WireAlias =
    val (kind, base) = row.provider match
      case Provider.OpenAi(url) => ("openai", url.value)
    val worker = row.worker match
      case Worker.Unset         => None
      case Worker.Selected(key) => Some(key.value)
    val strategy = row.strategy match
      case StrategyName.FailClosed => "fail-closed"
    WireAlias(row.alias.value, kind, base, row.upstream.value, row.credential.value, worker, strategy)

  private def decodeSecrets(text: String): Either[CatalogFault, Secrets] =
    text.fromJson[WireCredentials].left.map(_ => CatalogFault.Malformed).flatMap { doc =>
      doc.credentials.foldLeft[Either[CatalogFault, Secrets]](Right(VectorMap.empty)) { (acc, wire) =>
        acc.flatMap { named =>
          secretFrom(wire) match
            case None                                    => Left(CatalogFault.Malformed)
            case Some(name -> _) if named.contains(name) => Left(CatalogFault.Malformed)
            case Some((name, secret))                    => Right(named.updated(name, secret))
        }
      }
    }

  private def secretFrom(wire: WireCredential): Option[(CredentialName, Secret)] =
    for
      name   <- CredentialName.from(wire.name).toOption
      secret <- Secret.from(wire.secret).toOption
    yield (name, secret)

  private def encodeSecrets(named: Secrets): String =
    val wires = Chunk.fromIterable(named).map { (name, secret) => WireCredential(name.value, secret.wire) }
    WireCredentials(wires).toJson + "\n"

  private def readText(path: Path): IO[CatalogFault, Option[String]] =
    ZIO
      .attemptBlocking {
        try Some(Files.readString(path, UTF_8))
        catch case _: NoSuchFileException => None
      }
      .refineOrDie(unreadable)

  private def commit(path: Path, text: String)(published: UIO[Unit]): IO[CatalogFault, Unit] =
    Option(path.getParent) match
      case None         => ZIO.fail(CatalogFault.Unwritable)
      case Some(parent) =>
        ZIO.scoped {
          for
            _   <- prepare(parent)
            tmp <- ZIO.acquireRelease(
              ZIO
                .attemptBlocking(
                  Files.createTempFile(parent, ".catalog-", ".tmp", PosixFilePermissions.asFileAttribute(fileMode))
                )
                .refineOrDie(unwritable)
            )(discard)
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
            _ <- (move *> published).uninterruptible
          yield ()
        }

  private def prepare(parent: Path): IO[CatalogFault, Unit] =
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
        ZIO.logWarning("could not discard catalog temp file").as(false)
      }
      .unit

  private val unwritable: PartialFunction[Throwable, CatalogFault] =
    case _: IOException | _: SecurityException | _: UnsupportedOperationException => CatalogFault.Unwritable

  private val unreadable: PartialFunction[Throwable, CatalogFault] =
    case _: IOException | _: SecurityException => CatalogFault.Unreadable
end AliasCatalog
