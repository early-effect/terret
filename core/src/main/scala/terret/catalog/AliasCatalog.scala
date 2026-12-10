package terret.catalog

import zio.json.*
import zio.{Chunk, IO, Ref, Semaphore, UIO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, NoSuchFileException, Path, StandardCopyOption, StandardOpenOption}
import scala.collection.immutable.VectorMap

/** One alias. Authentication names a secret, an environment variable, or a token command. It does not hold a secret. */
final case class AliasRow(
    alias: Alias,
    provider: Provider,
    upstream: UpstreamModel,
    auth: ThinkerAuth,
    worker: Worker,
    strategy: StrategyName,
)

/** What an editor may show. A saved key exists only on a secret. */
final case class RedactedAlias(
    alias: Alias,
    provider: Provider,
    upstream: UpstreamModel,
    auth: ShownAuth,
    worker: Worker,
    strategy: StrategyName,
)

enum Resolution:
  case Found(route: Route, row: AliasRow)
  case Unknown
  case IllFormed

enum CatalogFault:
  case Unreadable, Unwritable, Malformed, Rejected

/** Alias rows, the token commands they share, and the secrets those rows name.
  *
  * `list` is safe to render. `readCredential` is the only method that returns a secret.
  *
  * {{{
  * catalog.resolve("drive/sol")
  * }}}
  */
trait AliasCatalog:
  def list: IO[CatalogFault, Chunk[RedactedAlias]]
  def providers: IO[CatalogFault, Chunk[AuthProvider]]
  def resolve(picker: String): IO[CatalogFault, Resolution]
  def upsert(row: AliasRow): IO[CatalogFault, Unit]
  def delete(alias: Alias): IO[CatalogFault, Unit]
  def readProvider(name: AuthProviderName): IO[CatalogFault, Option[AuthProvider]]
  def upsertProvider(provider: AuthProvider): IO[CatalogFault, Unit]
  def deleteProvider(name: AuthProviderName): IO[CatalogFault, Unit]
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
        models  <- Ref.make[Option[Document]](None)
        secrets <- Ref.make[Option[Secrets]](None)
      yield FileCatalog(directory.normalize, lock, models, secrets)
    else ZIO.fail(CatalogFault.Unwritable)

  /** No state directory. Every name is unknown and every write is refused. */
  def empty: AliasCatalog = EmptyCatalog

  private final case class Document(
      providers: VectorMap[AuthProviderName, AuthProvider],
      rows: VectorMap[Alias, AliasRow],
  )

  private type Secrets = VectorMap[CredentialName, Secret]

  private val dirMode  = PosixFilePermissions.fromString("rwx------")
  private val fileMode = PosixFilePermissions.fromString("rw-------")

  private final case class WireAuth(kind: String, name: Option[String]) derives JsonCodec

  private final case class WireProvider(
      name: String,
      command: String,
      args: Chunk[String],
      tokenTtlSecs: Option[Long],
      timeoutSecs: Option[Long],
  ) derives JsonCodec

  private final case class WireAlias(
      alias: String,
      provider: String,
      baseUrl: String,
      upstream: String,
      auth: WireAuth,
      worker: Option[String],
      strategy: String,
  ) derives JsonCodec

  private final case class WireModels(authProviders: Chunk[WireProvider], aliases: Chunk[WireAlias]) derives JsonCodec

  private final case class WireCredential(name: String, secret: String) derives JsonCodec

  private final case class WireCredentials(credentials: Chunk[WireCredential]) derives JsonCodec

  private final class FileCatalog(
      directory: Path,
      lock: Semaphore,
      models: Ref[Option[Document]],
      secrets: Ref[Option[Secrets]],
  ) extends AliasCatalog:
    def list: IO[CatalogFault, Chunk[RedactedAlias]] =
      lock.withPermit {
        for
          doc   <- loadModels
          named <- loadSecrets
        yield Chunk.fromIterable(doc.rows.values).map(row => redact(row, named))
      }

    def providers: IO[CatalogFault, Chunk[AuthProvider]] =
      lock.withPermit(loadModels.map(doc => Chunk.fromIterable(doc.providers.values)))

    def resolve(picker: String): IO[CatalogFault, Resolution] =
      Route.parse(picker) match
        case Left(_)               => ZIO.succeed(Resolution.IllFormed)
        case Right((route, alias)) =>
          lock.withPermit {
            loadModels.map { doc =>
              doc.rows.get(alias) match
                case Some(row) => Resolution.Found(route, row)
                case None      => Resolution.Unknown
            }
          }

    def upsert(row: AliasRow): IO[CatalogFault, Unit] =
      if !Worker.accept(row.worker) then ZIO.fail(CatalogFault.Rejected)
      else
        lock.withPermit {
          for
            current <- loadModels
            _       <-
              if missingProvider(current, row.auth) then ZIO.fail(CatalogFault.Rejected)
              else commitModels(current.copy(rows = current.rows.updated(row.alias, row)))
          yield ()
        }

    def delete(alias: Alias): IO[CatalogFault, Unit] =
      lock.withPermit {
        loadModels.flatMap { current =>
          if current.rows.contains(alias) then commitModels(current.copy(rows = current.rows.removed(alias)))
          else ZIO.unit
        }
      }

    def readProvider(name: AuthProviderName): IO[CatalogFault, Option[AuthProvider]] =
      lock.withPermit(loadModels.map(_.providers.get(name)))

    def upsertProvider(provider: AuthProvider): IO[CatalogFault, Unit] =
      lock.withPermit {
        loadModels.flatMap { current =>
          commitModels(current.copy(providers = current.providers.updated(provider.name, provider)))
        }
      }

    def deleteProvider(name: AuthProviderName): IO[CatalogFault, Unit] =
      lock.withPermit {
        loadModels.flatMap { current =>
          if current.rows.values.exists(usesProvider(name)) then ZIO.fail(CatalogFault.Rejected)
          else if current.providers.contains(name) then
            commitModels(current.copy(providers = current.providers.removed(name)))
          else ZIO.unit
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

    private def redact(row: AliasRow, named: Secrets): RedactedAlias =
      val saved = row.auth match
        case ThinkerAuth.Secret(name) => named.contains(name)
        case _                        => false
      RedactedAlias(
        row.alias,
        row.provider,
        row.upstream,
        ShownAuth.from(row.auth, saved),
        row.worker,
        row.strategy,
      )

    private def loadModels: IO[CatalogFault, Document] =
      models.get.flatMap {
        case Some(doc) => ZIO.succeed(doc)
        case None      => readModels.tap(doc => models.set(Some(doc)))
      }

    private def loadSecrets: IO[CatalogFault, Secrets] =
      secrets.get.flatMap {
        case Some(named) => ZIO.succeed(named)
        case None        => readSecrets.tap(named => secrets.set(Some(named)))
      }

    private def readModels: IO[CatalogFault, Document] =
      readText(modelsPath).flatMap {
        case None       => ZIO.succeed(Document(VectorMap.empty, VectorMap.empty))
        case Some(text) => ZIO.fromEither(decodeModels(text))
      }

    private def readSecrets: IO[CatalogFault, Secrets] =
      readText(credentialsPath).flatMap {
        case None       => ZIO.succeed(VectorMap.empty)
        case Some(text) => ZIO.fromEither(decodeSecrets(text))
      }

    private def commitModels(doc: Document): IO[CatalogFault, Unit] =
      commit(modelsPath, encodeModels(doc))(models.set(Some(doc)))

    private def commitSecrets(named: Secrets): IO[CatalogFault, Unit] =
      commit(credentialsPath, encodeSecrets(named))(secrets.set(Some(named)))

    private def modelsPath: Path      = directory.resolve(ModelsFile)
    private def credentialsPath: Path = directory.resolve(CredentialsFile)
  end FileCatalog

  private object EmptyCatalog extends AliasCatalog:
    def list: IO[CatalogFault, Chunk[RedactedAlias]]          = ZIO.succeed(Chunk.empty)
    def providers: IO[CatalogFault, Chunk[AuthProvider]]      = ZIO.succeed(Chunk.empty)
    def resolve(picker: String): IO[CatalogFault, Resolution] =
      ZIO.succeed(Route.parse(picker).fold(_ => Resolution.IllFormed, _ => Resolution.Unknown))
    def upsert(row: AliasRow): IO[CatalogFault, Unit] =
      if Worker.accept(row.worker) then ZIO.fail(CatalogFault.Unwritable) else ZIO.fail(CatalogFault.Rejected)
    def delete(alias: Alias): IO[CatalogFault, Unit]                                 = ZIO.unit
    def readProvider(name: AuthProviderName): IO[CatalogFault, Option[AuthProvider]] = ZIO.succeed(None)
    def upsertProvider(provider: AuthProvider): IO[CatalogFault, Unit]               =
      ZIO.fail(CatalogFault.Unwritable)
    def deleteProvider(name: AuthProviderName): IO[CatalogFault, Unit]                = ZIO.unit
    def readCredential(name: CredentialName): IO[CatalogFault, Option[Secret]]        = ZIO.succeed(None)
    def writeCredential(name: CredentialName, secret: Secret): IO[CatalogFault, Unit] =
      ZIO.fail(CatalogFault.Unwritable)
    def deleteCredential(name: CredentialName): IO[CatalogFault, Unit] = ZIO.unit

  private def missingProvider(doc: Document, auth: ThinkerAuth): Boolean = auth match
    case ThinkerAuth.Provider(name) => !doc.providers.contains(name)
    case _                          => false

  private def usesProvider(name: AuthProviderName)(row: AliasRow): Boolean = row.auth match
    case ThinkerAuth.Provider(named) => named == name
    case _                           => false

  private def decodeModels(text: String): Either[CatalogFault, Document] =
    text.fromJson[WireModels].left.map(_ => CatalogFault.Malformed).flatMap { doc =>
      val providers = doc.authProviders.foldLeft[Either[CatalogFault, VectorMap[AuthProviderName, AuthProvider]]](
        Right(VectorMap.empty)
      ) { (acc, wire) =>
        acc.flatMap { named =>
          providerFrom(wire) match
            case None                                            => Left(CatalogFault.Malformed)
            case Some(provider) if named.contains(provider.name) => Left(CatalogFault.Malformed)
            case Some(provider)                                  => Right(named.updated(provider.name, provider))
        }
      }
      providers.flatMap { named =>
        doc.aliases.foldLeft[Either[CatalogFault, Document]](Right(Document(named, VectorMap.empty))) { (acc, wire) =>
          acc.flatMap { current =>
            rowFrom(wire) match
              case None                                            => Left(CatalogFault.Malformed)
              case Some(row) if current.rows.contains(row.alias)   => Left(CatalogFault.Malformed)
              case Some(row) if missingProvider(current, row.auth) => Left(CatalogFault.Malformed)
              case Some(row) => Right(current.copy(rows = current.rows.updated(row.alias, row)))
          }
        }
      }
    }

  private def providerFrom(wire: WireProvider): Option[AuthProvider] =
    for
      name    <- AuthProviderName.from(wire.name).toOption
      command <- HelperCommand.from(wire.command).toOption
      timeout = wire.timeoutSecs.getOrElse(AuthProvider.DefaultTimeoutSecs.value)
      provider <- AuthProvider.from(name, command, wire.args, wire.tokenTtlSecs, timeout).toOption
    yield provider

  private def rowFrom(wire: WireAlias): Option[AliasRow] =
    for
      alias    <- Alias.from(wire.alias).toOption
      provider <- providerKind(wire.provider, wire.baseUrl)
      upstream <- UpstreamModel.from(wire.upstream).toOption
      auth     <- authFrom(wire.auth)
      worker   <- workerFrom(wire.worker)
      strategy <- strategyFrom(wire.strategy)
    yield AliasRow(alias, provider, upstream, auth, worker, strategy)

  private def providerKind(kind: String, base: String): Option[Provider] =
    kind match
      case "openai" => BaseUrl.from(base).toOption.map(Provider.OpenAi(_))
      case _        => None

  private def authFrom(wire: WireAuth): Option[ThinkerAuth] =
    wire.kind match
      case "none"     => if wire.name.isEmpty then Some(ThinkerAuth.None) else None
      case "secret"   => wire.name.flatMap(CredentialName.from(_).toOption).map(ThinkerAuth.Secret(_))
      case "env"      => wire.name.flatMap(EnvName.from(_).toOption).map(ThinkerAuth.Env(_))
      case "provider" => wire.name.flatMap(AuthProviderName.from(_).toOption).map(ThinkerAuth.Provider(_))
      case _          => None

  private def workerFrom(raw: Option[String]): Option[Worker] =
    raw match
      case None        => Some(Worker.Unset)
      case Some(value) => Worker.select(value).toOption

  private def strategyFrom(raw: String): Option[StrategyName] =
    raw match
      case "fail-closed" => Some(StrategyName.FailClosed)
      case _             => None

  private def encodeModels(doc: Document): String =
    WireModels(
      Chunk.fromIterable(doc.providers.values).map(wireProvider),
      Chunk.fromIterable(doc.rows.values).map(wireOf),
    ).toJson + "\n"

  private def wireProvider(provider: AuthProvider): WireProvider =
    WireProvider(
      provider.name.value,
      provider.command.value,
      provider.args.map(_.value),
      provider.tokenTtlSecs.map(_.value),
      Some(provider.timeoutSecs.value),
    )

  private def wireOf(row: AliasRow): WireAlias =
    val (kind, base) = row.provider match
      case Provider.OpenAi(url) => ("openai", url.value)
    val worker = row.worker match
      case Worker.Unset         => None
      case Worker.Selected(key) => Some(key.value)
    val strategy = row.strategy match
      case StrategyName.FailClosed => "fail-closed"
    WireAlias(row.alias.value, kind, base, row.upstream.value, authWire(row.auth), worker, strategy)

  private def authWire(auth: ThinkerAuth): WireAuth = auth match
    case ThinkerAuth.None           => WireAuth("none", None)
    case ThinkerAuth.Secret(name)   => WireAuth("secret", Some(name.value))
    case ThinkerAuth.Env(name)      => WireAuth("env", Some(name.value))
    case ThinkerAuth.Provider(name) => WireAuth("provider", Some(name.value))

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
