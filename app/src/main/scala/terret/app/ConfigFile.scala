package terret.app

import com.typesafe.config.{ConfigException, ConfigFactory, ConfigList, ConfigObject, ConfigValue, ConfigValueType}
import terret.grok.GrokConfigOverrides
import zio.config.typesafe.TypesafeConfigProvider
import zio.{Chunk, Config, ConfigProvider, IO, ZIO}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/** Settings file. Read once at startup. There is no watcher.
  *
  * `--config`, then `TERRET_CONFIG`, then `home/.config/terret/terret.conf`. Environment variables override the file,
  * and the file overrides the defaults. A missing default file is empty. A missing explicit path is an error. A path is
  * absolute and normalized. A leading `~` is not expanded.
  */
object ConfigFile:
  val EnvName  = "TERRET_CONFIG"
  val FileName = "terret.conf"

  private val scalarSettings = List(
    "terret.sessions.retireAfter"                -> terret.session.RetireAfter.invalid,
    "terret.passkey.mcpStepUp.enabled"           -> "expected a boolean value",
    "terret.passkey.mcpStepUp.autoAllowReads"    -> "expected a boolean value",
    "terret.passkey.mcpStepUp.sessionGrantTtl"   -> "expected a duration value",
    "terret.passkey.mcpStepUp.classifier"        -> "expected disabled, rules, or grok",
    "terret.passkey.mcpStepUp.classifierModel"   -> "expected a Grok model key",
    "terret.passkey.mcpStepUp.classifierTimeout" -> "expected a duration value",
    "terret.passkey.rpId"                        -> PasskeySettings.IdentityError.RpId.detail,
    "terret.passkey.origins"                     -> PasskeySettings.IdentityError.Origin.detail,
  ) ++ List(
    "passkey.approvalTimeout",
    "command.timeout",
    "command.stall",
    "command.progress",
    "events.floor",
    "events.default",
    "events.cap",
  ).map(name => s"terret.$name" -> "expected a duration value")

  final case class Loaded(
      process: ProcessConfig,
      service: ServiceConfig,
      tunnel: Option[CloudflareRun] = None,
  )

  enum Source:
    case Default(location: Path)
    case Explicit(location: Path)

    def path: Path = this match
      case Default(location)  => location
      case Explicit(location) => location
  end Source

  def defaultPath(home: Path): Path =
    home.resolve(".config").resolve("terret").resolve(FileName).normalize

  def source(flag: Option[String], env: Option[String], home: Path): Either[ConfigFileError, Source] =
    flag.orElse(env) match
      case Some(raw) => absolute(raw).map(Source.Explicit(_))
      case None      =>
        val path = defaultPath(home)
        if path.isAbsolute then Right(Source.Default(path))
        else Left(ConfigFileError.NotAbsolute(path.toString))

  def load(flag: Option[String]): ZIO[Any, AppFailure, Loaded] =
    zio.System
      .env(EnvName)
      .mapError(_ => AppFailure.Process(ProcessError.File(ConfigFileError.Env)))
      .flatMap: named =>
        loadFrom(flag, named.map(_.trim).filter(_.nonEmpty), homeDirectory)

  def loadFrom(flag: Option[String], envPath: Option[String], home: Path): ZIO[Any, AppFailure, Loaded] =
    ZIO.fromEither(source(flag, envPath, home)).mapError(fail).flatMap { chosen =>
      open(chosen).mapError(fail).flatMap { file =>
        val provider = file.getOrElse(ConfigProvider.fromMap(Map.empty[String, String]))
        val env      = ConfigProvider.fromEnv().contramapPath {
          case "mcpStepUp"         => "MCP_STEP_UP"
          case "autoAllowReads"    => "AUTO_ALLOW_READS"
          case "approvedReadRoots" => "APPROVED_READ_ROOTS"
          case "alwaysRequire"     => "ALWAYS_REQUIRE"
          case "readOnlyCalls"     => "READ_ONLY_CALLS"
          case "sessionGrantTtl"   => "SESSION_GRANT_TTL"
          case "classifierModel"   => "CLASSIFIER_MODEL"
          case "classifierTimeout" => "CLASSIFIER_TIMEOUT"
          case "idleTimeout"       => "IDLE_TIMEOUT"
          case "approvalTimeout"   => "APPROVAL_TIMEOUT"
          case name                => name
        }
        val chained = env.orElse(provider)
        val checked = file.fold(ZIO.unit)(parsed => check(chosen.path, parsed))
        checked.mapError(fail) *>
          readProcess(chained, home).zip(readService(chained)).flatMap { (process, service) =>
            readTunnel(chained).map(tunnel => Loaded(process, service, tunnel))
          }
      }
    }

  private def fail(error: ConfigFileError): AppFailure =
    AppFailure.Process(ProcessError.File(error))

  private def open(source: Source): IO[ConfigFileError, Option[ConfigProvider]] =
    read(source.path).flatMap {
      case None =>
        source match
          case Source.Default(_)     => ZIO.succeed(None)
          case Source.Explicit(path) => ZIO.fail(ConfigFileError.Missing(path))
      case Some(text) => hocon(source.path, text).map(Some(_))
    }

  private def read(path: Path): IO[ConfigFileError, Option[String]] =
    ZIO.attemptBlocking(classify(path)).mapError(_ => ConfigFileError.Unreadable(path)).flatMap {
      case Read.Missing     => ZIO.succeed(None)
      case Read.Unusable    => ZIO.fail(ConfigFileError.Unreadable(path))
      case Read.Text(value) => ZIO.succeed(Some(value))
    }

  private def classify(path: Path): Read =
    if !Files.exists(path) then Read.Missing
    else if !Files.isRegularFile(path) then Read.Unusable
    else Read.Text(Files.readString(path))

  private def hocon(path: Path, text: String): IO[ConfigFileError, ConfigProvider] =
    ZIO
      .attempt {
        val document = ConfigFactory.parseString(text)
        document.withOnlyPath("terret").resolveWith(document)
      }
      .mapError(syntax(path, _))
      .flatMap { config =>
        // Flattening can erase or alias paths before a descriptor sees them.
        ZIO
          .fail(ConfigFileError.Malformed(path, "terret", "settings keys must not contain U+FEFF"))
          .when(usesReservedSeparator(config.root())) *> ZIO.foreachDiscard(
          List("terret", "terret.passkey", "terret.events", "terret.sessions")
        ) { key =>
          ZIO
            .fail(ConfigFileError.Malformed(path, key, "expected a settings object"))
            .unless(hasShapeOrAbsent(config, key)(_ == ConfigValueType.OBJECT))
        } *> ZIO
          .fail(ConfigFileError.Malformed(path, "terret.command", "expected an executable or a settings object"))
          .unless(
            hasShapeOrAbsent(config, "terret.command")(kind =>
              kind == ConfigValueType.STRING || kind == ConfigValueType.OBJECT
            )
          ) *> stepUpShape(config, path) *> ZIO.foreachDiscard(scalarSettings) { (key, detail) =>
          ZIO.fail(ConfigFileError.Malformed(path, key, detail)).unless(hasShapeOrAbsent(config, key)(isScalar))
        } *> ZIO.foreachDiscard(GrokConfigOverrides.fileFields) { field =>
          ZIO.fail(ConfigFileError.Malformed(path, field.path, field.detail)).unless {
            hasShapeOrAbsent(config, field.path) { kind =>
              field.shape match
                case GrokConfigOverrides.FileShape.Object => kind == ConfigValueType.OBJECT
                case GrokConfigOverrides.FileShape.Scalar => isScalar(kind)
                case GrokConfigOverrides.FileShape.Text   => kind == ConfigValueType.STRING
            }
          }
        } *> ZIO.attempt(TypesafeConfigProvider.fromTypesafeConfig(config)).mapError(syntax(path, _))
      }

  private def usesReservedSeparator(value: ConfigValue): Boolean = value match
    case obj: ConfigObject =>
      obj.asScala.exists((key, child) => key.contains('\uFEFF') || usesReservedSeparator(child))
    case list: ConfigList => list.asScala.exists(usesReservedSeparator)
    case _                => false

  private def isScalar(kind: ConfigValueType): Boolean = kind match
    case ConfigValueType.BOOLEAN | ConfigValueType.NUMBER | ConfigValueType.STRING => true
    case ConfigValueType.LIST | ConfigValueType.OBJECT | ConfigValueType.NULL      => false

  private def stepUpShape(config: com.typesafe.config.Config, path: Path): IO[ConfigFileError, Unit] =
    val root = "terret.passkey.mcpStepUp"
    ZIO
      .fail(ConfigFileError.Malformed(path, root, "expected a boolean or a settings object"))
      .unless(hasShapeOrAbsent(config, root) {
        case ConfigValueType.OBJECT | ConfigValueType.BOOLEAN | ConfigValueType.STRING => true
        case _                                                                         => false
      }) *> ZIO.foreachDiscard(List("approvedReadRoots", "readOnlyCalls", "alwaysRequire")) { name =>
      val key   = s"$root.$name"
      val valid = if !config.hasPath(key) then !config.hasPathOrNull(key)
      else
        config.getValue(key) match
          case list: ConfigList if name == "readOnlyCalls" =>
            list.asScala.forall {
              case row: ConfigObject =>
                row.keySet().asScala.toSet == Set("server", "tool") &&
                row.values().asScala.forall(_.valueType() == ConfigValueType.STRING)
              case _ => false
            }
          case list: ConfigList => list.asScala.forall(_.valueType() == ConfigValueType.STRING)
          case _                => false
      val detail =
        if name == "readOnlyCalls" then "expected a list of server/tool objects" else "expected a list of strings"
      ZIO.fail(ConfigFileError.Malformed(path, key, detail)).unless(valid)
    }

  private def hasShapeOrAbsent(config: com.typesafe.config.Config, key: String)(
      accepts: ConfigValueType => Boolean
  ): Boolean =
    if config.hasPath(key) then accepts(config.getValue(key).valueType())
    else !config.hasPathOrNull(key)

  private def syntax(path: Path, error: Throwable): ConfigFileError =
    error match
      case parsed: ConfigException => ConfigFileError.Syntax(path, message(parsed))
      case other                   =>
        Option(other.getCause) match
          case Some(parsed: ConfigException) => ConfigFileError.Syntax(path, message(parsed))
          case _                             => ConfigFileError.Unreadable(path)

  private def message(error: ConfigException): String =
    val detail = error match
      case _: ConfigException.UnresolvedSubstitution => "unresolved HOCON substitution"
      case _                                         => "invalid HOCON"
    Option(error.origin()).map(_.lineNumber()).filter(_ > 0).fold(detail)(line => s"line $line: $detail")

  private def check(path: Path, provider: ConfigProvider): IO[ConfigFileError, Unit] =
    accept(path, ProcessConfig.fileFields, provider) *> accept(path, ServiceConfig.raw, provider)

  private def accept[A](path: Path, config: Config[A], provider: ConfigProvider): IO[ConfigFileError, Unit] =
    ZIO.config(config).withConfigProvider(provider).mapError(error => malformed(path, error)).unit

  private def malformed(path: Path, error: Config.Error): ConfigFileError =
    ConfigFileError.Malformed(path, keyOf(error), detail(error))

  private def keyOf(error: Config.Error): String =
    paths(error).find(_.nonEmpty).map(_.mkString(".")).getOrElse("terret")

  private def detail(error: Config.Error): String =
    error match
      case Config.Error.InvalidData(_, message)          => message
      case Config.Error.MissingData(_, message)          => message
      case Config.Error.Unsupported(_, message)          => message
      case Config.Error.SourceUnavailable(_, message, _) => message
      case Config.Error.And(left, _)                     => detail(left)
      case Config.Error.Or(left, _)                      => detail(left)

  private def paths(error: Config.Error): Chunk[Chunk[String]] =
    error match
      case Config.Error.And(left, right)              => paths(left) ++ paths(right)
      case Config.Error.Or(left, right)               => paths(left) ++ paths(right)
      case Config.Error.InvalidData(path, _)          => Chunk(path)
      case Config.Error.MissingData(path, _)          => Chunk(path)
      case Config.Error.SourceUnavailable(path, _, _) => Chunk(path)
      case Config.Error.Unsupported(path, _)          => Chunk(path)

  private def readProcess(provider: ConfigProvider, home: Path): ZIO[Any, AppFailure, ProcessConfig] =
    ZIO
      .config(ProcessConfig.raw)
      .withConfigProvider(provider)
      .mapError(error => AppFailure.Process(ProcessError.Config(error)))
      .flatMap(raw => ProcessConfig.load(raw, home).mapError(AppFailure.Process(_)))

  private def readService(provider: ConfigProvider): ZIO[Any, AppFailure, ServiceConfig] =
    ZIO
      .config(ServiceConfig.raw)
      .withConfigProvider(provider)
      .mapError(error => AppFailure.Service(ServiceError.Config(error)))
      .flatMap(raw => ZIO.fromEither(ServiceConfig.load(raw)).mapError(AppFailure.Service(_)))

  private def readTunnel(provider: ConfigProvider): ZIO[Any, AppFailure, Option[CloudflareRun]] =
    ZIO
      .config(CloudflareRun.settings)
      .withConfigProvider(provider)
      .mapError(error => AppFailure.Process(ProcessError.Config(error)))
      .flatMap {
        case Left(message) => ZIO.fail(AppFailure.Process(ProcessError.Tunnel(message)))
        case Right(tunnel) => ZIO.succeed(tunnel)
      }

  private def homeDirectory: Path =
    val raw = java.lang.System.getProperty("user.home", "")
    if raw.isEmpty || raw.indexOf('\u0000') >= 0 || !raw.startsWith("/") then Path.of("")
    else Path.of(raw)

  private def absolute(raw: String): Either[ConfigFileError, Path] =
    if raw.isEmpty || raw.indexOf('\u0000') >= 0 || !raw.startsWith("/") then Left(ConfigFileError.NotAbsolute(raw))
    else Right(Path.of(raw).normalize)

  private enum Read:
    case Missing
    case Unusable
    case Text(value: String)
end ConfigFile

enum ConfigFileError:
  case Missing(path: Path)
  case NotAbsolute(raw: String)
  case Unreadable(path: Path)
  case Env
  case Malformed(path: Path, key: String, detail: String)
  case Syntax(path: Path, detail: String)

  def render: String = this match
    case Missing(path)                => s"config file $path does not exist"
    case NotAbsolute(raw)             => s"config path must be absolute and is not tilde-expanded, got $raw"
    case Unreadable(path)             => s"could not read config file $path"
    case Env                          => s"could not read ${ConfigFile.EnvName}"
    case Malformed(path, key, detail) => s"malformed config $path at $key: $detail"
    case Syntax(path, detail)         => s"malformed config $path: $detail"
end ConfigFileError
