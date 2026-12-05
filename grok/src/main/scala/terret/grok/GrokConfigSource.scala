package terret.grok

import terret.model.CatalogDiagnostic
import zio.config.toml.TomlConfigProvider
import zio.{Chunk, Config, ConfigProvider, IO, ZIO}

import java.nio.file.{Files, Path}
import scala.annotation.tailrec

private[grok] final class GrokConfigSource private (provider: IO[GrokConfigSource.Error, ConfigProvider]):
  def load: IO[GrokConfigSource.Error, GrokSettings] =
    provider.flatMap(GrokConfigSource.decode)

private[grok] object GrokConfigSource:
  enum Error:
    case Unreadable
    case Malformed(diagnostic: GrokConfigDiagnostic)

  def decode(provider: ConfigProvider): IO[Error, GrokSettings] =
    provider.load(GrokSettings.config).mapError(error => Error.Malformed(GrokConfigDiagnostic.from(error)))

  private val escapedPathDelimiter = """\\(?:u[fF][eE][fF][fF]|U0000[fF][eE][fF][fF])""".r

  def toml(file: Path): GrokConfigSource =
    val provider = for
      text <- ZIO
        .attemptBlocking(Option.when(Files.isRegularFile(file))(Files.readString(file)))
        .mapError(_ => Error.Unreadable)
        .someOrFail(Error.Unreadable)
      // The pinned provider does not escape its path delimiter. Reject either spelling anywhere in the source.
      _ <- ZIO
        .fail(Error.Malformed(GrokConfigDiagnostic.ReservedDelimiter))
        .when(text.contains('\uFEFF') || escapedPathDelimiter.findFirstIn(text).nonEmpty)
      source <- TomlConfigProvider
        .fromTomlStringZIO(text)
        .mapError(_ => Error.Malformed(GrokConfigDiagnostic.TomlSyntax))
    yield source
    GrokConfigSource(provider)
end GrokConfigSource

/** A diagnostic safe to log or send over MCP. Source values and dynamic keys are omitted. */
enum GrokConfigDiagnostic:
  case TomlSyntax, ReservedDelimiter
  case InvalidSettings(paths: Chunk[String])

  private[grok] def catalog: CatalogDiagnostic = this match
    case TomlSyntax | ReservedDelimiter => CatalogDiagnostic.InvalidSyntax
    case InvalidSettings(_)             => CatalogDiagnostic.InvalidSettings

  def message: String = this match
    case InvalidSettings(paths) if paths.nonEmpty => s"${catalog.message} at ${paths.mkString(", ")}"
    case ReservedDelimiter                        => "reserved delimiter in Grok settings"
    case TomlSyntax | InvalidSettings(_)          => catalog.message
end GrokConfigDiagnostic

object GrokConfigDiagnostic:
  private val namedSections = Set("model", "model_providers", "auth_provider")
  private val fields        = Set(
    "default",
    "default_reasoning_effort",
    "allowed_models",
    "disabled_models",
    "hidden_models",
    "extra_headers",
    "temperature",
    "top_p",
    "max_completion_tokens",
    "max_retries",
    "inference_idle_timeout_secs",
    "rate_limit_retry_threshold",
    "subagent_rate_limit_max_attempts",
    "stream_tool_calls",
    "api_backend",
    "base_url",
    "api_key",
    "env_key",
    "auth_provider",
    "max_request_bytes",
    "env_http_headers",
    "query_params",
    "model",
    "name",
    "description",
    "api_base_url",
    "model_provider",
    "context_window",
    "context_windows",
    "reasoning_efforts",
    "reasoning_summary",
    "vision",
    "hidden",
    "command",
    "args",
    "token_ttl_secs",
    "timeout_secs",
  )

  private[grok] def from(error: Config.Error): GrokConfigDiagnostic =
    // Even a provider's error path can contain user input. Only render known schema positions.
    def safePath(path: Chunk[String]): Option[String] = path.take(3).toList match
      case "models" :: rest => Some(("models" :: rest.take(1).filter(fields.contains)).mkString("."))
      case section :: rest if namedSections.contains(section) =>
        val suffix = rest match
          case Nil         => Nil
          case _ :: nested => "<name>" :: nested.filter(fields.contains)
        Some((section :: suffix).mkString("."))
      case _ => None

    @tailrec
    def paths(pending: List[Config.Error], found: Set[String]): Set[String] = pending match
      case Nil                                                => found
      case Config.Error.And(left, right) :: rest              => paths(left :: right :: rest, found)
      case Config.Error.Or(left, right) :: rest               => paths(left :: right :: rest, found)
      case Config.Error.InvalidData(path, _) :: rest          => paths(rest, found ++ safePath(path))
      case Config.Error.MissingData(path, _) :: rest          => paths(rest, found ++ safePath(path))
      case Config.Error.SourceUnavailable(path, _, _) :: rest => paths(rest, found ++ safePath(path))
      case Config.Error.Unsupported(path, _) :: rest          => paths(rest, found ++ safePath(path))

    InvalidSettings(Chunk.fromIterable(paths(List(error), Set.empty).toVector.sorted))
  end from
end GrokConfigDiagnostic
