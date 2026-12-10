package terret.app.watch

import terret.catalog.{Alias, BaseUrl, Provider}
import zio.json.*
import zio.json.ast.Json
import zio.Chunk

import java.net.URI

/** Pure shapes for a model list. Callers supply the JSON or the host. Nothing here opens a socket. */
object ModelLists:
  val XaiBase: String       = "https://api.x.ai/v1"
  val DefaultRegion: String = "us-east-1"

  def region(raw: String): Either[String, String] =
    val text = raw.trim
    if text.nonEmpty && text.length <= 32 && !text.startsWith("-") && text.forall(okRegion) then Right(text)
    else Left("region is not a single token")

  def awsArgv(raw: String): Either[String, List[String]] =
    region(raw).map { token =>
      List("aws", "bedrock", "list-inference-profiles", "--region", token, "--output", "json")
    }

  def mantle(raw: String): Either[String, String] =
    region(raw).flatMap { token =>
      BaseUrl.from(s"https://bedrock-mantle.$token.api.aws/openai/v1").left.map(_.message).map(_.value)
    }

  /** A host, with an optional port, becomes the OpenAI-compatible base. Loopback stays `http`. */
  def endpoint(raw: String): Either[String, String] =
    val text = raw.trim
    if text.isEmpty then Left("a host is required")
    else
      val withList =
        if text.startsWith("http://") || text.startsWith("https://") then ensureV1(text)
        else if loopback(hostOf(text)) then s"http://$text/v1"
        else s"https://$text/v1"
      BaseUrl.from(withList).left.map(_.message).map(_.value)

  def openai(raw: String): Either[String, Chunk[String]] =
    ids(raw, "data", "id")

  def bedrock(raw: String): Either[String, Chunk[String]] =
    ids(raw, "inferenceProfileSummaries", "inferenceProfileId")

  /** The alias is the model id when that id is one segment. Other characters become `-`. */
  def slug(model: String): String =
    Alias.from(model.trim) match
      case Right(alias) => alias.value
      case Left(_)      =>
        val mapped  = model.trim.map(ch => if legal(ch) then ch else '-')
        val trimmed = mapped.dropWhile(ch => !ch.isLetterOrDigit).take(128)
        Alias.from(trimmed).fold(_ => "", _.value)

  /** Hosts already saved on aliases that are neither xAI nor Bedrock mantle. */
  def remembered(bases: Chunk[String]): Chunk[String] =
    bases.flatMap(suggestion).distinct.sorted

  def suggestion(base: String): Option[String] =
    if base.contains("api.x.ai") || base.contains("bedrock-mantle") then None
    else
      scala.util.Try(new URI(base)).toOption.flatMap { uri =>
        Option(uri.getHost).filter(_.nonEmpty).map { host =>
          val port = uri.getPort
          if port > 0 then s"$host:$port" else host
        }
      }

  private def ids(raw: String, array: String, field: String): Either[String, Chunk[String]] =
    raw.fromJson[Json] match
      case Left(_)     => Left("model list was not json")
      case Right(json) =>
        obj(json).flatMap(child(_, array)) match
          case Some(Json.Arr(values)) =>
            Right(values.flatMap(item => obj(item).flatMap(text(_, field))).distinct)
          case _ => Left("model list was not json")

  private def ensureV1(raw: String): String =
    val trimmed = raw.stripSuffix("/")
    if trimmed.endsWith("/v1") then trimmed else s"$trimmed/v1"

  private def hostOf(raw: String): String =
    val text = raw.stripPrefix("[").takeWhile(ch => ch != ']' && ch != ':')
    if raw.startsWith("[") then text else raw.takeWhile(_ != ':')

  private def loopback(host: String): Boolean =
    val name = host.toLowerCase
    name == "localhost" || name == "127.0.0.1" || name == "::1"

  private def okRegion(ch: Char): Boolean =
    ch.isLetterOrDigit || ch == '-'

  private def legal(ch: Char): Boolean =
    ch.isLetterOrDigit || ch == '-' || ch == '_' || ch == '.'

  private def obj(json: Json): Option[Json.Obj] =
    json match
      case value: Json.Obj => Some(value)
      case _               => None

  private def child(obj: Json.Obj, name: String): Option[Json] =
    obj.fields.collectFirst { case (key, value) if key == name => value }

  private def text(obj: Json.Obj, name: String): Option[String] =
    child(obj, name).collect { case Json.Str(value) if value.nonEmpty => value }

  def xaiHost(provider: Provider): Boolean =
    provider match
      case Provider.OpenAi(base) => base.value.contains("api.x.ai")
end ModelLists
