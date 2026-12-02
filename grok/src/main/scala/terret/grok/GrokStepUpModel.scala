package terret.grok

import heddle.client.Client
import heddle.http.{Body, Method, Request, Scheme, Url}
import terret.grok.GrokSettings.{ApiBackend, Connection, EnvKey}
import terret.model.ModelKey
import zio.{Chunk, IO, ZIO}
import zio.json.*
import zio.json.ast.Json

import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path

/** One stateless inference through the configured Grok API, without tools or a harness session. */
object GrokStepUpModel:
  enum Error:
    case Unavailable, InvalidResponse

  private val defaultBase  = "https://api.x.ai/v1"
  private val defaultModel = "grok-4.7"
  private val maxReply     = 64 * 1024L

  def live(file: Path, model: Option[ModelKey], http: Client): (String, String) => IO[Error, String] =
    val source = GrokConfigSource.toml(file)
    (instructions, metadata) =>
      for
        settings <- source.load.mapError(_ => Error.Unavailable)
        endpoint <- ZIO.fromEither(resolve(settings, model))
        token    <- credential(endpoint)
        text     <- infer(http, endpoint, token, instructions, metadata)
      yield text

  private final case class Endpoint(
      base: Url,
      model: String,
      backend: ApiBackend,
      auth: Option[Connection],
  )

  private def resolve(settings: GrokSettings, requested: Option[ModelKey]): Either[Error, Endpoint] =
    val key      = requested.map(_.value).orElse(settings.defaults.default).getOrElse(defaultModel)
    val selected = settings.models.get(key)
    val direct   = selected.map(_.connection)
    val provider = selected.flatMap(_.modelProvider).flatMap(settings.modelProviders.get)
    val ownBase  = direct.flatMap(_.baseUrl).orElse(selected.flatMap(_.apiBaseUrl))
    val base     = ownBase.orElse(provider.flatMap(_.baseUrl)).getOrElse(defaultBase)
    val backend  = direct.flatMap(_.apiBackend).orElse(provider.flatMap(_.apiBackend)).getOrElse(ApiBackend.Responses)
    val model    = selected.flatMap(_.model).getOrElse(key)
    val auth     = direct.filter(hasAuth).orElse(provider.filter(hasAuth))
    val allowed  = !settings.defaults.disabledModels.exists(_.contains(key)) &&
      settings.defaults.allowedModels.forall(_.contains(key))
    // A per-model endpoint override cannot inherit a credential for a different provider endpoint.
    val safeAuth = direct.exists(hasAuth) || !provider.exists(hasAuth) ||
      ownBase.forall(_ == provider.flatMap(_.baseUrl).getOrElse(defaultBase))
    for
      _ <- Either.cond(
        requested.forall(_ => selected.nonEmpty) && allowed && model.trim.nonEmpty && safeAuth &&
          backend != ApiBackend.Messages && !base.contains('#'),
        (),
        Error.Unavailable,
      )
      url <- Url.decode(base).left.map(_ => Error.Unavailable)
      _   <- Either.cond(url.absolute && url.scheme.contains(Scheme.Https) && url.query.isEmpty, (), Error.Unavailable)
    yield Endpoint(url, model, backend, auth)

  private def hasAuth(connection: Connection): Boolean =
    connection.apiKey.nonEmpty || connection.envKey.nonEmpty || connection.authProvider.nonEmpty

  private def credential(endpoint: Endpoint): IO[Error, String] = endpoint.auth match
    case Some(auth) if auth.authProvider.nonEmpty => ZIO.fail(Error.Unavailable)
    case Some(auth)                               =>
      auth.apiKey match
        case Some(secret) => ZIO.fromOption(validToken(secret.value.mkString)).orElseFail(Error.Unavailable)
        case None         =>
          val names = auth.envKey match
            case Some(EnvKey.Single(name))    => Chunk(name)
            case Some(EnvKey.Multiple(names)) => names
            case None                         => Chunk.empty
          envCredential(names)
    case None if endpoint.base.host.exists(_.equalsIgnoreCase("api.x.ai")) && endpoint.base.port.isEmpty =>
      envCredential(Chunk("XAI_API_KEY"))
    case None => ZIO.fail(Error.Unavailable)

  private def validToken(token: String): Option[String] =
    Option.when(token.nonEmpty && token.forall(c => c >= '!' && c <= '~'))(token)

  private def envCredential(names: Chunk[String]): IO[Error, String] =
    names.headOption match
      case None       => ZIO.fail(Error.Unavailable)
      case Some(name) =>
        zio.System.env(name).mapError(_ => Error.Unavailable).flatMap {
          case Some(raw) if validToken(raw).nonEmpty => ZIO.succeed(raw)
          case _                                     => envCredential(names.drop(1))
        }

  private def infer(
      http: Client,
      endpoint: Endpoint,
      token: String,
      instructions: String,
      metadata: String,
  ): IO[Error, String] =
    val (url, payload) = request(endpoint, instructions, metadata)
    val req            = Request(Method.POST, url, body = Body.json(payload.toJson))
      .withHeader("Authorization", s"Bearer $token")
      .withHeader("Accept", "application/json")
    ZIO.scoped {
      for
        response <- http.streaming(req).mapError(_ => Error.Unavailable)
        _        <- ZIO.fail(Error.Unavailable).unless(response.status.code == 200)
        bytes    <- response.body.toStream.take(maxReply + 1).runCollect.mapError(_ => Error.Unavailable)
        _        <- ZIO.fail(Error.InvalidResponse).when(bytes.size > maxReply)
        body     <- ZIO
          .attempt(UTF_8.newDecoder().decode(ByteBuffer.wrap(bytes.toArray)).toString)
          .mapError(_ => Error.InvalidResponse)
        text <- ZIO.fromOption(completion(endpoint.backend, body)).orElseFail(Error.InvalidResponse)
      yield text
    }

  private def request(endpoint: Endpoint, instructions: String, metadata: String): (Url, Json.Obj) =
    val model = "model" -> Json.Str(endpoint.model)
    endpoint.backend match
      case ApiBackend.Responses =>
        (endpoint.base / "responses") -> Json.Obj(
          model,
          "instructions"      -> Json.Str(instructions),
          "input"             -> Json.Str(metadata),
          "max_output_tokens" -> Json.Num(24),
          "store"             -> Json.Bool(false),
        )
      case ApiBackend.ChatCompletions =>
        (endpoint.base / "chat" / "completions") -> Json.Obj(
          model,
          "messages" -> Json.Arr(
            Json.Obj("role" -> Json.Str("system"), "content" -> Json.Str(instructions)),
            Json.Obj("role" -> Json.Str("user"), "content"   -> Json.Str(metadata)),
          ),
          "max_completion_tokens" -> Json.Num(24),
        )
      case ApiBackend.Messages => throw new IllegalArgumentException("unsupported classifier backend")

  private final case class Part(@jsonField("type") kind: String, text: Option[String]) derives JsonDecoder
  private final case class Item(
      @jsonField("type") kind: String,
      role: Option[String],
      status: Option[String],
      content: Option[List[Part]],
  ) derives JsonDecoder
  private final case class Responses(status: String, output: List[Item]) derives JsonDecoder

  private final case class Message(role: String, content: String, refusal: Option[String], tool_calls: Option[Json])
      derives JsonDecoder
  private final case class Choice(index: Int, finish_reason: String, message: Message) derives JsonDecoder
  private final case class Chat(choices: List[Choice]) derives JsonDecoder

  private def completion(backend: ApiBackend, body: String): Option[String] = backend match
    case ApiBackend.Responses =>
      body.fromJson[Responses].toOption.flatMap {
        case Responses("completed", output) =>
          output.filterNot(_.kind == "reasoning") match
            case Item("message", Some("assistant"), Some("completed"), Some(Part("output_text", text) :: Nil)) :: Nil =>
              text
            case _ => None
        case _ => None
      }
    case ApiBackend.ChatCompletions =>
      body.fromJson[Chat].toOption.collect {
        case Chat(Choice(0, "stop", Message("assistant", content, None, None)) :: Nil) => content
      }
    case ApiBackend.Messages => None
end GrokStepUpModel
