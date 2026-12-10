package terret.app

import heddle.client.{Client, ClientError}
import heddle.http.{Body, Method, Request, Response, Status, Url}
import heddle.route.{Handler, PathDsl, Routes}
import terret.catalog.{
  AliasCatalog,
  AliasRow,
  BearerMint,
  CatalogFault,
  ContextStrategy,
  MintFault,
  Provider,
  Resolution,
  Route,
  Secret,
  ThinkerAuth,
}
import terret.mcp.EventsKey
import zio.json.*
import zio.json.ast.Json
import zio.{Chunk, Exit, Scope, ZIO}

import java.nio.charset.StandardCharsets.UTF_8

/** OpenAI-compatible `/v1` for one alias. A drive route sends the same model a different tool list. */
object ProxyRoutes:
  private val MaxBody = 8 * 1024 * 1024

  def routes(
      catalog: AliasCatalog,
      mint: BearerMint,
      http: Client,
      strategy: ContextStrategy,
      key: EventsKey,
  ): Routes[Any, Nothing] =
    import PathDsl.*
    Routes(
      Method.GET / "v1" / "models"                -> Handler.fromFunctionZIO(models(catalog, key, _)),
      Method.POST / "v1" / "chat" / "completions" -> Handler.fromFunctionZIO(
        complete(catalog, mint, http, strategy, key, _)
      ),
    )

  private def models(catalog: AliasCatalog, key: EventsKey, request: Request): ZIO[Any, Nothing, Response] =
    if !door(key, request) then ZIO.succeed(unauthorized)
    else
      catalog.list
        .map { rows =>
          val data = rows.flatMap(row => Route.names(row.alias)).map[Json] { name =>
            Json.Obj("id" -> Json.Str(name), "object" -> Json.Str("model"), "owned_by" -> Json.Str("terret"))
          }
          Response.json(Json.Obj("object" -> Json.Str("list"), "data" -> Json.Arr(data)).toJson)
        }
        .catchAll {
          case CatalogFault.Malformed | CatalogFault.Unreadable =>
            ZIO.succeed(unavailable("model catalog is unreadable"))
          case CatalogFault.Unwritable | CatalogFault.Rejected =>
            ZIO.succeed(unavailable("model catalog is unreadable"))
        }

  private def complete(
      catalog: AliasCatalog,
      mint: BearerMint,
      http: Client,
      strategy: ContextStrategy,
      key: EventsKey,
      request: Request,
  ): ZIO[Any, Nothing, Response] =
    if !door(key, request) then ZIO.succeed(unauthorized)
    else
      request.body.collect.foldZIO(
        _ => ZIO.succeed(invalid("request body is not readable")),
        bytes =>
          if bytes.length > MaxBody then ZIO.succeed(tooLarge)
          else chat(catalog, mint, http, strategy, new String(bytes.toArray, UTF_8)),
      )

  private def chat(
      catalog: AliasCatalog,
      mint: BearerMint,
      http: Client,
      strategy: ContextStrategy,
      text: String,
  ): ZIO[Any, Nothing, Response] =
    text.fromJson[Json] match
      case Left(_)                 => ZIO.succeed(invalid("request body is not a JSON object"))
      case Right(Json.Obj(fields)) =>
        field(fields, "model") match
          case Some(Json.Str(name)) =>
            catalog
              .resolve(name)
              .foldZIO(
                _ => ZIO.succeed(unavailable("model catalog is unreadable")),
                {
                  case Resolution.Found(route, row) =>
                    field(fields, "messages") match
                      case None       => ZIO.succeed(invalid("messages is required"))
                      case Some(sent) =>
                        strategy.forward(row.strategy, sent).flatMap { forwarded =>
                          DriveTools.attach(rewrite(fields, row.upstream.value, forwarded), route, row.worker) match
                            case Left(DriveTools.Reject.ToolsNotArray) =>
                              ZIO.succeed(invalid("tools must be an array"))
                            case Right(rewritten) =>
                              exchange(http, mint, row, Json.Obj(rewritten).toJson)
                        }
                  case Resolution.Unknown | Resolution.IllFormed => ZIO.succeed(unknown("model_not_found"))
                },
              )
          case _ => ZIO.succeed(invalid("model is required"))
      case Right(_) => ZIO.succeed(invalid("request body is not a JSON object"))

  private def exchange(http: Client, mint: BearerMint, row: AliasRow, payload: String): ZIO[Any, Nothing, Response] =
    val retry = row.auth match
      case ThinkerAuth.Provider(_) => true
      case _                       => false
    send(http, mint, row, payload, refresh = false).foldZIO(
      fault => ZIO.succeed(mintFailed(row.auth, fault)),
      (scope, response) =>
        if retry && response.status.code == 401 then
          discard(scope, response) *> send(http, mint, row, payload, refresh = true).foldZIO(
            fault => ZIO.succeed(mintFailed(row.auth, fault)),
            (again, retried) => ZIO.succeed(detach(again, retried)),
          )
        else ZIO.succeed(detach(scope, response)),
    )

  private def send(
      http: Client,
      mint: BearerMint,
      row: AliasRow,
      payload: String,
      refresh: Boolean,
  ): ZIO[Any, ProxyFault, (Scope.Closeable, Response)] =
    completions(row) match
      case None      => ZIO.fail(ProxyFault.Unreachable)
      case Some(url) =>
        mint.bearer(row.auth, refresh).mapError(ProxyFault.Mint(_)).flatMap { token =>
          pull(http, upstream(url, payload, token)).mapError(_ => ProxyFault.Unreachable)
        }

  private def pull(http: Client, request: Request): ZIO[Any, ClientError, (Scope.Closeable, Response)] =
    Scope.make.flatMap { scope =>
      scope
        .extend[Any](http.streaming(request))
        .map(response => (scope, response))
        .onError(_ => scope.close(Exit.unit))
    }

  private def discard(scope: Scope.Closeable, response: Response): ZIO[Any, Nothing, Unit] =
    response.body.toStream.runDrain.ignore *> scope.close(Exit.unit)

  private def detach(scope: Scope.Closeable, response: Response): Response =
    val stream = response.body.toStream.ensuring(scope.close(Exit.unit))
    Response(response.status).withBody(Body.stream(stream, response.body.mediaType))

  private def upstream(url: Url, payload: String, token: Option[Secret]): Request =
    val request = Request(Method.POST, url, body = Body.json(payload)).withHeader("Accept", "application/json")
    token.fold(request)(secret => request.withHeader("Authorization", s"Bearer ${secret.wire}"))

  private def completions(row: AliasRow): Option[Url] =
    val base = row.provider match
      case Provider.OpenAi(url) => url.value
    Url.decode(base).toOption.map(_ / "chat" / "completions")

  private def door(key: EventsKey, request: Request): Boolean =
    request.header("Authorization").flatMap(bearer).exists(key.accepts)

  private def bearer(header: String): Option[String] =
    val prefix = "Bearer "
    if header.startsWith(prefix) && header.length > prefix.length then Some(header.substring(prefix.length).trim)
    else None

  private def field(fields: Chunk[(String, Json)], name: String): Option[Json] =
    fields.collectFirst { case (`name`, value) => value }

  private def rewrite(fields: Chunk[(String, Json)], model: String, messages: Json): Chunk[(String, Json)] =
    fields.map {
      case ("model", _)    => "model"    -> Json.Str(model)
      case ("messages", _) => "messages" -> messages
      case kept            => kept
    }

  private def unauthorized: Response =
    jsonError(Status.Unauthorized, "unauthorized", "authentication_error", None)

  private def invalid(message: String): Response =
    jsonError(Status.BadRequest, message, "invalid_request_error", None)

  private def tooLarge: Response =
    jsonError(Status.ContentTooLarge, "request body is too large", "invalid_request_error", None)

  private def unknown(message: String): Response =
    jsonError(Status.NotFound, message, "invalid_request_error", Some("model_not_found"))

  private def unavailable(message: String): Response =
    jsonError(Status.ServiceUnavailable, message, "api_error", None)

  private def mintFailed(auth: ThinkerAuth, fault: ProxyFault): Response =
    fault match
      case ProxyFault.Unreachable =>
        jsonError(Status.BadGateway, "upstream is unreachable", "api_error", None)
      case ProxyFault.Mint(MintFault.TimedOut) =>
        jsonError(Status.GatewayTimeout, timeoutMessage(auth), "api_error", None)
      case ProxyFault.Mint(_) =>
        jsonError(Status.ServiceUnavailable, authMessage(auth), "api_error", None)

  private def timeoutMessage(auth: ThinkerAuth): String = auth match
    case ThinkerAuth.Provider(name) =>
      s"auth provider ${name.value} timed out while waiting for a browser login"
    case _ => "upstream auth timed out"

  private def authMessage(auth: ThinkerAuth): String = auth match
    case ThinkerAuth.None           => "upstream auth is unavailable"
    case ThinkerAuth.Secret(name)   => s"credential ${name.value} is unavailable"
    case ThinkerAuth.Env(name)      => s"environment ${name.value} is unavailable"
    case ThinkerAuth.Provider(name) => s"auth provider ${name.value} is unavailable"

  private def jsonError(status: Status, message: String, kind: String, code: Option[String]): Response =
    val fields = Chunk(
      "message" -> Json.Str(message),
      "type"    -> Json.Str(kind),
    ) ++ code.map(value => "code" -> Json.Str(value))
    Response.json(Json.Obj("error" -> Json.Obj(fields)).toJson, status)

  private enum ProxyFault:
    case Unreachable
    case Mint(fault: MintFault)
end ProxyRoutes
