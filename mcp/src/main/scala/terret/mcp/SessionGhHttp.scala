package terret.mcp

import heddle.http.{Method, Request, Response, Status}
import heddle.http.header.HeaderName
import heddle.mcp.protocol.{Message, Methods, ProtocolVersion, RpcError}
import heddle.mcp.transport.Http
import heddle.route.{Handler, PathDsl, Routes}
import terret.session.{SessionGhAdmission, SessionGhConnection, SessionGhCredential, SessionGhId, SessionGhOutcome}
import zio.json.*
import zio.json.ast.Json
import zio.{UIO, ZIO}

/** Pre-shared-token streamable HTTP for one session's GitHub server.
  *
  * This is not an OAuth resource server. A body that is not a JSON-RPC request is answered before the bearer is read,
  * so an anonymous probe never sees 401 or 403 and never sees `WWW-Authenticate`. A real request with a missing,
  * unknown, or revoked bearer is 403 with an empty body.
  *
  * The body is read with `Body.utf8`. A socket POST arrives as a stream, and `Body.text` does not see those bytes. A
  * failed read is the same 400 as a body that is not JSON-RPC.
  *
  * `initialize` echoes `2025-06-18` or `2025-11-25`. Any other method this server implements must then send
  * `MCP-Protocol-Version` equal to that revision, or the response is 400. `server/discover` is a JSON-RPC method error
  * on 200, including when the header names `2026-07-28`, so the client falls back to `initialize`. GET and DELETE are
  * not served.
  *
  * Hedle's streamable HTTP transport speaks `2026-07-28` and implements `server/discover`, so this endpoint does not
  * use it. The header name, the version type, and the JSON-RPC errors come from heddle.
  */
object SessionGhHttp:
  val Authorization: String  = "Authorization"
  val ProtocolHeader: String = Http.ProtocolHeader
  val Origin: String         = "Origin"

  private val headerGated: Set[String] = Set(Methods.Ping, Methods.ListTools, Methods.CallTool)

  def routes(listen: SessionGhListen, github: SessionGh): Routes[Any, Nothing] =
    import PathDsl.*
    val post   = Handler.fromFunctionZIO(request => answer(listen, github, request))
    val absent = Handler.fromFunctionZIO((_: Request) => ZIO.succeed(methodNotAllowed))
    Routes(
      (Method.POST / "mcp")   -> post,
      (Method.GET / "mcp")    -> absent,
      (Method.DELETE / "mcp") -> absent,
    )

  def answer(listen: SessionGhListen, github: SessionGh, request: Request): UIO[Response] =
    request.body.utf8.foldZIO(
      _ => ZIO.succeed(badRequest),
      body =>
        answer(
          github,
          listen.port,
          request.method,
          request.header(Origin),
          request.header(ProtocolHeader),
          request.header(Authorization),
          body,
        ),
    )

  def answer(
      github: SessionGh,
      listenPort: Int,
      method: Method,
      origin: Option[String],
      protocol: Option[String],
      authorization: Option[String],
      body: String,
  ): UIO[Response] =
    if method != Method.POST then ZIO.succeed(methodNotAllowed)
    else
      classify(body) match
        case MessageKind.Invalid | MessageKind.Empty => ZIO.succeed(badRequest)
        case MessageKind.Notification                => ZIO.succeed(accepted)
        case MessageKind.Request(name)               =>
          if !originAllowed(origin, listenPort) then ZIO.succeed(forbidden)
          else
            SessionGhBearer.parse(authorization) match
              case None             => ZIO.succeed(forbidden)
              case Some(credential) => admitted(github, credential, name, protocol, body)

  private def admitted(
      github: SessionGh,
      credential: SessionGhCredential,
      name: String,
      protocol: Option[String],
      body: String,
  ): UIO[Response] =
    github.admit(credential).flatMap {
      case SessionGhAdmission.Foreign | SessionGhAdmission.Revoked | SessionGhAdmission.Closed(_) |
          SessionGhAdmission.Unknown =>
        ZIO.succeed(forbidden)
      case SessionGhAdmission.Unavailable             => ZIO.succeed(unavailable)
      case SessionGhAdmission.Live(id, connection, _) =>
        if headerGated(name) then
          github.agreed(id).flatMap { agreed =>
            if SessionGhProtocol.allows(protocol, agreed) then reply(github, id, connection, body)
            else ZIO.succeed(unsupported(protocol, agreed))
          }
        else reply(github, id, connection, body)
    }

  private def reply(github: SessionGh, id: SessionGhId, connection: SessionGhConnection, body: String): UIO[Response] =
    body.fromJson[Json] match
      case Left(_)        => ZIO.succeed(badRequest)
      case Right(message) =>
        github.handle(id, connection, message).map {
          case SessionGhOutcome.Reply(json)     => Response.json(json.toJson)
          case SessionGhOutcome.Noted           => accepted
          case SessionGhOutcome.Refused(detail) => Response.text(detail, Status.Forbidden)
        }

  private def unsupported(header: Option[String], agreed: Option[ProtocolVersion]): Response =
    val error = RpcError.UnsupportedVersion(header.getOrElse(""), SessionGhProtocol.offered(agreed))
    Response.json(Message.Error(None, error).json.toJson, Status.BadRequest)

  private def originAllowed(origin: Option[String], port: Int): Boolean =
    origin.forall(_ == s"http://127.0.0.1:$port")

  private val badRequest: Response =
    Response.text("GitHub request is not a JSON-RPC request", Status.BadRequest)

  private val accepted: Response = Response.empty(Status.Accepted)

  private val forbidden: Response = Response.empty(Status.Forbidden)

  private val methodNotAllowed: Response =
    Response.empty(Status.MethodNotAllowed).withHeader(HeaderName.Allow, Method.POST.render)

  private val unavailable: Response =
    Response.text("GitHub tools are not available on this process", Status.ServiceUnavailable)

  private enum MessageKind:
    case Invalid
    case Empty
    case Notification
    case Request(method: String)

  private def classify(body: String): MessageKind =
    body.fromJson[Json] match
      case Left(_)              => MessageKind.Invalid
      case Right(obj: Json.Obj) =>
        val method = text(obj, "method")
        val id     = field(obj, "id").filter(_ != Json.Null)
        method match
          case Some(name) if name.startsWith("notifications/") || id.isEmpty => MessageKind.Notification
          case Some(name)                                                    => MessageKind.Request(name)
          case None if id.isEmpty                                            => MessageKind.Empty
          case None                                                          => MessageKind.Invalid
      case Right(_) => MessageKind.Invalid

  private def text(obj: Json.Obj, name: String): Option[String] =
    field(obj, name).collect { case Json.Str(value) if value.nonEmpty => value }

  private def field(obj: Json.Obj, name: String): Option[Json] =
    obj.fields.collectFirst { case (key, value) if key == name => value }
end SessionGhHttp

/** `Authorization: Bearer <32 hex>`. Any other shape is not a credential. */
private[mcp] object SessionGhBearer:
  private val Scheme = "bearer "

  def parse(header: Option[String]): Option[SessionGhCredential] =
    header.map(_.trim).filter(_.nonEmpty).flatMap { value =>
      if value.length > Scheme.length && value.take(Scheme.length).toLowerCase == Scheme then
        SessionGhCredential.from(value.drop(Scheme.length).trim)
      else None
    }
end SessionGhBearer
