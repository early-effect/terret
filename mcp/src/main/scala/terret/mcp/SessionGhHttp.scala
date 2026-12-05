package terret.mcp

import heddle.http.{Method, Request, Response, Status}
import heddle.route.{Handler, PathDsl, Routes}
import terret.session.{SessionGhAdmission, SessionGhCredential, SessionGhOutcome, SessionGhPort}
import zio.json.*
import zio.json.ast.Json
import zio.{UIO, ZIO}

/** Streamable HTTP for the session GitHub server. One loopback route. The bearer selects the session.
  *
  * Legacy SSE is not served here.
  */
object SessionGhHttp:
  val Authorization: String = "Authorization"

  def routes(port: SessionGhPort): Routes[Any, Nothing] =
    import PathDsl.*
    Routes((Method.POST / "mcp") -> Handler.fromFunctionZIO(request => answer(port, request)))

  def answer(port: SessionGhPort, request: Request): UIO[Response] =
    answer(port, request.header(Authorization), request.body.text.getOrElse(""))

  def answer(port: SessionGhPort, authorization: Option[String], body: String): UIO[Response] =
    SessionGhBearer.parse(authorization) match
      case None             => ZIO.succeed(foreign)
      case Some(credential) =>
        port.admit(credential).flatMap {
          case SessionGhAdmission.Foreign                 => ZIO.succeed(foreign)
          case SessionGhAdmission.Revoked                 => ZIO.succeed(revoked)
          case SessionGhAdmission.Unavailable             => ZIO.succeed(unavailable)
          case SessionGhAdmission.Ended(session)          => ZIO.succeed(ended(session.value))
          case SessionGhAdmission.Live(id, connection, _) =>
            body.fromJson[Json] match
              case Left(_)        => ZIO.succeed(Response.text("GitHub request is not JSON", Status.BadRequest))
              case Right(message) =>
                port.handle(id, connection, message).map {
                  case SessionGhOutcome.Reply(json)     => Response.json(json.toJson)
                  case SessionGhOutcome.Noted           => Response.empty(Status.Accepted)
                  case SessionGhOutcome.Refused(detail) => Response.text(detail, Status.Forbidden)
                }
        }

  private val foreign: Response =
    Response.text("foreign GitHub credential", Status.Unauthorized)

  private val revoked: Response =
    Response.text("revoked GitHub credential", Status.Unauthorized)

  private val unavailable: Response =
    Response.text("GitHub tools are not available on this process", Status.ServiceUnavailable)

  private def ended(session: String): Response =
    Response.text(s"session $session has ended", Status.Conflict)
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
