package terret.mcp

import heddle.endpoint.{Api, BoundOp, Hint, OpArgs}
import heddle.http.{Body, MediaType, Method, Request, Response, Status}
import heddle.http.header.Headers
import heddle.mcp.McpBuildError
import heddle.mcp.approval.StepUp
import heddle.mcp.protocol.{CallToolResult, CanonicalArgs, Tool, ToolName}
import heddle.mcp.server.ToolCall
import heddle.oauth.passkey.{PasskeyPolicy, UserVerification}
import heddle.route.{Route, Routes}
import zio.json.*
import zio.json.ast.Json
import zio.{Chunk, NonEmptyChunk, ZIO}

import java.nio.charset.StandardCharsets.UTF_8

/** HTTP assertions use `x-terret-step-up: {"challenge": "…", "assertion": {...}}`. Challenges share the MCP server,
  * tool, canonical arguments, verifier, and single-use store.
  */
object HttpStepUp:
  val Header = "x-terret-step-up"

  def routes[R](api: Api[R]): Either[NonEmptyChunk[McpBuildError], Routes[R & StepUp.Env, Response]] =
    val operations = api.ops.foldLeft[Either[NonEmptyChunk[McpBuildError], Routes[R & StepUp.Env, Response]]](
      Right(Routes.empty)
    ) { (acc, op) =>
      acc.flatMap { routes =>
        if op.endpoint.doc.hints.contains(Hint.ReadOnly) then Right(routes ++ op)
        else
          ToolName
            .from(op.endpoint.doc.toolName)
            .left
            .map(error => NonEmptyChunk(McpBuildError.InvalidToolName(op.endpoint.doc.toolName, error)))
            .map(name => routes ++ guarded(op, name))
      }
    }
    operations.map(routes => api.subscriptions.foldLeft(routes)(_ ++ _))

  /** Form actions bind the exact method, path, query, and body, including the CSRF token. Policy metadata only
    * describes the browser ceremony; the shared verifier still decides approval.
    */
  def watch[R](
      routes: Routes[R, Nothing],
      policy: PasskeyPolicy,
  ): Routes[R & StepUp.Env, Response] =
    Routes.fromChunk(routes.toChunk.map { route =>
      Route.from(
        route.method,
        route.path,
        (params, request) =>
          if route.method == Method.GET || route.method == Method.HEAD then route.run(params, request)
          else
            for
              prepared <- prepareWatchPost(request)
              _        <- prepared.approve(policy)
              result   <- route.run(params, prepared.request)
            yield watchResponse(request, result),
      )
    })

  def prepareWatchPost(request: Request): ZIO[Any, Response, WatchPost] =
    for
      _     <- ZIO.fail(Response.badRequest("invalid accept")).unless(validAccept(request.headers))
      bytes <- request.body.collect.mapError(_ => Response.badRequest("invalid body"))
      text = String(bytes.toArray, UTF_8)
      _ <- ZIO.fail(Response.badRequest("invalid body")).unless(bytes == Chunk.fromArray(text.getBytes(UTF_8)))
    yield new WatchPost(request.copy(body = Body.fromBytes(bytes, request.body.mediaType)), text)

  final class WatchPost private[HttpStepUp] (val request: Request, text: String):
    def approve(policy: PasskeyPolicy): ZIO[StepUp.Env, Response, Unit] =
      val args = Json.Obj(
        "method"     -> Json.Str(request.method.render),
        "path"       -> Json.Str(request.path.render),
        "query"      -> Json.Str(request.query.render),
        "body"       -> Json.Str(text),
        "csrfHeader" -> request.header("X-CSRF-Token").fold[Json](Json.Null)(Json.Str(_)),
      )
      authorize(ToolName("watch_mutation"), args, request.headers).mapError(watchChallenge(_, policy))

  def authorize(name: ToolName, args: Json.Obj, headers: Headers): ZIO[StepUp.Env, Response, Unit] =
    val inner = ToolCall(Tool(name, inputSchema = Json.Obj()))((_, _) => ZIO.succeed(CallToolResult(Chunk.empty)))
    val guard = StepUp.guard(TerretMcp.name, inner)
    for
      meta   <- ZIO.fromEither(metadata(headers))
      result <- guard.call(args, headers, meta)
      _      <- ZIO
        .fail(refused(result.structuredContent.getOrElse(Json.Obj("error" -> Json.Str(StepUp.Invalid)))))
        .when(result.isError.contains(true))
    yield ()

  private def guarded[R, In, Err, Out](op: BoundOp[R, In, Err, Out], name: ToolName): Routes[R & StepUp.Env, Response] =
    Routes(
      Route.from(
        op.endpoint.method,
        op.endpoint.path,
        (_, request) =>
          canonical(op, request).flatMap { (args, prepared) =>
            authorize(name, args, request.headers) *> op(prepared)
          },
      )
    )

  private def canonical[R, In, Err, Out](
      op: BoundOp[R, In, Err, Out],
      request: Request,
  ): ZIO[Any, Response, (Json.Obj, Request)] =
    for
      body <- request.body.utf8.mapError(_ => Response.badRequest("invalid body"))
      args <- ZIO
        .fromEither(OpArgs.arguments(op.endpoint.doc, request.copy(body = Body.json(body))))
        .mapError(error => Response.badRequest(error.message))
      canonical = CanonicalArgs.obj(args)
      prepared <- ZIO
        .fromEither(OpArgs.request(op.endpoint.doc, canonical, request.headers))
        .mapError(error => Response.badRequest(error.message))
    yield (canonical, prepared)

  private def metadata(headers: Headers): Either[Response, Json.Obj] =
    headers.getAll(Header).toList match
      case Nil        => Right(Json.Obj())
      case raw :: Nil =>
        raw.fromJson[Json] match
          case Right(value: Json.Obj) if value.fields.map(_._1).distinct.size == value.fields.size =>
            Right(Json.Obj(StepUp.MetaKey -> value))
          case _ => Left(refused(Json.Obj("error" -> Json.Str(StepUp.Malformed))))
      case _ => Left(refused(Json.Obj("error" -> Json.Str(StepUp.Malformed))))

  private def watchChallenge(response: Response, policy: PasskeyPolicy): Response =
    response.body.text.flatMap(_.fromJson[Json.Obj].toOption) match
      case Some(body) if body.get("error").contains(Json.Str(StepUp.ApprovalRequired)) =>
        val verification = policy.userVerification match
          case UserVerification.Required  => "required"
          case UserVerification.Preferred => "preferred"
        response.copy(body =
          Body.json(
            Json
              .Obj(
                body.fields ++ Chunk(
                  "rpId"             -> Json.Str(policy.rpId),
                  "userVerification" -> Json.Str(verification),
                )
              )
              .toJson
          )
        )
      case _ => response

  private val acceptToken = """[!#$%&'*+.^_`|~0-9A-Za-z-]+"""
  private val acceptValue = raw"""(?:$acceptToken|"(?:[^"\\\r\n]|\\.)*")"""
  private val acceptRange = raw"""$acceptToken/$acceptToken(?:[ \t]*;[ \t]*$acceptToken[ \t]*=[ \t]*$acceptValue)*""".r
  private val acceptList  = raw"""[ \t]*$acceptRange(?:[ \t]*,[ \t]*$acceptRange)*[ \t]*""".r
  private val acceptQuality = """(?:0(?:\.[0-9]{0,3})?|1(?:\.0{0,3})?)""".r

  private def validAccept(headers: Headers): Boolean =
    headers.getAll("Accept").toList match
      case Nil        => true
      case raw :: Nil =>
        acceptList.matches(raw) && acceptRange.findAllIn(raw).forall { range =>
          MediaType.parse(range).flatMap(quality).isDefined
        }
      case _ => false

  private def quality(media: MediaType): Option[Double] =
    media.params.collect { case ("q", value) => value } match
      case Nil                                          => Some(1.0)
      case value :: Nil if acceptQuality.matches(value) => value.toDoubleOption
      case _                                            => None

  private def watchResponse(request: Request, response: Response): Response =
    val json = request.header("Accept").exists { raw =>
      acceptRange.findAllIn(raw).flatMap(MediaType.parse).exists { media =>
        media.base == "application/json" && quality(media).exists(_ > 0)
      }
    }
    response.header("Location") match
      case Some(location) if json && response.status == Status.SeeOther =>
        response
          .copy(status = Status.Ok)
          .removeHeader("Location")
          .removeHeader("Content-Type")
          .removeHeader("Content-Length")
          .withBody(Body.json(Json.Obj("location" -> Json.Str(location)).toJson))
          .withHeader("Cache-Control", "no-store")
      case _ => response.withHeader("Cache-Control", "no-store")

  private def refused(body: Json.Obj): Response =
    Response(Status.Forbidden).withBody(Body.json(body.toJson)).withHeader("Cache-Control", "no-store")
end HttpStepUp
