package terret.app.watch

import heddle.http.{Body, Method, Request, Response, Status}
import heddle.mcp.approval.{StepUp, WebAuthnVerifier}
import heddle.route.{Handler, PathDsl, Routes}
import heddle.sse.Sse
import terret.app.AuthLog
import terret.mcp.{HttpStepUp, McpApprovalQueue}
import zio.json.*
import zio.json.ast.Json
import zio.{ZIO, durationInt}

private[app] final class WatchApprovals(
    queue: McpApprovalQueue,
    rpId: String,
    verifier: WebAuthnVerifier,
):
  def routes(streams: WatchStreams, csrf: CsrfTokens): Routes[AuthLog & WatchViewer, Nothing] =
    import PathDsl.*
    import heddle.route.string
    Routes(
      Method.GET / "watch" / "mcp" / "approvals" / "events" -> Handler.fromFunctionZIO(_ =>
        WatchRoutes.identified { events(streams, csrf) }
      ),
      (Method.POST / "watch" / "mcp" / "approvals" / string("id") / "approve").handle { (id, request) =>
        WatchRoutes.identified { decide(csrf, request)(approve(id, request)) }
      },
      (Method.POST / "watch" / "mcp" / "approvals" / string("id") / "deny").handle { (id, request) =>
        WatchRoutes.identified { decide(csrf, request)(queue.deny(id).fold(problem, _ => accepted)) }
      },
    )

  private def decide(csrf: CsrfTokens, request: Request)(action: => ZIO[Any, Nothing, Response])(using
      viewer: WatchViewer
  ): ZIO[AuthLog, Nothing, Response] =
    if !viewer.signedIn then ZIO.succeed(WatchSecurity.denied)
    else WatchRoutes.mutate(csrf, request)(_ => action)

  private def approve(id: String, request: Request): ZIO[Any, Nothing, Response] =
    request.headers.getAll(HttpStepUp.Header).toList match
      case Nil        => queue.pending(id).fold(problem, challenge)
      case raw :: Nil =>
        proof(id, raw) match
          case None            => ZIO.succeed(error(Status.BadRequest, StepUp.Malformed))
          case Some(assertion) =>
            queue
              .approve(id, assertion)
              .provideEnvironment(zio.ZEnvironment(verifier))
              .fold(problem, _ => accepted)
      case _ => ZIO.succeed(error(Status.BadRequest, StepUp.Malformed))

  private def proof(id: String, raw: String): Option[Json.Obj] =
    for
      value <- raw.fromJson[Json.Obj].toOption
      if value.fields.size == 2 && value.get("challenge").contains(Json.Str(id))
      assertion <- value.get("assertion").collect { case obj: Json.Obj => obj }
      if assertion.fields.map(_._1).distinct.size == assertion.fields.size
    yield assertion

  private def events(streams: WatchStreams, csrf: CsrfTokens)(using viewer: WatchViewer): ZIO[Any, Nothing, Response] =
    if !viewer.signedIn then ZIO.succeed(WatchSecurity.denied)
    else
      csrf.issue(viewer.id).flatMap { token =>
        streams
          .acquire(viewer.id)
          .fold(
            _ => WatchSecurity.busy,
            _ =>
              val pending = queue.changes
                .mapZIO(rows => WatchPage.approvalsHtml(rows, token))
                .map(WatchPatch.approvals)
                .mergeHaltLeft(Sse.heartbeatEvery(15.seconds))
              val live = viewer match
                case WatchViewer.Session(session)                     => pending.interruptWhen(session.ended)
                case WatchViewer.Access(_) | WatchViewer.Bootstrap(_) => pending
              Response.fromServerSentEvents(live.ensuring(streams.release(viewer.id))),
          )
      }

  private def challenge(row: McpApprovalQueue.Pending): Response =
    json(
      Status.Forbidden,
      Json.Obj(
        "error"            -> Json.Str(StepUp.ApprovalRequired),
        "challenge"        -> Json.Str(row.id),
        "expiresAt"        -> Json.Num(row.expiresAt.toEpochMilli),
        "rpId"             -> Json.Str(rpId),
        "userVerification" -> Json.Str("required"),
      ),
    )

  private def accepted: Response = json(Status.Ok, Json.Obj())

  private def problem(fault: McpApprovalQueue.DecisionError): Response = fault match
    case McpApprovalQueue.DecisionError.Gone       => error(Status.Conflict, StepUp.Expired)
    case McpApprovalQueue.DecisionError.Invalid(_) => error(Status.Forbidden, StepUp.Invalid)

  private def error(status: Status, code: String): Response = json(status, Json.Obj("error" -> Json.Str(code)))

  private def json(status: Status, body: Json.Obj): Response =
    Response(status).withBody(Body.json(body.toJson)).withHeader("Cache-Control", "no-store")
end WatchApprovals
