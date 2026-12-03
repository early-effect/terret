package terret.app.watch

import heddle.crypto.{Digest, P256}
import heddle.http.{Body, Form, Request}
import heddle.mcp.approval.{ChallengeStore, StepUp, WebAuthnVerifier}
import heddle.mcp.events.WebhookTransport
import heddle.mcp.protocol.{ClientRequest, Message, Methods, ProtocolVersion, RequestId, ToolName}
import heddle.mcp.transport.Http
import heddle.oauth.passkey.{PasskeyPolicy, PasskeyStore, UserVerification}
import heddle.sse.SseCodec
import terret.Terret
import terret.app.{AccessActor, AccessGate, AccessJwt, AuthLog, Ingress}
import terret.config.TerretConfig
import terret.hooks.Hooks
import terret.mcp.{EventsKey, HttpStepUp, McpApprovalQueue, TerretMcp}
import terret.memory.{InMemory, Script}
import terret.milestone.Milestones
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, Queue, ZIO, ZLayer, durationInt}

object WatchApprovalsSpec extends ZIOSpecDefault:
  private val rpId   = "terret.earlyeffect.rocks"
  private val origin = s"https://$rpId"
  private val policy = PasskeyPolicy(rpId, Set(origin), UserVerification.Preferred)
  private val jwt    = "fixture-owner"
  private val owner  = AccessJwt.viewer(jwt)

  private enum Fault:
    case MissingKey, MissingApproval
    case TimedOut(waitingFor: String)

  def spec =
    val tests = suite("watch MCP approvals")(
      test("browser form POSTs approve with a configured passkey or deny the exact pending MCP call") {
        ZIO.scoped {
          for
            memory   <- InMemory.make(Script.echo)
            terret   <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
            queue    <- McpApprovalQueue.make(McpApprovalQueue.Lifetime.default, s"$origin/watch")
            served   <- ZIO.fromEither(TerretMcp.served(terret, "test", mcpStepUp = true, approvals = Some(queue)))
            key      <- ZIO.fromOption(EventsKey.from("test-key")).orElseFail(Fault.MissingKey)
            csrf     <- CsrfTokens.make
            token    <- csrf.issue(owner)
            streams  <- WatchStreams.make
            steer    <- Steer.make(terret, Chunk.empty)
            controls <- (WatchEnrollmentSpec.registerFixture *> ZIO.service[WatchApprovals]).provide(
              ZLayer.succeed(queue),
              PasskeyStore.memory,
              Digest.live,
              P256.live,
              WatchApprovals.layer(policy),
            )
            watch  = WatchRoutes.routes(terret, streams, steer, csrf, approvals = Some(queue))
            routes = Ingress.tunnel(
              served.routes,
              HttpStepUp.watch(watch, policy) ++ controls.routes(streams, csrf),
              WatchRoutes.assets,
              key,
              WatchAuth(true, None, csrf, policy.origins),
            )
            env <- (AuthLog.live ++ AccessGate.open ++ served.mcp.eventsLayer ++ WebhookTransport.unavailable ++
              Milestones.live ++ ChallengeStore.memory ++ WebAuthnVerifier.notConfigured).build
            run     = (req: Request) => routes(req).provideEnvironment(env)
            asOwner = (req: Request) => run(req.withHeader(AccessActor.Header, jwt))
            events  = Request.get("/watch/mcp/approvals/events")
            live    <- asOwner(events)
            updates <- Queue.unbounded[String]
            pull    <- SseCodec
              .stream(live.body.toStream)
              .filter(_.event.exists(_.value == WatchPatch.ElementsEvent))
              .foreach(frame => updates.offer(frame.data))
              .forkScoped
            initial <- updates.take.timeoutFail(Fault.TimedOut("initial stream"))(3.seconds)
            waiting <- run(mcpOpen(1)).forkScoped
            next    <- updates.take.timeoutFail(Fault.TimedOut("pending call stream update"))(3.seconds)
            pending <- queue.snapshot
              .flatMap(rows => ZIO.fromOption(rows.headOption))
              .orElseFail(Fault.MissingApproval)
            snapshot <- asOwner(Request.get("/watch"))
            boot     <- controls
              .routes(streams, csrf)(events)
              .provide(AuthLog.live, ZLayer.succeed[WatchViewer](WatchViewer.Bootstrap(owner)))
            path = s"/watch/mcp/approvals/${pending.id}/approve"
            form = post(path, token)
            badCsrf          <- asOwner(post(path, "invalid"))
            cross            <- asOwner(form.withHeader("Sec-Fetch-Site", "cross-site"))
            wrongPort        <- asOwner(form.withHeader("Origin", s"$origin:8443"))
            outsider         <- run(form)
            unknown          <- asOwner(post(s"/watch/mcp/approvals/${pending.id}/other", token))
            challenge        <- asOwner(form)
            wrongId          <- asOwner(form.withHeader(HttpStepUp.Header, """{"challenge":"wrong","assertion":{}}"""))
            wrongOriginProof <- WatchEnrollmentSpec.signedEnvelope(
              pending.id,
              rpId = rpId,
              origin = "https://other.earlyeffect.rocks",
            )
            wrongOrigin  <- asOwner(form.withHeader(HttpStepUp.Header, wrongOriginProof))
            wrongRpProof <- WatchEnrollmentSpec.signedEnvelope(pending.id, rpId = "earlyeffect.rocks", origin = origin)
            wrongRp      <- asOwner(form.withHeader(HttpStepUp.Header, wrongRpProof))
            unverifiedProof <- WatchEnrollmentSpec.signedEnvelope(pending.id, rpId = rpId, origin = origin, flags = 1)
            unverified      <- asOwner(form.withHeader(HttpStepUp.Header, unverifiedProof))
            before          <- terret.list
            proof           <- WatchEnrollmentSpec.signedEnvelope(pending.id, rpId = rpId, origin = origin)
            signed = form.withHeader(HttpStepUp.Header, proof)
            done      <- asOwner(signed)
            tool      <- waiting.join.timeoutFail(Fault.TimedOut("approved tool result"))(3.seconds)
            toolText  <- tool.body.utf8
            last      <- updates.take.timeoutFail(Fault.TimedOut("approval removal stream update"))(3.seconds)
            replay    <- asOwner(signed)
            after     <- terret.list
            second    <- run(mcpOpen(2)).forkScoped
            _         <- updates.take.timeoutFail(Fault.TimedOut("second pending call stream update"))(3.seconds)
            deniedRow <- queue.snapshot
              .flatMap(rows => ZIO.fromOption(rows.headOption))
              .orElseFail(Fault.MissingApproval)
            deny = post(s"/watch/mcp/approvals/${deniedRow.id}/deny", token)
            wrongDeny    <- asOwner(deny.withHeader("Origin", s"$origin:8443"))
            denied       <- asOwner(deny)
            deniedResult <- second.join
              .timeoutFail(Fault.TimedOut("denied tool result"))(3.seconds)
              .flatMap(_.body.utf8)
            finalRows <- terret.list
            _         <- pull.interrupt.timeoutFail(Fault.TimedOut("approval stream interruption"))(3.seconds)
            held      <- streams.held(owner)
            challengeJson = challenge.body.text.flatMap(_.fromJson[Json.Obj].toOption)
          yield assertTrue(
            initial.contains("selector #mcp-approvals"),
            !initial.contains("data-mcp-approval="),
            next.contains("workspace: /work"),
            snapshot.body.text.exists(html =>
              html.contains(s"action=\"$path\"") && html.contains(
                s"formaction=\"/watch/mcp/approvals/${pending.id}/deny\""
              )
            ),
          ) && assertTrue(
            boot.status.code == 401,
            badCsrf.status.code == 401,
            cross.status.code == 403,
            wrongPort.status.code == 403,
          ) && assertTrue(
            outsider.status.code == 401,
            unknown.status.code == 404,
            challenge.status.code == 403,
            challengeJson.flatMap(_.get("error")).contains(Json.Str(StepUp.ApprovalRequired)),
          ) && assertTrue(
            challengeJson.flatMap(_.get("challenge")).contains(Json.Str(pending.id)),
            challengeJson.flatMap(_.get("rpId")).contains(Json.Str(rpId)),
            challengeJson.flatMap(_.get("userVerification")).contains(Json.Str("required")),
            wrongId.status.code == 400,
          ) && assertTrue(
            wrongOrigin.status.code == 403,
            wrongRp.status.code == 403,
            unverified.status.code == 403,
            before.isEmpty,
          ) && assertTrue(
            done.status.code == 200,
            done.header("Location").isEmpty,
            !last.contains("data-mcp-approval="),
            replay.status.code == 409,
          ) && assertTrue(
            after.size == 1,
            tool.status.code == 200,
            after.exists(session => toolText.contains(session.id.value)),
            wrongDeny.status.code == 403,
          ) && assertTrue(
            denied.status.code == 200,
            deniedResult.contains("approval_denied"),
            finalRows == after,
            held == 0,
          )
        }
      }
    )
    tests @@ TestAspect.withLiveClock @@ TestAspect.timeout(20.seconds)

  private def mcpOpen(id: Int): Request =
    val request = Message
      .stateless(
        RequestId.Num(id),
        ClientRequest
          .CallTool(ToolName("open"), Json.Obj("workspace" -> Json.Str("/work"), "allow" -> Json.Arr()), Json.Obj()),
      )
      .json
    Request
      .post("/mcp", Body.json(request.toJson))
      .withHeader("Content-Type", "application/json")
      .withHeader("Accept", "application/json")
      .withHeader(Http.ProtocolHeader, ProtocolVersion.Current.value)
      .withHeader(Http.MethodHeader, Methods.CallTool)
      .withHeader(Http.NameHeader, "open")
      .withHeader(EventsKey.Header, "test-key")

  private def post(path: String, token: String): Request =
    Request
      .post(path, Body.form(Form("csrf" -> token)))
      .withHeader("Host", rpId)
      .withHeader("Origin", origin)
      .withHeader("Sec-Fetch-Site", "same-origin")
      .withHeader("Content-Type", "application/x-www-form-urlencoded")
      .withHeader("Accept", "application/json")
end WatchApprovalsSpec
