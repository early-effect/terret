package terret.app.watch

import heddle.http.{Body, Form, Request}
import heddle.mcp.approval.{ChallengeStore, WebAuthnFault, WebAuthnVerifier}
import heddle.mcp.events.WebhookTransport
import heddle.mcp.protocol.{ClientRequest, Message, Methods, ProtocolVersion, RequestId, ToolName}
import heddle.mcp.transport.Http
import heddle.sse.SseCodec
import terret.Terret
import terret.app.{AuthLog, Ingress}
import terret.config.TerretConfig
import terret.hooks.Hooks
import terret.mcp.{EventsKey, HttpStepUp, McpApprovalQueue, TerretMcp}
import terret.memory.{InMemory, Script}
import terret.milestone.Milestones
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, Queue, Ref, ZIO, ZLayer, durationInt}

object WatchApprovalsSpec extends ZIOSpecDefault:
  def spec =
    val tests = suite("watch MCP approvals")(
      test("authenticated viewers see pending calls in the page and stream, and decide with CSRF and a bound proof") {
        ZIO.scoped {
          for
            memory  <- InMemory.make(Script.echo)
            terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
            queue   <- McpApprovalQueue.make(McpApprovalQueue.Lifetime.default, "https://watch.example/watch")
            served  <- ZIO.fromEither(TerretMcp.served(terret, "test", mcpStepUp = true, approvals = Some(queue)))
            key     <- ZIO.fromOption(EventsKey.from("test-key")).orElseFail("missing test key")
            csrf    <- CsrfTokens.make
            token   <- csrf.issue("owner")
            streams <- WatchStreams.make
            steer   <- Steer.make(terret, Chunk.empty)
            checked <- Ref.make(Chunk.empty[String])
            verifier = new WebAuthnVerifier:
              def verify(challenge: String, assertion: Json): ZIO[Any, WebAuthnFault, Unit] =
                checked.update(_ :+ challenge)
            controls = WatchApprovals(queue, "watch.example", verifier)
            routes   = WatchRoutes.routes(terret, streams, steer, csrf, approvals = Some(queue)) ++ controls.routes(
              streams,
              csrf,
            )
            asOwner = (request: Request) => routes(request).provide(AuthLog.live, viewer(WatchViewer.Access("owner")))
            events  = Request.get("/watch/mcp/approvals/events")
            live    <- asOwner(events)
            updates <- Queue.unbounded[String]
            pull    <- SseCodec
              .stream(live.body.toStream)
              .filter(_.event.exists(_.value == WatchPatch.ElementsEvent))
              .foreach(frame => updates.offer(frame.data))
              .forkScoped
            initial <- updates.take.timeoutFail(s"initial stream missing, HTTP ${live.status.code}")(3.seconds)
            request = Message
              .stateless(
                RequestId.Num(1),
                ClientRequest.CallTool(
                  ToolName("open"),
                  Json.Obj("workspace" -> Json.Str("/work"), "allow" -> Json.Arr()),
                  Json.Obj(),
                ),
              )
              .json
            mcpCall = Request
              .post("/mcp", Body.json(request.toJson))
              .withHeader("Content-Type", "application/json")
              .withHeader("Accept", "application/json")
              .withHeader(Http.ProtocolHeader, ProtocolVersion.Current.value)
              .withHeader(Http.MethodHeader, Methods.CallTool)
              .withHeader(Http.NameHeader, "open")
              .withHeader(EventsKey.Header, "test-key")
            waiting <- Ingress
              .local(served.routes, key)(mcpCall)
              .provide(
                served.mcp.eventsLayer,
                WebhookTransport.unavailable,
                Milestones.live,
                ChallengeStore.memory,
                WebAuthnVerifier.notConfigured,
              )
              .forkScoped
            next    <- updates.take.timeoutFail("pending call was not streamed")(3.seconds)
            pending <- queue.snapshot
              .flatMap(rows => ZIO.fromOption(rows.headOption))
              .orElseFail("missing pending approval")
            snapshot <- asOwner(Request.get("/watch"))
            boot     <- routes(events).provide(AuthLog.live, viewer(WatchViewer.Bootstrap("owner")))
            path = s"/watch/mcp/approvals/${pending.id}/approve"
            form = post(path, token)
            badCsrf   <- asOwner(post(path, "invalid"))
            cross     <- asOwner(form.withHeader("Sec-Fetch-Site", "cross-site"))
            challenge <- asOwner(form)
            wrong     <- asOwner(form.withHeader(HttpStepUp.Header, proof("wrong")))
            before    <- terret.list
            done      <- asOwner(form.withHeader(HttpStepUp.Header, proof(pending.id)))
            _    <- ZIO.fail(s"decision status: ${done.status.code} ${done.body.text}").unless(done.status.code == 200)
            tool <- waiting.join.timeoutFail("approved tool did not return")(3.seconds)
            toolText <- tool.body.utf8
            last     <- updates.take.timeoutFail("approval removal was not streamed")(3.seconds)
            _        <- pull.interrupt.timeoutFail("approval stream could not be interrupted")(3.seconds)
            after    <- terret.list
            calls    <- checked.get
            held     <- streams.held("owner")
          yield assertTrue(
            initial.contains("selector #mcp-approvals"),
            !initial.contains("data-mcp-approval="),
            next.contains("workspace: /work"),
            snapshot.body.text.exists(_.contains(path)),
            boot.status.code == 401,
            badCsrf.status.code == 401,
            cross.status.code == 403,
            challenge.status.code == 403,
            challenge.body.text.exists(_.contains("\"userVerification\":\"required\"")),
            wrong.status.code == 400,
            before.isEmpty,
            done.status.code == 200,
            !last.contains("data-mcp-approval="),
            after.size == 1,
            tool.status.code == 200,
            after.exists(session => toolText.contains(session.id.value)),
            calls == Chunk(pending.id),
            held == 0,
          )
        }
      }
    )
    tests @@ TestAspect.withLiveClock @@ TestAspect.timeout(20.seconds)

  private def viewer(value: WatchViewer) = ZLayer.succeed[WatchViewer](value)

  private def post(path: String, token: String): Request =
    Request
      .post(path, Body.form(Form("csrf" -> token)))
      .withHeader("Host", "watch.example")
      .withHeader("Origin", "https://watch.example")
      .withHeader("Sec-Fetch-Site", "same-origin")
      .withHeader("Content-Type", "application/x-www-form-urlencoded")

  private def proof(id: String): String =
    Json.Obj("challenge" -> Json.Str(id), "assertion" -> Json.Obj()).toJson
end WatchApprovalsSpec
