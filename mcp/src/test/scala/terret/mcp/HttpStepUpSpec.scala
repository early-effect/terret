package terret.mcp

import heddle.http.{Body, Form, MediaType, Method, Request, Response, Status}
import heddle.route.{Handler, PathDsl, Routes}
import heddle.mcp.approval.StepUp
import heddle.mcp.events.{Events, WebhookTransport}
import heddle.mcp.protocol.{CanonicalArgs, ToolName}
import heddle.oauth.passkey.{PasskeyPolicy, PasskeyStore, UserVerification}
import terret.Terret
import terret.config.TerretConfig
import terret.find.{Access, FindResult, Grant, Runner, ServerName}
import terret.github.{GhAccess, GhGrant}
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.milestone.Milestones
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.{Ref, ZIO, ZLayer, durationInt}

object HttpStepUpSpec extends ZIOSpecDefault:
  private type Env = Milestones & Events.Env & StepUp.Env & PasskeyStore

  private enum Fault:
    case Build(error: TerretMcpError)
    case Missing(field: String)
    case Body
    case Sign(error: StepUpSupport.Fault)
    case Fixture(error: StepUpSupport.Fault)
    case Config(error: zio.Config.Error)

  def spec = suite("HTTP passkey step-up")(
    test("every mutating job requires approval before reaching its handler") {
      val server         = ServerName("fixture")
      val runner: Runner = (_, _, _) => ZIO.dieMessage("delegated call ran before approval")
      val tools          = ToolSurface.direct(
        (_, _, _) => ZIO.succeed(FindResult.empty),
        runner,
        Access(zio.Chunk(Grant(server, None)), Set(server)),
      )
      withServer(StepUpSupport.registered, tools = tools, access = GhAccess(Set(GhGrant.Write))) { (terret, served) =>
        for
          existing <- fixtureSession(terret)
          replies  <- ZIO.foreach(mutations(existing)) { (path, args) =>
            served
              .routes(post(path, args))
              .merge
              .map(response => response.status == Status.Forbidden && code(response).contains(StepUp.ApprovalRequired))
          }
          sessions <- terret.list
          mcp      <- served.routes(Request.post("/mcp", Body.json("{}"))).merge
        yield assertTrue(
          replies.forall(identity),
          sessions.map(_.id.value).toList == List(existing),
          mcp.status != Status.NotFound,
        )
      }
    },
    test("a real assertion opens once and HTTP reads retain their ordinary responses") {
      withServer(StepUpSupport.registered) { (_, served) =>
        val request = post("/sessions", open)
        for
          first     <- served.routes(request).merge
          id        <- field(first, "challenge")
          assertion <- StepUpSupport.assertion(id).mapError(Fault.Sign(_))
          approved = signed(request, id, assertion)
          opened  <- served.routes(approved).merge
          session <- field(opened, "session")
          replay  <- served.routes(approved).merge
          status  <- served.routes(post("/sessions/status", Json.Obj("session" -> Json.Str(session)))).merge
          listed  <- served.routes(Request.get("/sessions")).merge
          missing <- served.routes(Request.get("/absent")).merge
        yield assertTrue(
          opened.status == Status.Ok,
          replay.status == Status.Forbidden,
          code(replay).contains(StepUp.Replay),
          status.status == Status.Ok,
          listed.status == Status.Ok,
          missing.status == Status.NotFound,
        )
      }
    },
    test("an expired assertion leaves the session store unchanged") {
      withServer(StepUpSupport.registered) { (terret, served) =>
        val request = post("/sessions", open)
        for
          first     <- served.routes(request).merge
          id        <- field(first, "challenge")
          assertion <- StepUpSupport.assertion(id).mapError(Fault.Sign(_))
          _         <- TestClock.adjust(61.seconds)
          expired   <- served.routes(signed(request, id, assertion)).merge
          sessions  <- terret.list
        yield assertTrue(code(expired).contains(StepUp.Expired), sessions.isEmpty)
      }
    },
    test("an unenrolled credential cannot open a session") {
      withServer(StepUpSupport.present) { (terret, served) =>
        val request = post("/sessions", open)
        for
          first     <- served.routes(request).merge
          id        <- field(first, "challenge")
          assertion <- StepUpSupport.assertion(id).mapError(Fault.Sign(_))
          denied    <- served.routes(signed(request, id, assertion)).merge
          sessions  <- terret.list
        yield assertTrue(code(denied).contains(StepUp.UnknownCredential), sessions.isEmpty)
      }
    },
    test("argument and operation substitution cannot spend an approval") {
      withServer(StepUpSupport.registered) { (terret, served) =>
        val request = post("/sessions", open)
        for
          existing  <- fixtureSession(terret)
          first     <- served.routes(request).merge
          id        <- field(first, "challenge")
          assertion <- StepUpSupport.assertion(id).mapError(Fault.Sign(_))
          changed   <- served
            .routes(
              signed(
                post("/sessions", Json.Obj("workspace" -> Json.Str("/other"), "allow" -> Json.Arr())),
                id,
                assertion,
              )
            )
            .merge
          other <- served
            .routes(signed(post("/sessions/cancel", Json.Obj("session" -> Json.Str(existing))), id, assertion))
            .merge
          sessions <- terret.list
        yield assertTrue(
          code(changed).contains(StepUp.Mismatch),
          code(other).contains(StepUp.Mismatch),
          sessions.map(_.id.value).toList == List(existing),
        )
      }
    },
    test("HTTP and MCP share the challenge's single-use store when MCP opts in") {
      withServer(StepUpSupport.registered, mcpStepUp = true) { (_, served) =>
        val request = post("/sessions", open)
        for
          first     <- served.routes(request).merge
          id        <- field(first, "challenge")
          assertion <- StepUpSupport.assertion(id).mapError(Fault.Sign(_))
          opened    <- StepUpSupport
            .send(served.mcp, ToolName("open"), open, 1, StepUpSupport.meta(id, assertion))
            .mapError(_ => Fault.Body)
          replay <- served.routes(signed(request, id, assertion)).merge
        yield assertTrue(StepUpSupport.codeOf(opened).isEmpty, code(replay).contains(StepUp.Replay))
      }
    },
    test("direct HTTP reads and mutations keep their own approval rules with a structured MCP policy") {
      val layer = StepUpClassifier.layer >>> McpStepUpAuthorization.layer(
        McpStepUpPolicy(enabled = true, alwaysRequire = Set(McpStepUpAction.Find)),
        ApprovedReadRoots.empty,
        1.second,
      )
      ZIO.service[McpStepUpAuthorization].provideLayer(layer).flatMap { authorization =>
        withServer(StepUpSupport.registered, mcpStepUp = true, authorization = Some(authorization)) { (_, served) =>
          val args = Json.Obj("query" -> Json.Str("search"), "k" -> Json.Num(1))
          for
            httpRead <- served.routes(post("/find", args)).merge
            mcpRead  <- StepUpSupport.send(served.mcp, ToolName("find"), args, 1, Json.Obj()).mapError(_ => Fault.Body)
            mutation <- served.routes(post("/sessions", open)).merge
          yield assertTrue(
            httpRead.status == Status.Ok,
            StepUpSupport.codeOf(mcpRead).contains(StepUp.ApprovalRequired),
            code(mutation).contains(StepUp.ApprovalRequired),
          )
        }
      }
    },
    test("malformed and duplicate approval headers fail closed") {
      withServer(StepUpSupport.registered) { (terret, served) =>
        val request = post("/sessions", open)
        for
          malformed <- served.routes(request.withHeader(HttpStepUp.Header, "[]")).merge
          duplicate <- served
            .routes(request.addHeader(HttpStepUp.Header, "{}").addHeader(HttpStepUp.Header, "{}"))
            .merge
          sessions <- terret.list
        yield assertTrue(
          code(malformed).contains(StepUp.Malformed),
          code(duplicate).contains(StepUp.Malformed),
          sessions.isEmpty,
        )
      }
    },
    test("watch forms bind method, body, CSRF, path and query and execute exactly once") {
      import PathDsl.*
      withServer(StepUpSupport.registered) { (_, _) =>
        for
          hits <- Ref.make(0)
          raw = Routes(
            Method.GET / "watch"           -> Handler.succeed(Response.text("read")),
            Method.POST / "watch" / "open" -> Handler.fromFunctionZIO(_ =>
              hits
                .update(_ + 1)
                .as(
                  Response
                    .redirect("/watch/selected?keys=keep", Status.SeeOther)
                    .withHeader("X-Content-Type-Options", "nosniff")
                )
            ),
            Method.PUT / "watch" / "open" -> Handler.fromFunctionZIO(_ =>
              hits.update(_ + 1).as(Response.text("updated"))
            ),
            Method.POST / "watch" / "cancel" -> Handler.fromFunctionZIO(_ =>
              hits.update(_ + 1).as(Response.text("cancelled"))
            ),
          )
          routes  = HttpStepUp.watch(raw, StepUpSupport.policy)
          request = Request
            .post("/watch/open?view=all", Body.form(Form("csrf" -> "token", "prompt" -> "hello")))
            .withHeader("Accept", "application/json")
          read      <- routes(Request.get("/watch")).merge
          first     <- routes(request).merge
          id        <- field(first, "challenge")
          assertion <- StepUpSupport.assertion(id).mapError(Fault.Sign(_))
          changed   <- routes(
            signed(request.copy(body = Body.form(Form("csrf" -> "token", "prompt" -> "other"))), id, assertion)
          ).merge
          csrf <- routes(
            signed(request.copy(body = Body.form(Form("csrf" -> "other", "prompt" -> "hello"))), id, assertion)
          ).merge
          other     <- routes(signed(Request.post("/watch/cancel?view=all", request.body), id, assertion)).merge
          query     <- routes(signed(Request.post("/watch/open?view=other", request.body), id, assertion)).merge
          method    <- routes(signed(request.copy(method = Method.PUT), id, assertion)).merge
          malformed <- routes(request.withHeader(HttpStepUp.Header, "[]")).merge
          duplicate <- routes(request.addHeader(HttpStepUp.Header, "{}").addHeader(HttpStepUp.Header, "{}")).merge
          keys      <- routes(
            request.withHeader(HttpStepUp.Header, """{"challenge":"a","challenge":"b","assertion":{}}""")
          ).merge
          badAccept       <- routes(signed(request.withHeader("Accept", "not-a-media-range"), id, assertion)).merge
          duplicateAccept <- routes(signed(request.addHeader("Accept", "application/json"), id, assertion)).merge
          approved        <- routes(signed(request, id, assertion)).merge
          replay          <- routes(signed(request, id, assertion)).merge
          legacy = request.copy(headers = request.headers.remove("Accept"))
          next             <- routes(legacy).merge
          nextId           <- field(next, "challenge")
          nextAssertion    <- StepUpSupport.assertion(nextId).mapError(Fault.Sign(_))
          redirected       <- routes(signed(legacy, nextId, nextAssertion)).merge
          expiring         <- routes(request).merge
          expiringId       <- field(expiring, "challenge")
          expiredAssertion <- StepUpSupport.assertion(expiringId).mapError(Fault.Sign(_))
          _                <- TestClock.adjust(61.seconds)
          expired          <- routes(signed(request, expiringId, expiredAssertion)).merge
          calls            <- hits.get
        yield assertTrue(
          read.status == Status.Ok,
          code(changed).contains(StepUp.Mismatch),
          code(other).contains(StepUp.Mismatch),
          code(csrf).contains(StepUp.Mismatch),
          code(query).contains(StepUp.Mismatch),
          code(method).contains(StepUp.Mismatch),
          code(malformed).contains(StepUp.Malformed),
          code(duplicate).contains(StepUp.Malformed),
          code(keys).contains(StepUp.Malformed),
          badAccept.status == Status.BadRequest,
          duplicateAccept.status == Status.BadRequest,
          approved.status == Status.Ok,
          json(approved).contains(Json.Obj("location" -> Json.Str("/watch/selected?keys=keep"))),
          approved.header("Location").isEmpty,
          approved.header("Content-Type").flatMap(MediaType.parse).exists(_.base == "application/json"),
          approved.header("X-Content-Type-Options").contains("nosniff"),
          first.header("Cache-Control").contains("no-store"),
          approved.header("Cache-Control").contains("no-store"),
          replay.header("Cache-Control").contains("no-store"),
          redirected.header("Cache-Control").contains("no-store"),
          code(replay).contains(StepUp.Replay),
          json(replay).forall(body => body.get("rpId").isEmpty && body.get("userVerification").isEmpty),
          redirected.status == Status.SeeOther,
          redirected.header("Location").contains("/watch/selected?keys=keep"),
          code(expired).contains(StepUp.Expired),
          calls == 2,
        )
      }
    },
    test("alias and sign-in posts return a location without a passkey challenge") {
      import PathDsl.*
      withServer(StepUpSupport.registered) { (_, _) =>
        val back = "/watch?view=models&source=bedrock"
        val raw  = Routes(
          Method.POST / "watch" / "models"            -> Handler.succeed(Response.redirect(back, Status.SeeOther)),
          Method.POST / "watch" / "models" / "login"  -> Handler.succeed(Response.redirect(back, Status.SeeOther)),
          Method.POST / "watch" / "models" / "delete" -> Handler.succeed(Response.redirect(back, Status.SeeOther)),
        )
        val routes = HttpStepUp.watch(raw, StepUpSupport.policy)
        ZIO
          .foreach(List("/watch/models", "/watch/models/login", "/watch/models/delete")) { path =>
            val request = Request
              .post(path, Body.form(Form("csrf" -> "token", "profile" -> "us-dev")))
              .withHeader("Accept", "application/json")
              .withHeader("Host", "127.0.0.1:8081")
            routes(request).merge.map { response =>
              response.status == Status.Ok &&
              json(response).contains(Json.Obj("location" -> Json.Str(back))) &&
              response.header("Location").isEmpty
            }
          }
          .map(results => assertTrue(results.forall(identity)))
      }
    },
    test("watch redirects require a positive explicit JSON media range") {
      import PathDsl.*
      withServer(StepUpSupport.registered) { (_, _) =>
        val raw =
          Routes(Method.POST / "watch" / "open" -> Handler.succeed(Response.redirect("/watch", Status.SeeOther)))
        val routes = HttpStepUp.watch(raw, StepUpSupport.policy)
        ZIO
          .foreach(
            List(
              "application/json"                                -> Status.Ok,
              "text/html, application/json;q=0.5"               -> Status.Ok,
              "Application/Json"                                -> Status.Ok,
              "application/json;profile=\"a,b\""                -> Status.Ok,
              "*/*"                                             -> Status.SeeOther,
              "text/html,application/xhtml+xml;q=0.9,*/*;q=0.8" -> Status.SeeOther,
              "application/json;q=0"                            -> Status.SeeOther,
              "application/json;q=garbage"                      -> Status.BadRequest,
              "application/json;q=0.5;q=1"                      -> Status.BadRequest,
              "application/json\r\n"                            -> Status.BadRequest,
            )
          ) { (accept, expected) =>
            val request = Request.post("/watch/open", Body.form(Form("csrf" -> "token")))
            for
              first     <- routes(request).merge
              id        <- field(first, "challenge")
              assertion <- StepUpSupport.assertion(id).mapError(Fault.Sign(_))
              response  <- routes(signed(request.withHeader("Accept", accept), id, assertion)).merge
            yield response.status == expected
          }
          .map(results => assertTrue(results.forall(identity)))
      }
    },
    test("watch challenges expose only public ceremony options for either verification policy") {
      import PathDsl.*
      withServer(StepUpSupport.registered) { (_, _) =>
        for
          hits <- Ref.make(0)
          raw = Routes(
            Method.POST / "watch" / "open" -> Handler.fromFunctionZIO(_ => hits.update(_ + 1).as(Response.ok))
          )
          results <- ZIO.foreach(
            List(
              PasskeyPolicy("watch.example", Set("https://private.example"), UserVerification.Required)  -> "required",
              PasskeyPolicy("other.example", Set("https://private.example"), UserVerification.Preferred) -> "preferred",
            )
          ) { (policy, verification) =>
            for
              response <- HttpStepUp
                .watch(raw, policy)(Request.post("/watch/open", Body.form(Form("csrf" -> "token"))))
                .merge
              challenge <- field(response, "challenge")
              rp        <- field(response, "rpId")
              uv        <- field(response, "userVerification")
            yield response.status == Status.Forbidden && code(response).contains(StepUp.ApprovalRequired) &&
              scala.util
                .Try(java.util.UUID.fromString(challenge))
                .isSuccess && rp == policy.rpId && uv == verification &&
              json(response).exists(body =>
                body.fields.map(_._1).toSet ==
                  Set("error", "challenge", "expiresAt", "argsHash", "rpId", "userVerification")
              )
          }
          calls <- hits.get
        yield assertTrue(results.forall(identity), calls == 0)
      }
    },
    test("an unenrolled watch assertion cannot reach the action") {
      import PathDsl.*
      withServer(StepUpSupport.present) { (_, _) =>
        for
          hits <- Ref.make(0)
          raw = Routes(
            Method.POST / "watch" / "open" -> Handler.fromFunctionZIO(_ =>
              hits.update(_ + 1).as(Response.redirect("/watch/selected", Status.SeeOther))
            )
          )
          routes  = HttpStepUp.watch(raw, StepUpSupport.policy)
          request = Request
            .post("/watch/open", Body.form(Form("csrf" -> "token")))
            .withHeader("Accept", "application/json")
          first     <- routes(request).merge
          id        <- field(first, "challenge")
          assertion <- StepUpSupport.assertion(id).mapError(Fault.Sign(_))
          denied    <- routes(signed(request, id, assertion)).merge
          calls     <- hits.get
        yield assertTrue(
          denied.status == Status.Forbidden,
          code(denied).contains(StepUp.UnknownCredential),
          json(denied).exists(_.fields.map(_._1).toSet == Set("error")),
          calls == 0,
        )
      }
    },
    test("concurrent watch retries spend one challenge and execute one action") {
      import PathDsl.*
      withServer(StepUpSupport.registered) { (_, _) =>
        for
          hits <- Ref.make(0)
          raw = Routes(
            Method.POST / "watch" / "open" -> Handler.fromFunctionZIO(_ =>
              hits.update(_ + 1).as(Response.redirect("/watch/selected", Status.SeeOther))
            )
          )
          routes  = HttpStepUp.watch(raw, StepUpSupport.policy)
          request = Request
            .post("/watch/open", Body.form(Form("csrf" -> "token")))
            .withHeader("Accept", "application/json")
          first     <- routes(request).merge
          id        <- field(first, "challenge")
          assertion <- StepUpSupport.assertion(id).mapError(Fault.Sign(_))
          replies   <- ZIO.foreachPar(List.fill(2)(signed(request, id, assertion)))(retry => routes(retry).merge)
          calls     <- hits.get
        yield assertTrue(
          replies.count(_.status == Status.Ok) == 1,
          replies.count(response => code(response).contains(StepUp.Replay)) == 1,
          calls == 1,
        )
      }
    },
    test("duplicate JSON keys execute only the canonical approved value") {
      withServer(StepUpSupport.registered) { (terret, served) =>
        val args = Json.Obj("workspace" -> Json.Str("/work"), "workspace" -> Json.Str("/other"), "allow" -> Json.Arr())
        val canonical = CanonicalArgs.obj(args)
        val request   = post("/sessions", args)
        for
          first     <- served.routes(request).merge
          id        <- field(first, "challenge")
          assertion <- StepUpSupport.assertion(id).mapError(Fault.Sign(_))
          opened    <- served.routes(signed(request, id, assertion)).merge
          sessions  <- terret.list
        yield assertTrue(
          opened.status == Status.Ok,
          sessions.length == 1,
          sessions.forall(session => canonical.get("workspace").contains(Json.Str(session.workspace.path.toString))),
        )
      }
    },
  )

  private val open = Json.Obj("workspace" -> Json.Str("/work"), "allow" -> Json.Arr())

  private def fixtureSession(terret: Terret): ZIO[Any, Fault, String] =
    ZIO.fromEither(Workspace.from("/work")).mapError(_ => Fault.Body).flatMap { workspace =>
      terret.open(workspace).mapBoth(_ => Fault.Body, _.id.value)
    }

  private def mutations(id: String): List[(String, Json.Obj)] =
    val session                                 = Json.Obj("session" -> Json.Str(id))
    def fields(args: (String, Json)*): Json.Obj = Json.Obj(session.fields ++ zio.Chunk.fromIterable(args))
    List(
      "/sessions"        -> open,
      "/sessions/run"    -> fields("prompt" -> Json.Str("hello")),
      "/sessions/resume" -> session,
      "/sessions/cancel" -> session,
      "/call"            -> Json
        .Obj("server" -> Json.Str("fixture"), "tool" -> Json.Str("example"), "arguments" -> Json.Str("{}")),
      "/gh/pr/create"  -> fields("title" -> Json.Str("Test"), "body" -> Json.Str("Test")),
      "/gh/pr/comment" -> fields("number" -> Json.Num(1), "body" -> Json.Str("Test")),
      "/gh/pr/merge"   -> Json.Obj(
        "session" -> Json.Str(id),
        "number"  -> Json.Num(1),
        "method"  -> GhMerge.Squash.toJsonAST.getOrElse(Json.Null),
        "sha"     -> Json.Str("a" * 40),
      ),
      "/gh/issue/create"  -> fields("title" -> Json.Str("Test"), "body" -> Json.Str("Test")),
      "/gh/issue/comment" -> fields("number" -> Json.Num(1), "body" -> Json.Str("Test")),
      "/gh/push"          -> session,
    )

  private def post(path: String, args: Json.Obj): Request = Request.post(path, Body.json(args.toJson))

  private def signed(request: Request, challenge: String, assertion: Json): Request =
    request.withHeader(HttpStepUp.Header, Json.Obj("challenge" -> Json.Str(challenge), "assertion" -> assertion).toJson)

  private def json(response: Response): Option[Json.Obj] =
    response.body.text.flatMap(_.fromJson[Json].toOption).collect { case obj: Json.Obj => obj }

  private def code(response: Response): Option[String] =
    json(response).flatMap(_.get("error")).collect { case Json.Str(value) => value }

  private def field(response: Response, name: String): ZIO[Any, Fault, String] =
    ZIO
      .fromOption(json(response).flatMap(_.get(name)).collect { case Json.Str(value) => value })
      .orElseFail(Fault.Missing(name))

  private def withServer(
      layer: ZLayer[Any, StepUpSupport.Fault, StepUp.Env & PasskeyStore],
      mcpStepUp: Boolean = false,
      tools: ToolSurface = ToolSurface.closed,
      access: GhAccess = GhAccess.empty,
      authorization: Option[McpStepUpAuthorization] = None,
  )(
      use: (Terret, Served) => ZIO[Env, Fault, TestResult]
  ): ZIO[Any, Fault, TestResult] =
    ZIO.scoped {
      for
        memory <- InMemory.make(Script.echo)
        terret <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
        served <- ZIO
          .fromEither(
            TerretMcp.served(
              terret,
              "test",
              tools = tools,
              access = access,
              mcpStepUp = mcpStepUp,
              authorization = authorization,
            )
          )
          .mapError(Fault.Build(_))
        env <- (served.mcp.eventsLayer ++ WebhookTransport.unavailable ++ Milestones.live ++ layer).build
          .mapError {
            case error: StepUpSupport.Fault => Fault.Fixture(error)
            case error: zio.Config.Error    => Fault.Config(error)
          }
        result <- use(terret, served).provideEnvironment(env)
      yield result
    }
end HttpStepUpSpec
