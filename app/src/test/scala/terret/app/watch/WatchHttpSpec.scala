package terret.app.watch

import heddle.http.{Body, Form, MediaType, Method, Request, Response}
import heddle.route.{Handler, PathDsl, Routes}
import slayer.*
import terret.Terret
import terret.app.{AccessActor, AccessGate, AccessJwt, AuthLog, Ingress}
import terret.mcp.{EventsKey, HttpStepUp}
import heddle.mcp.approval.{ChallengeStore, WebAuthnFault, WebAuthnVerifier}
import heddle.oauth.passkey.{PasskeyPolicy, UserVerification}
import zio.json.*
import zio.json.ast.Json
import terret.config.TerretConfig
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.session.SessionId
import terret.workspace.Workspace
import zio.test.*
import zio.{Chunk, IO, Ref, ZIO, ZLayer}

object WatchHttpSpec extends ZIOSpecDefault:
  private enum Fault:
    case MissingChallenge, MissingKey

  def spec = suite("watch http")(
    test("a cross-site post is refused before the handler") {
      val cross = posted("/watch/open")
        .withHeader("Origin", "https://evil.example")
        .withHeader("Host", "127.0.0.1:8081")
        .withHeader("Sec-Fetch-Site", "cross-site")
      val plain = Request
        .post("/sessions/run", Body.text("{}", MediaType.Json))
        .withHeader("Content-Type", "text/plain")
      val json = Request
        .post("/sessions/run", Body.text("{}", MediaType.Json))
        .withHeader("Content-Type", "application/json")
      val mcp = Request
        .post("/mcp", Body.text("{}", MediaType.Json))
        .withHeader("Content-Type", "application/json")
      assertTrue(
        WatchSecurity.screen(cross).exists(_.status.code == 403),
        WatchSecurity.screen(plain).exists(_.status.code == 415),
        WatchSecurity.screen(json).isEmpty,
        WatchSecurity.screen(mcp).isEmpty,
      )
    },
    test("a watch form needs a same-site origin and a urlencoded body") {
      val naked = Request
        .post("/watch/open", Body.form(Form("workspace" -> "/allowed")))
        .withHeader("Content-Type", "application/x-www-form-urlencoded")
      val json = sameSite("/watch/open").withHeader("Content-Type", "application/json")
      assertTrue(
        WatchSecurity.screen(naked).exists(_.status.code == 403),
        WatchSecurity.screen(json).exists(_.status.code == 415),
        WatchSecurity.screen(sameSite("/watch/open")).isEmpty,
        List("Host", "Origin", "Sec-Fetch-Site", "Content-Type", "X-CSRF-Token").forall { name =>
          val request = sameSite("/watch/open").withHeader(name, "one").addHeader(name, "two")
          WatchSecurity.screen(request).exists(_.status.code == 403)
        },
      )
    },
    test("a cross-site watch post does not call steer") {
      ZIO
        .scoped {
          for
            memory  <- InMemory.make(Script.echo)
            terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
            streams <- WatchStreams.make
            csrf    <- CsrfTokens.make
            steer   <- ZIO.service[Steer]
            routes = WatchRoutes.routes(terret, streams, steer, csrf)
            response <- routes(
              posted("/watch/open")
                .withHeader("Origin", "https://evil.example")
                .withHeader("Host", "127.0.0.1:8081")
                .withHeader("Sec-Fetch-Site", "cross-site")
            ).provide(AuthLog.live, viewer)
          yield assertTrue(response.status.code == 403, response.header("Access-Control-Allow-Origin").isEmpty)
        }
        .provide(stubbed[Steer])
    },
    test("a watch post without the synchronizer token does not call steer") {
      ZIO
        .scoped {
          for
            memory  <- InMemory.make(Script.echo)
            terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
            streams <- WatchStreams.make
            csrf    <- CsrfTokens.make
            steer   <- ZIO.service[Steer]
            routes = WatchRoutes.routes(terret, streams, steer, csrf)
            response <- routes(sameSite("/watch/open")).provide(AuthLog.live, viewer)
          yield assertTrue(response.status.code == 401)
        }
        .provide(stubbed[Steer])
    },
    test("the token that the page minted accepts the form") {
      ZIO
        .scoped {
          for
            memory  <- InMemory.make(Script.echo)
            terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
            space   <- ZIO.fromEither(Workspace.from("/work"))
            session <- terret.open(space)
            streams <- WatchStreams.make
            csrf    <- CsrfTokens.make
            token   <- csrf.issue(Actor)
            seen    <- Ref.make(Option.empty[String])
            _       <- stub[Steer](_.queue(any[SessionId]))((_: SessionId) => ZIO.succeed(Chunk.empty))
            _       <- stub[Steer](_.send(any[SessionId], any[String], any[String]))((_, text: String, _) =>
              seen.set(Some(text))
            )
            steer <- ZIO.service[Steer]
            routes = WatchRoutes.routes(terret, streams, steer, csrf)
            sent <- routes(sameSite(s"/watch/${session.id.value}/run", "csrf" -> token, "prompt" -> "hello"))
              .provide(AuthLog.live, viewer)
            got <- seen.get
          yield assertTrue(sent.status.code == 303, got.contains("hello"))
        }
        .provide(stubbed[Steer])
    },
    test("tunnel watch mutations require a passkey before steer even with a valid CSRF token") {
      ZIO
        .scoped {
          for
            memory  <- InMemory.make(Script.echo)
            terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
            streams <- WatchStreams.make
            csrf    <- CsrfTokens.make
            token   <- csrf.issue(Actor)
            steer   <- ZIO.service[Steer]
            key     <- watchKey
            watch = HttpStepUp.watch(
              WatchRoutes.routes(terret, streams, steer, csrf),
              PasskeyPolicy("localhost", Set.empty, UserVerification.Required),
            )
            routes = Ingress.tunnel(
              Routes.empty,
              watch,
              WatchRoutes.assets,
              key,
              WatchAuth(true, None, csrf, Set("http://127.0.0.1:8081")),
            )
            responses <- ZIO.foreach(
              List(
                "/watch/open",
                "/watch/missing/run",
                "/watch/missing/cancel",
                "/watch/missing/resume",
                "/watch/missing/queue/item",
                "/watch/missing/queue/item/drop",
              )
            ) { path =>
              routes(sameSite(path, "csrf" -> token, "prompt" -> "hello"))
                .provide(AccessGate.open, AuthLog.live, ChallengeStore.memory, WebAuthnVerifier.notConfigured)
            }
            sessions <- terret.list
          yield assertTrue(responses.forall(_.status.code == 403), sessions.isEmpty)
        }
        .provide(stubbed[Steer])
    },
    test("approved tunnel forms keep CSRF checks and negotiate JSON without losing security headers") {
      val verifier = ZLayer.succeed(new WebAuthnVerifier:
        def verify(challenge: String, assertion: Json): IO[WebAuthnFault, Unit] = ZIO.unit)
      ZIO
        .scoped {
          for
            memory  <- InMemory.make(Script.echo)
            terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
            space   <- ZIO.fromEither(Workspace.from("/work"))
            session <- terret.open(space)
            streams <- WatchStreams.make
            csrf    <- CsrfTokens.make
            token   <- csrf.issue(Actor)
            hits    <- Ref.make(0)
            _       <- stub[Steer](_.send(any[SessionId], any[String], any[String]))((_, _, _) => hits.update(_ + 1))
            steer   <- ZIO.service[Steer]
            key     <- watchKey
            policy = PasskeyPolicy("watch.example", Set("https://watch.example"), UserVerification.Preferred)
            watch  = HttpStepUp.watch(WatchRoutes.routes(terret, streams, steer, csrf), policy)
            routes = Ingress.tunnel(
              Routes.empty,
              watch,
              WatchRoutes.assets,
              key,
              WatchAuth(true, None, csrf, Set("http://127.0.0.1:8081")),
            )
            request = sameSite(s"/watch/${session.id.value}/run", "csrf" -> token, "prompt" -> "hello")
              .withHeader("Accept", "application/json")
            first    <- routes(request)
            approved <- approvedRequest(first, request)
            sent     <- routes(approved)
            invalid = sameSite(s"/watch/${session.id.value}/run", "csrf" -> "invalid", "prompt" -> "hello")
              .withHeader("Accept", "application/json")
            invalidFirst    <- routes(invalid)
            invalidApproved <- approvedRequest(invalidFirst, invalid)
            denied          <- routes(invalidApproved)
            duplicate       <- routes(approved.addHeader("X-CSRF-Token", token).addHeader("X-CSRF-Token", token))
            crossed         <- routes(approved.withHeader("Origin", "https://evil.example"))
            wrongPort       <- routes(approved.withHeader("Origin", "http://127.0.0.1:8082"))
            calls           <- hits.get
            body     = sent.body.text.flatMap(_.fromJson[Json.Obj].toOption)
            location = WatchQuery.path(Some(session.id.value), WatchQuery.default)
          yield assertTrue(
            first.status.code == 403,
            first.body.text.exists(_.contains("\"rpId\":\"watch.example\"")),
            first.body.text.exists(_.contains("\"userVerification\":\"preferred\"")),
            sent.status.code == 200,
          ) && assertTrue(
            body.flatMap(_.get("location")).contains(Json.Str(location)),
            sent.header("Location").isEmpty,
            sent.header("Content-Type").flatMap(MediaType.parse).exists(_.base == "application/json"),
            sent.header("X-Content-Type-Options").contains("nosniff"),
          ) && assertTrue(
            sent.header("Content-Security-Policy").exists(_.contains("frame-ancestors 'none'")),
            sent.header("Strict-Transport-Security").exists(_.contains("max-age=31536000")),
            denied.status.code == 401,
            duplicate.status.code == 403,
          ) && assertTrue(
            duplicate.body.text.exists(_.contains("access denied")),
            crossed.status.code == 403,
            wrongPort.status.code == 403,
            wrongPort.body.text.exists(_.contains("access denied")),
          ) && assertTrue(
            crossed.body.text.exists(_.contains("access denied")),
            calls == 1,
          )
        }
        .provide(stubbed[Steer], AccessGate.open, AuthLog.live, ChallengeStore.memory, verifier)
    },
    test("the local listener does not serve a watch post") {
      for
        hits <- Ref.make(0)
        key  <- watchKey
        routes  = IngressRoutes.counting(hits)
        guarded = Ingress.local(routes, key)
        response <- guarded(sameSite("/watch/open"))
        calls    <- hits.get
      yield assertTrue(response.status.code == 404, calls == 0)
    },
    test("a non-json mutation does not reach the handler") {
      for
        hits <- Ref.make(0)
        key  <- watchKey
        routes  = IngressRoutes.counting(hits)
        guarded = Ingress.local(routes, key)
        response <- guarded(
          Request
            .post("/sessions/run", Body.text("{}", MediaType.Json))
            .withHeader("Content-Type", "text/plain")
        )
        calls <- hits.get
      yield assertTrue(response.status.code == 415, calls == 0)
    },
  )

  private def approvedRequest(response: Response, request: Request): IO[Fault, Request] =
    ZIO
      .fromOption(
        response.body.text
          .flatMap(_.fromJson[Json.Obj].toOption)
          .flatMap(_.get("challenge"))
          .collect { case Json.Str(value) => value }
      )
      .orElseFail(Fault.MissingChallenge)
      .map(challenge =>
        request
          .withHeader(HttpStepUp.Header, Json.Obj("challenge" -> Json.Str(challenge), "assertion" -> Json.Obj()).toJson)
      )

  private def watchKey: IO[Fault, EventsKey] =
    ZIO.fromOption(EventsKey.from("watch-test-key")).orElseFail(Fault.MissingKey)

  private val Owner  = "watch-fixture-owner"
  private val Actor  = AccessJwt.viewer(Owner)
  private val viewer = ZLayer.succeed[WatchViewer](WatchViewer.Access(Actor))

  private def posted(path: String): Request =
    Request
      .post(path, Body.form(Form("workspace" -> "/allowed")))
      .withHeader("Content-Type", "application/x-www-form-urlencoded")

  private def sameSite(path: String, fields: (String, String)*): Request =
    posted(path)
      .withHeader(AccessActor.Header, Owner)
      .copy(body = Body.form(Form(fields*)))
      .withHeader("Host", "127.0.0.1:8081")
      .withHeader("Origin", "http://127.0.0.1:8081")
      .withHeader("Sec-Fetch-Site", "same-origin")
      .withHeader("Content-Type", "application/x-www-form-urlencoded")

end WatchHttpSpec

private object IngressRoutes:
  def counting(hits: Ref[Int]): Routes[Any, Nothing] =
    import PathDsl.*
    Routes(
      Method.POST / "sessions" / "run" -> Handler.fromFunctionZIO { _ =>
        hits.update(_ + 1).as(Response.text("ran"))
      }
    )
