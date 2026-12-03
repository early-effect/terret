package terret.app.watch

import heddle.client.{Client, ClientError}
import heddle.http.{Body, Form, Method, Request, Response, Status, Url}
import heddle.http.header.Headers
import heddle.mcp.approval.{ChallengeStore, WebAuthnVerifier}
import heddle.route.{Handler, PathDsl, Routes}
import terret.app.{AccessActor, AccessError, AccessGate, AccessJwt, AuthLog, GithubWatchAuth, Ingress, WatchOrigin}
import terret.mcp.EventsKey
import zio.{Config, IO, Ref, Scope, ZIO, ZLayer}
import zio.test.*

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest

object GithubWatchAuthSpec extends ZIOSpecDefault:
  private val Origin      = "http://localhost:8081"
  private val AccessToken = "verified-access-owner"
  private val McpKey      = "github-test-mcp-key"
  private val Access      = ZLayer.succeed[AccessGate](new AccessGate:
    def allow(headers: Headers): IO[AccessError, Unit] =
      ZIO.fail(AccessError.Rejected).unless(headers.get(AccessActor.Header).contains(AccessToken)).unit)

  private enum Fault:
    case Fixture

  def spec = suite("watch provider composition")(
    test("zero providers deny watch and its assets while MCP still requires its key") {
      val check =
        for
          csrf <- CsrfTokens.make
          key  <- ZIO.fromOption(EventsKey.from(McpKey)).orElseFail(Fault.Fixture)
          routes = Ingress.tunnel(mcp, watch, WatchRoutes.assets, key, WatchAuth(false, None, csrf, Set.empty))
          found <- ZIO.foreach(List("/watch", "/watch/login", "/watch.js", "/watch.css"))(path =>
            routes(Request.get(path))
          )
          denied <- routes(Request.get("/mcp").withHeader(AccessActor.Header, AccessToken))
          listed <- routes(Request.get("/mcp").withHeader(EventsKey.Header, McpKey))
        yield assertTrue(
          found.forall(_.status == Status.Unauthorized),
          denied.status == Status.Unauthorized,
          listed.body.text.contains("mcp"),
        )
      check.provide(Access, AuthLog.live, ChallengeStore.memory, WebAuthnVerifier.notConfigured)
    },
    test("GitHub requires browser-bound single-use state and PKCE, verifies the owner, and works alongside Access") {
      val check =
        for
          csrf     <- CsrfTokens.make
          origin   <- ZIO.fromEither(WatchOrigin.from(Origin))
          requests <- Ref.make(Vector.empty[Request])
          provider <- GithubLogin.make(
            GithubWatchAuth("client", Config.Secret("secret"), "owner"),
            origin,
            stub(requests),
          )
          sessions <- WatchSessions.make
          login = new BrowserLogin(origin, sessions, None, Some(provider), None)
          key <- ZIO.fromOption(EventsKey.from(McpKey)).orElseFail(Fault.Fixture)
          routes = Ingress.tunnel(mcp, watch, WatchRoutes.assets, key, WatchAuth(true, Some(login), csrf, Set.empty))
          page      <- routes(read("/watch/login"))
          loginCsrf <- cookie(page, WatchCookie.Login)
          start = Request
            .post("/watch/github/start", Body.form(Form("csrf" -> loginCsrf)))
            .withHeader("Host", "localhost:8081")
            .withHeader("Origin", Origin)
            .withHeader("Sec-Fetch-Site", "same-origin")
            .withHeader("Content-Type", "application/x-www-form-urlencoded")
            .addCookie(WatchCookie.Login, loginCsrf)
          started <- routes(start)
          target <- ZIO.fromOption(started.header("Location").flatMap(Url.decode(_).toOption)).orElseFail(Fault.Fixture)
          state  <- ZIO.fromOption(target.query.get("state")).orElseFail(Fault.Fixture)
          browser <- cookie(started, WatchCookie.Github)
          callback = (value: String, code: String, nonce: String) =>
            read(s"/watch/github/callback?state=$value&code=$code")
              .addCookie(WatchCookie.Github, nonce)
          wrongState   <- routes(callback("A" * 43, "owner", browser))
          wrongBrowser <- routes(callback(state, "owner", "B" * 43))
          duplicate    <- routes(
            read(s"/watch/github/callback?state=$state&state=$state&code=owner").addCookie(WatchCookie.Github, browser)
          )
          before    <- requests.get
          accepted  <- routes(callback(state, "owner", browser))
          session   <- cookie(accepted, WatchCookie.Session)
          replay    <- routes(callback(state, "owner", browser))
          forbidden <- routes(start).flatMap { response =>
            val fresh = response.header("Location").flatMap(Url.decode(_).toOption).flatMap(_.query.get("state"))
            ZIO
              .fromOption(fresh)
              .orElseFail(Fault.Fixture)
              .zipWith(cookie(response, WatchCookie.Github))((_, _))
              .flatMap((s, b) => routes(callback(s, "other", b)))
          }
          expired <- routes(start).flatMap { response =>
            val fresh = response.header("Location").flatMap(Url.decode(_).toOption).flatMap(_.query.get("state"))
            ZIO
              .fromOption(fresh)
              .orElseFail(Fault.Fixture)
              .zipWith(cookie(response, WatchCookie.Github))((_, _))
              .flatMap((s, b) => TestClock.adjust(GithubLogin.Lifetime) *> routes(callback(s, "owner", b)))
          }
          sent <- requests.get
          form <- ZIO.fromOption(sent.headOption).orElseFail(Fault.Fixture).flatMap(_.body.asForm)
          pkce = form
            .get("code_verifier")
            .map(v => WatchSecrets.encode(MessageDigest.getInstance("SHA-256").digest(v.getBytes(UTF_8))))
          byGithub   <- routes(read("/watch").addCookie(WatchCookie.Session, session))
          byAccess   <- routes(read("/watch").withHeader(AccessActor.Header, AccessToken))
          neither    <- routes(read("/watch"))
          mcpDenied  <- routes(read("/mcp").addCookie(WatchCookie.Session, session))
          mcpAllowed <- routes(read("/mcp").withHeader(EventsKey.Header, McpKey))
        yield assertTrue(
          page.body.text.exists(body => body.contains("Sign in with GitHub") && body.contains("Cloudflare Access")),
          started.status == Status.SeeOther,
          target.query.get("redirect_uri").contains(origin.callback),
          target.query.get("code_challenge_method").contains("S256"),
        ) && assertTrue(
          target.query.get("code_challenge") == pkce,
          form.get("client_secret").contains("secret"),
          form.get("client_id").contains("client"),
          wrongState.status == Status.Unauthorized,
        ) && assertTrue(
          wrongBrowser.status == Status.Unauthorized,
          duplicate.status == Status.Unauthorized,
          before.isEmpty,
          accepted.status == Status.Ok,
        ) && assertTrue(
          accepted.body.text.exists(_.contains("Open watch")),
          accepted.headers
            .getAll("Set-Cookie")
            .exists(line =>
              line.startsWith(WatchCookie.Session) &&
                line.contains("HttpOnly; SameSite=Strict") && !line.contains("Secure")
            ),
          replay.status == Status.Unauthorized,
          forbidden.body.text == replay.body.text,
        ) && assertTrue(
          expired.body.text == replay.body.text,
          sent.size == 4,
          sent.lift(1).flatMap(_.header("Authorization")).contains("Bearer owner"),
          byGithub.body.text.contains("github:owner"),
        ) && assertTrue(
          byAccess.body.text.contains(AccessJwt.viewer(AccessToken)),
          neither.header("Location").contains("/watch/login"),
          mcpDenied.status == Status.Unauthorized,
          mcpAllowed.body.text.contains("mcp"),
        )
      check.provide(Access, AuthLog.live, ChallengeStore.memory, WebAuthnVerifier.notConfigured)
    },
  )

  private def stub(seen: Ref[Vector[Request]]): Client = new Client:
    def batched(request: Request): IO[ClientError, Response] = seen.update(_ :+ request) *> {
      if request.method == Method.POST then
        request.body.asForm.fold(
          _ => Response.badRequest("expected form"),
          form =>
            form
              .get("code")
              .fold(Response.badRequest("expected code"))(code => Response.json(s"""{"access_token":"$code"}""")),
        )
      else
        request.header("Authorization") match
          case Some("Bearer owner") => ZIO.succeed(Response.json("""{"login":"OWNER"}"""))
          case Some("Bearer other") => ZIO.succeed(Response.json("""{"login":"stranger"}"""))
          case _                    => ZIO.succeed(Response(Status.Unauthorized))
    }

    def streaming(request: Request): ZIO[Scope, ClientError, Response] = batched(request)

  private def read(path: String): Request = Request.get(path).withHeader("Host", "localhost:8081")

  private def cookie(response: Response, name: String): IO[Fault, String] =
    ZIO.fromOption(response.headers.setCookies.find(_.name == name).map(_.value)).orElseFail(Fault.Fixture)

  private def watch: Routes[WatchViewer, Nothing] =
    import PathDsl.*
    Routes(
      Method.GET / "watch" -> Handler.fromFunctionZIO(_ => ZIO.serviceWith[WatchViewer](who => Response.text(who.id)))
    )

  private def mcp: Routes[Any, Nothing] =
    import PathDsl.*
    Routes(Method.GET / "mcp" -> Handler.succeed(Response.text("mcp")))
end GithubWatchAuthSpec
