package terret.app.watch

import heddle.http.{Body, Form, Method, Request, Response, Status}
import heddle.mcp.approval.StepUp
import heddle.oauth.passkey.UserVerification
import terret.app.WatchOrigin
import zio.{UIO, ZIO}
import zio.json.*
import zio.json.ast.Json

private[app] final class BrowserLogin(
    origin: WatchOrigin,
    val sessions: WatchSessions,
    native: Option[PasskeyLogin],
    github: Option[GithubLogin],
    bootstrap: Option[WatchBootstrap],
):
  import BrowserLogin.*

  def hsts: Boolean = origin.secure

  def site: String = origin.value

  def atOriginHost(request: Request): Boolean =
    request.headers.getAll("Host").toList match
      case host :: Nil => host.equalsIgnoreCase(origin.authority)
      case _           => false

  def owner(request: Request): UIO[Option[WatchViewer.Session]] =
    cookie(request, WatchCookie.Session).fold(ZIO.none)(raw => sessions.verify(raw).map(_.map(WatchViewer.Session(_))))

  def enrollmentViewer(request: Request): UIO[Option[WatchViewer.Bootstrap]] =
    bootstrap.fold(ZIO.none)(_.viewer(cookie(request, WatchCookie.Bootstrap)))

  def login(request: Request, csrf: CsrfTokens, access: Boolean): UIO[Response] =
    for
      browser <- cookie(request, WatchCookie.Login)
        .filter(WatchSecrets.randomToken)
        .fold(WatchSecrets.token)(ZIO.succeed(_))
      state        <- native.fold(ZIO.succeed(EnrollmentState.Disabled))(_.enrollment.state)
      canBootstrap <- bootstrap.fold(ZIO.succeed(false))(_.available)
      setup        <- enrollmentViewer(request)
      enroll       <- ZIO.foreach(setup)(viewer => csrf.issue(viewer.id))
      response     <- WatchLoginPage.login(
        browser,
        WatchLoginPage.Choices(
          state == EnrollmentState.Enrolled,
          github.nonEmpty,
          access,
          canBootstrap,
          enroll,
        ),
      )
    yield set(response, WatchCookie.Login, browser, LoginAge)

  def action(request: Request, csrf: CsrfTokens): Option[ZIO[StepUp.Env, Nothing, Response]] =
    (request.method, request.path.segments.toList) match
      case (Method.POST, "watch" :: "login" :: "begin" :: Nil) =>
        Some(
          native.fold(ZIO.succeed(denied))(passkey =>
            form(request) { (browser, _) =>
              passkey
                .begin(browser)
                .fold(
                  _ => denied,
                  issued =>
                    json(
                      Status.Ok,
                      Json.Obj(
                        "challenge"        -> Json.Str(issued.challenge),
                        "expiresAt"        -> Json.Num(issued.expiresAt),
                        "rpId"             -> Json.Str(passkey.enrollment.policy.rpId),
                        "userVerification" -> Json.Str(passkey.enrollment.policy.userVerification match
                          case UserVerification.Required  => "required"
                          case UserVerification.Preferred => "preferred"),
                      ),
                    ),
                )
            }
          )
        )
      case (Method.POST, "watch" :: "login" :: "complete" :: Nil) =>
        Some(
          native.fold[ZIO[StepUp.Env, Nothing, Response]](ZIO.succeed(denied))(passkey =>
            form(request) { (browser, data) =>
              val parsed = for
                raw     <- field(data, "assertion", 16384)
                message <- raw.fromJson[LoginAssertion].toOption
                if message.challenge.length == 36
              yield message
              parsed.fold[ZIO[StepUp.Env, Nothing, Response]](ZIO.succeed(denied))(message =>
                passkey
                  .complete(browser, message.challenge, message.assertion)
                  .foldZIO(
                    _ => ZIO.succeed(denied),
                    _ => signedIn("passkey", ZIO.succeed(json(Status.Ok, Json.Obj("location" -> Json.Str("/watch"))))),
                  )
              )
            }
          )
        )
      case (Method.POST, "watch" :: "bootstrap" :: Nil) =>
        Some(
          bootstrap.fold(ZIO.succeed(denied))(setup =>
            form(request) { (_, data) =>
              field(data, "code", 43).fold(ZIO.none)(setup.exchange).map {
                case None        => denied
                case Some(token) =>
                  set(
                    Response.redirect(LoginPath, Status.SeeOther),
                    WatchCookie.Bootstrap,
                    token,
                    WatchBootstrap.Lifetime.toSeconds,
                  )
              }
            }
          )
        )
      case (Method.POST, "watch" :: "github" :: "start" :: Nil) =>
        Some(
          github.fold(ZIO.succeed(denied))(provider =>
            form(request) { (_, _) =>
              provider.start.fold(
                _ => denied,
                (url, browser) =>
                  set(
                    Response.redirect(url, Status.SeeOther),
                    WatchCookie.Github,
                    browser,
                    GithubLogin.Lifetime.toSeconds,
                  ),
              )
            }
          )
        )
      case (Method.GET, "watch" :: "github" :: "callback" :: Nil) =>
        Some(github.fold(ZIO.succeed(denied))(callback(_, request)))
      case (Method.POST, "watch" :: "logout" :: Nil) =>
        Some(logout(request, csrf))
      case _ => None

  private def callback(provider: GithubLogin, request: Request): UIO[Response] =
    val params = for
      browser <- cookie(request, WatchCookie.Github).filter(WatchSecrets.randomToken)
      state   <- single(request.query.getAll("state").toList, 43).filter(WatchSecrets.randomToken)
      code    <- single(request.query.getAll("code").toList, 2048)
      if request.query.getAll("error").isEmpty
    yield (state, browser, code)
    params.fold(ZIO.succeed(denied)) { (state, browser, code) =>
      provider
        .finish(state, browser, code)
        .foldZIO(_ => ZIO.succeed(denied), id => signedIn(id, WatchLoginPage.signedIn))
        .map(response => set(response, WatchCookie.Github, "", 0).withHeader("Referrer-Policy", "no-referrer"))
    }

  private def logout(request: Request, csrf: CsrfTokens): UIO[Response] =
    if !originPost(request) then ZIO.succeed(WatchSecurity.forbidden)
    else
      owner(request).flatMap {
        case None         => ZIO.succeed(denied)
        case Some(viewer) =>
          request.body.asForm.option.flatMap { fields =>
            csrf.accept(viewer.id, fields.flatMap(WatchRoutes.tokenOf(request, _))).flatMap {
              case false => ZIO.succeed(denied)
              case true  =>
                sessions
                  .revoke(viewer.active)
                  .as(set(Response.redirect(LoginPath, Status.SeeOther), WatchCookie.Session, "", 0))
            }
          }
      }

  private def signedIn(id: String, success: UIO[Response]): UIO[Response] =
    sessions.issue(id).option.flatMap {
      case Some(Some((token, _))) =>
        success.map(response =>
          set(set(response, WatchCookie.Session, token, WatchSessions.Lifetime.toSeconds), WatchCookie.Bootstrap, "", 0)
        )
      case _ => ZIO.succeed(WatchSecurity.notice("sign-in unavailable", Status.ServiceUnavailable))
    }

  private def form[R](
      request: Request
  )(submit: (String, Form) => ZIO[R, Nothing, Response]): ZIO[R, Nothing, Response] =
    if !originPost(request) then ZIO.succeed(WatchSecurity.forbidden)
    else
      request.body.asForm.option.flatMap { data =>
        val accepted = for
          form      <- data
          browser   <- cookie(request, WatchCookie.Login).filter(WatchSecrets.randomToken)
          presented <- field(form, "csrf", 43)
          if WatchSecrets.same(browser, presented)
        yield (browser, form)
        accepted.fold(ZIO.succeed(denied))((browser, form) => submit(browser, form))
      }

  private def originPost(request: Request): Boolean =
    request.headers.getAll("Origin").toList == List(origin.value)

  private def cookie(request: Request, name: String): Option[String] = WatchCookie.read(request, name, origin.secure)
  private def set(response: Response, name: String, value: String, seconds: Long): Response =
    WatchCookie.set(response, name, value, seconds, origin.secure)
end BrowserLogin

private[watch] object BrowserLogin:
  val LoginPath        = "/watch/login"
  private val LoginAge = 900L
  private final case class LoginAssertion(challenge: String, assertion: Json.Obj) derives JsonDecoder
  private def field(form: Form, name: String, max: Int): Option[String] = single(form.getAll(name).toList, max)
  private def single(values: List[String], max: Int): Option[String]    = values match
    case value :: Nil if value.nonEmpty && value.length <= max => Some(value)
    case _                                                     => None

  private def denied: Response = json(Status.Unauthorized, Json.Obj("error" -> Json.Str("access_denied")))
  private def json(status: Status, value: Json.Obj): Response = Response(status).withBody(Body.json(value.toJson))
end BrowserLogin
