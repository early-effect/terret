package terret.app.watch

import heddle.http.{Method, Request, Response, Status}
import heddle.mcp.approval.StepUp
import heddle.route.Routes
import terret.app.{AccessActor, AccessGate, AuthLog, AuthReason}
import terret.mcp.HttpStepUp
import zio.ZIO

private[app] final class WatchAuth private (
    cloudflare: Boolean,
    browser: Option[BrowserLogin],
    csrf: CsrfTokens,
    mutationOrigins: Set[String],
):
  def hsts: Boolean = browser.fold(cloudflare)(_.hsts)

  def access(request: Request): ZIO[AccessGate & AuthLog, Nothing, Option[WatchViewer.Access]] =
    if !cloudflare then ZIO.none
    else
      ZIO
        .serviceWithZIO[AccessGate](_.allow(request.headers))
        .foldZIO(
          error =>
            ZIO
              .serviceWithZIO[AuthLog](
                _.record(AuthReason.from(error), request.path.render, AccessActor.of(request.headers))
              )
              .as(None),
          _ => ZIO.succeed(AccessActor.of(request.headers).map(WatchViewer.Access(_))),
        )

  def serve[R](
      request: Request,
      routes: Routes[R & WatchViewer, Response],
      assets: Routes[Any, Nothing],
  ): ZIO[R & AccessGate & AuthLog & StepUp.Env, Nothing, Response] =
    def execute(who: WatchViewer): ZIO[R, Nothing, Response] =
      routes(request).merge.provideSomeEnvironment[R](_.add[WatchViewer](who))
    def run(who: WatchViewer): ZIO[R, Nothing, Response] =
      if request.method == Method.POST && !isEnrollment(request) &&
        !request.header("Origin").exists(mutationOrigins.contains)
      then ZIO.succeed(WatchSecurity.forbidden)
      else execute(who)
    def cloudflareOnly(
        next: WatchViewer.Access => ZIO[R, Nothing, Response]
    ): ZIO[R & AccessGate & AuthLog, Nothing, Response] =
      access(request).flatMap(_.fold(ZIO.succeed(WatchSecurity.denied))(next))
    def local: ZIO[R, Nothing, Response] =
      if presentedAccess(request) then ZIO.succeed(WatchSecurity.denied)
      else if request.method == Method.GET && request.path.render == BrowserLogin.LoginPath then ZIO.succeed(toWatch)
      else if isAsset(request) then assets(request)
      else if request.method == Method.POST && !httpLoopbackOrigin(request) then ZIO.succeed(WatchSecurity.forbidden)
      else execute(WatchViewer.Access(WatchAuth.Loopback))

    if HttpStepUp.localUi(request, siteOrigins) then local
    else
      browser.filter(_.atOriginHost(request)) match
        case None =>
          if request.method == Method.GET && request.path.render == BrowserLogin.LoginPath then
            cloudflareOnly(_ => ZIO.succeed(toWatch))
          else if isAsset(request) then cloudflareOnly(_ => assets(request))
          else cloudflareOnly(run)
        case Some(login) =>
          if isAsset(request) then assets(request)
          else if request.method == Method.GET && request.path.render == BrowserLogin.LoginPath then
            login.login(request, csrf, cloudflare)
          else
            login.action(request, csrf) match
              case Some(action) => action
              case None         =>
                val viewer = login.owner(request).flatMap {
                  case some @ Some(_) => ZIO.succeed(some)
                  case None           => access(request)
                }
                viewer.flatMap {
                  case Some(owner)                   => run(owner)
                  case None if isEnrollment(request) =>
                    login.enrollmentViewer(request).flatMap(_.fold(ZIO.succeed(WatchSecurity.denied))(run))
                  case None if request.method == Method.GET && request.path.render == "/watch" =>
                    ZIO.succeed(Response.redirect(BrowserLogin.LoginPath, Status.SeeOther))
                  case None => ZIO.succeed(WatchSecurity.denied)
                }
  end serve

  private def siteOrigins: Set[String] =
    browser.fold(mutationOrigins)(login => mutationOrigins + login.site)

  private def presentedAccess(request: Request): Boolean =
    request.headers.getAll(AccessActor.Header).exists(_.nonEmpty)

  /** The loopback page is `http` on this Host. The passkey origin set does not have to contain it. */
  private def httpLoopbackOrigin(request: Request): Boolean =
    (request.headers.getAll("Host").toList, request.headers.getAll("Origin").toList) match
      case (host :: Nil, origin :: Nil) => origin.equalsIgnoreCase(s"http://${host.trim}")
      case _                            => false

  private def isAsset(request: Request): Boolean =
    request.method == Method.GET && Set("/watch.js", "/watch.css").contains(request.path.render)

  private def isEnrollment(request: Request): Boolean =
    request.method == Method.POST && Set("/watch/passkeys/begin", "/watch/passkeys/complete").contains(
      request.path.render
    )

  private def toWatch: Response = Response.redirect("/watch", Status.SeeOther)
end WatchAuth

private[app] object WatchAuth:
  val Loopback = "loopback"

  def apply(
      cloudflare: Boolean,
      browser: Option[BrowserLogin],
      csrf: CsrfTokens,
      mutationOrigins: Set[String],
  ): WatchAuth =
    new WatchAuth(cloudflare, browser, csrf, mutationOrigins)
end WatchAuth
