package terret.app

import heddle.http.{Request, Response, Status}
import heddle.mcp.approval.StepUp
import heddle.route.{Handler, Routes}
import terret.app.watch.{WatchAuth, WatchSecurity, WatchViewer}
import terret.mcp.EventsKey
import zio.ZIO

object Ingress:
  def local[R](routes: Routes[R, Response], key: EventsKey): Routes[R, Nothing] =
    gate(routes, key, hsts = false) { request =>
      if WatchSecurity.watch(request) then ZIO.succeed(Response(Status.NotFound))
      else routes(request).merge
    }

  private[app] def tunnel[R](
      routes: Routes[R, Response],
      watch: Routes[R & WatchViewer, Response],
      assets: Routes[Any, Nothing],
      key: EventsKey,
      auth: WatchAuth,
  ): Routes[R & AccessGate & AuthLog & StepUp.Env, Nothing] =
    gate[R & AccessGate & AuthLog & StepUp.Env](routes, key, auth.hsts) { request =>
      if WatchSecurity.watch(request) then auth.serve(request, watch, assets)
      else
        auth.access(request).flatMap {
          case None    => ZIO.succeed(WatchSecurity.denied)
          case Some(_) => routes(request).merge
        }
    }

  private def gate[R](routes: Routes[R, Response], key: EventsKey, hsts: Boolean)(
      other: Request => ZIO[R, Nothing, Response]
  ): Routes[R, Nothing] =
    Routes.fromHandler {
      Handler.fromFunctionZIO { request =>
        val response = WatchSecurity.screen(request) match
          case Some(refused)                      => ZIO.succeed(refused)
          case None if WatchSecurity.mcp(request) =>
            if request.header(EventsKey.Header).exists(key.accepts) then routes(request).merge
            else ZIO.succeed(WatchSecurity.denied)
          case None if WatchSecurity.proxy(request) => routes(request).merge
          case None                                 => other(request)
        response.map { value =>
          val marked = if WatchSecurity.watch(request) then value.withHeader("Cache-Control", "no-store") else value
          WatchSecurity.seal(marked, hsts)
        }
      }
    }
end Ingress
