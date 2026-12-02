package terret.app.watch

import heddle.client.{Client, ClientError}
import heddle.http.{Body, Form, Method, Request, Response}
import heddle.oauth.client.{AuthzRequest, OAuthClient, OAuthEndpoints, Pkce, Registration}
import terret.app.{GithubWatchAuth, WatchOrigin}
import zio.{Clock, IO, Ref, Scope, UIO, ZIO, durationInt}
import zio.json.*

private[watch] enum GithubLoginError:
  case State, Capacity, Provider, Owner

private[app] final class GithubLogin private (
    config: GithubWatchAuth,
    origin: WatchOrigin,
    oauth: OAuthClient,
    pending: Ref[Map[String, GithubLogin.Pending]],
):
  import GithubLogin.*

  private[watch] def start: IO[GithubLoginError, (String, String)] =
    for
      now     <- Clock.currentTime(java.util.concurrent.TimeUnit.SECONDS)
      state   <- WatchSecrets.token
      browser <- WatchSecrets.token
      pkce    <- OAuthClient.pkce
      added   <- pending.modify { current =>
        val live = current.filter((_, flow) => flow.expires > now)
        if live.size >= 256 then (false, live)
        else (true, live.updated(state, Pending(browser, pkce, now + Lifetime.toSeconds)))
      }
      _   <- ZIO.fail(GithubLoginError.Capacity).unless(added)
      url <- oauth.authorizationUrl(AuthzRequest(origin.callback, Set.empty, state), pkce)
    yield (url, browser)

  private[watch] def finish(state: String, browser: String, code: String): IO[GithubLoginError, String] =
    for
      now  <- Clock.currentTime(java.util.concurrent.TimeUnit.SECONDS)
      flow <- pending
        .modify { current =>
          current.get(state) match
            case Some(row) if row.expires <= now                      => (None, current - state)
            case Some(row) if WatchSecrets.same(row.browser, browser) => (Some(row), current - state)
            case _                                                    => (None, current)
        }
        .someOrFail(GithubLoginError.State)
      token <- oauth.exchange(code, origin.callback, flow.pkce).mapError(_ => GithubLoginError.Provider)
      raw   <- oauth.userInfo(token.accessToken).mapError(_ => GithubLoginError.Provider)
      user  <- ZIO.fromEither(raw.fromJson[GithubUser]).mapError(_ => GithubLoginError.Provider)
      _     <- ZIO.fail(GithubLoginError.Owner).unless(user.login.equalsIgnoreCase(config.owner))
    yield s"github:${config.owner}"
end GithubLogin

private[app] object GithubLogin:
  private[watch] val Lifetime = 5.minutes
  private val Endpoints       = OAuthEndpoints(
    "https://github.com/login/oauth/authorize",
    "https://github.com/login/oauth/access_token",
    Some("https://api.github.com/user"),
  )

  private final case class Pending(browser: String, pkce: Pkce, expires: Long)
  private final case class GithubUser(login: String) derives JsonDecoder

  def make(config: GithubWatchAuth, origin: WatchOrigin, http: Client): UIO[GithubLogin] =
    val client = OAuthClient(GithubHttp(http, config), Registration(config.clientId), Endpoints)
    Ref.make(Map.empty[String, Pending]).map(GithubLogin(config, origin, client, _))

  private final class GithubHttp(http: Client, config: GithubWatchAuth) extends Client:
    // GitHub takes the client secret as a form field and defaults to a form-encoded token response.
    def batched(request: Request): IO[ClientError, Response] =
      val json = request.withHeader("Accept", "application/json").withHeader("User-Agent", "terret-watch")
      if json.method == Method.POST then
        json.body.asForm.foldZIO(
          _ => ZIO.succeed(Response.badRequest("invalid OAuth request")),
          form =>
            http.batched(
              json.copy(body =
                Body.form(Form((form.fields :+ ("client_secret" -> config.clientSecret.value.mkString))*))
              )
            ),
        )
      else http.batched(json)

    def streaming(request: Request): ZIO[Scope, ClientError, Response] = batched(request)
  end GithubHttp
end GithubLogin
