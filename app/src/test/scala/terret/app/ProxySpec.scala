package terret.app

import heddle.client.{Authority, Client, ClientError}
import heddle.http.{Body, Method, Request, Response, Status}
import heddle.mcp.approval.{ChallengeStore, WebAuthnVerifier}
import heddle.route.Routes
import terret.app.watch.{CsrfTokens, WatchAuth}
import terret.catalog.{
  Alias,
  AliasCatalog,
  AliasRow,
  AuthProvider,
  AuthProviderName,
  BaseUrl,
  BearerMint,
  CatalogFault,
  ContextStrategy,
  CredentialName,
  HelperCommand,
  MintFault,
  Provider,
  Secret,
  SecretReject,
  StrategyName,
  ThinkerAuth,
  UpstreamModel,
  Worker,
}
import terret.mcp.EventsKey
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, IO, Ref, Scope, ZIO, ZLayer}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}

object ProxySpec extends ZIOSpecDefault:
  private val door     = "proxy-door-key"
  private val token    = "sk-upstream-token"
  private val upstream = "gpt-6.2-sol"
  private val reply    = """{"choices":[{"message":{"role":"assistant","content":"ok"}}]}"""

  private val row = AliasRow(
    Alias("sol"),
    Provider.OpenAi(BaseUrl("https://api.openai.com/v1")),
    UpstreamModel("gpt-6.2-sol"),
    ThinkerAuth.Secret(CredentialName("openai")),
    Worker.Unset,
    StrategyName.FailClosed,
  )

  def spec = suite("model proxy")(
    test("a plain alias forwards the client's tools and replaces the model") {
      ZIO.scoped {
        for
          dir    <- scratch
          seen   <- Ref.make(Option.empty[Request])
          routes <- proxy(dir, client(req => seen.set(Some(req)).as(Response.json(reply))), row, Some(token))
          sent   <- post(routes, chat("sol")).flatMap(text)
          called <- seen.get.someOrFail(Fault.Missing)
          body = called.body.text.flatMap(_.fromJson[Json.Obj].toOption)
        yield assertTrue(
          called.method == Method.POST,
          called.url.render == "https://api.openai.com/v1/chat/completions",
          called.header("Authorization").contains(s"Bearer $token"),
          !called.header("Authorization").exists(_.contains(door)),
          body.flatMap(_.get("model")).contains(Json.Str(upstream)),
          body.flatMap(_.get("tools")).isDefined,
          body.flatMap(_.get("messages")).isDefined,
          sent == reply,
        )
      }
    },
    test("an unknown name, a drive route, a missing credential, and a bad door key do not call upstream") {
      ZIO.scoped {
        for
          dir      <- scratch
          calls    <- Ref.make(0)
          routes   <- proxy(dir, client(_ => calls.update(_ + 1).as(Response.json(reply))), row, None)
          unknown  <- post(routes, chat("missing"))
          drive    <- post(routes, chat("drive/sol"))
          missing  <- post(routes, chat("sol"))
          rejected <- post(routes, chat("sol").withHeader("Authorization", "Bearer wrong-door-key"))
          count    <- calls.get
        yield assertTrue(
          count == 0,
          unknown.status == Status.NotFound,
          drive.status == Status.NotFound,
          drive.body.text.exists(_.contains("route_unavailable")),
          missing.status == Status.ServiceUnavailable,
          missing.body.text.exists(_.contains("credential openai")),
          rejected.status == Status.Unauthorized,
          !rejected.body.text.exists(_.contains("wrong-door-key")),
        )
      }
    },
    test("an upstream window error is returned unchanged and a connection failure is a gateway error") {
      ZIO.scoped {
        for
          dir <- scratch
          window = """{"error":{"message":"context_length_exceeded"}}"""
          routes <- proxy(dir, client(_ => ZIO.succeed(Response.json(window, Status.BadRequest))), row, Some(token))
          passed <- post(routes, chat("sol")).flatMap(text)
          down   <- proxy(
            dir,
            client(_ => ZIO.fail(ClientError.ConnectTimeout(Authority("api.openai.com", 443)))),
            row,
            Some(token),
          ).flatMap(failed => post(failed, chat("sol")))
        yield assertTrue(
          passed == window,
          down.status == Status.BadGateway,
        )
      }
    },
    test("a local model with no auth sends the body and no upstream bearer") {
      val local = row.copy(
        alias = Alias("qwen"),
        provider = Provider.OpenAi(BaseUrl("http://127.0.0.1:11434/v1")),
        upstream = UpstreamModel("unsloth"),
        auth = ThinkerAuth.None,
      )
      ZIO.scoped {
        for
          dir    <- scratch
          seen   <- Ref.make(Option.empty[Request])
          routes <- proxy(dir, client(req => seen.set(Some(req)).as(Response.json(reply))), local, None)
          _      <- post(routes, chat("qwen"))
          called <- seen.get.someOrFail(Fault.Missing)
        yield assertTrue(
          called.url.render == "http://127.0.0.1:11434/v1/chat/completions",
          called.header("Authorization").isEmpty,
          called.body.text.exists(_.contains(""""model":"unsloth"""")),
        )
      }
    },
    test("a 401 from a provider auth mints again with refresh") {
      ZIO.scoped {
        for
          dir       <- scratch
          refreshes <- Ref.make(Chunk.empty[Boolean])
          mint      <- refreshing(refreshes)
          catalog   <- AliasCatalog.files(dir)
          _         <- catalog.upsertProvider(
            AuthProvider(
              AuthProviderName("bedrock-sso"),
              HelperCommand("/opt/terret/bin/token-helper"),
              Chunk.empty,
              None,
              5,
            )
          )
          bedrock = row.copy(auth = ThinkerAuth.Provider(AuthProviderName("bedrock-sso")))
          _    <- catalog.upsert(bedrock)
          key  <- ZIO.fromEither(EventsKey.from(door).toRight(Fault.Key))
          seen <- Ref.make(Chunk.empty[String])
          http = client { req =>
            val presented = req.header("Authorization").getOrElse("")
            seen.update(_ :+ presented) *> {
              if presented.contains("sk-refreshed-token") then ZIO.succeed(Response.json(reply))
              else ZIO.succeed(Response.json("""{"error":"expired"}""", Status.Unauthorized))
            }
          }
          routes = ProxyRoutes.routes(catalog, mint, http, ContextStrategy.failClosed, key)
          body  <- post(routes, chat("sol")).flatMap(text)
          flags <- refreshes.get
          auths <- seen.get
        yield assertTrue(
          body == reply,
          flags == Chunk(false, true),
          auths == Chunk("Bearer sk-first-token", "Bearer sk-refreshed-token"),
        )
      }
    },
    test("the tunnel admits /v1 with the bearer and without an Access JWT") {
      val check =
        for
          dir    <- scratch
          csrf   <- CsrfTokens.make
          routes <- proxy(dir, client(_ => ZIO.dieMessage("unexpected upstream call")), row, Some(token))
          key    <- ZIO.fromEither(EventsKey.from(door).toRight(Fault.Key))
          tunnel = Ingress.tunnel(routes, Routes.empty, Routes.empty, key, WatchAuth(true, None, csrf, Set.empty))
          listed <- tunnel(Request.get("/v1/models").withHeader("Authorization", s"Bearer $door"))
          closed <- tunnel(Request.get("/v1/models"))
        yield assertTrue(
          listed.status == Status.Ok,
          listed.body.text.exists(_.contains(""""id":"sol"""")),
          listed.body.text.exists(_.contains(""""id":"drive/sol"""")),
          closed.status == Status.Unauthorized,
          !closed.body.text.exists(_.contains(door)),
        )
      check.provideSome[Scope](
        ZLayer.succeed[terret.app.AccessGate](new terret.app.AccessGate:
          def allow(headers: heddle.http.header.Headers): IO[terret.app.AccessError, Unit] =
            ZIO.fail(terret.app.AccessError.Rejected)),
        terret.app.AuthLog.live,
        ChallengeStore.memory,
        WebAuthnVerifier.notConfigured,
      )
    },
  )

  private enum Fault:
    case Missing, Key

  private def post(routes: Routes[Any, Nothing], request: Request): ZIO[Any, Nothing, Response] =
    routes(request)

  private def text(response: Response): ZIO[Any, Throwable, String] =
    response.body.collect.map(bytes => new String(bytes.toArray, UTF_8))

  private def chat(model: String): Request =
    Request
      .post(
        "/v1/chat/completions",
        Body.json(
          s"""{"model":"$model","messages":[{"role":"user","content":"hi"}],"tools":[{"type":"function","name":"read"}]}"""
        ),
      )
      .withHeader("Authorization", s"Bearer $door")

  private def proxy(
      dir: Path,
      http: Client,
      alias: AliasRow,
      saved: Option[String],
  ): ZIO[Any, Fault | CatalogFault | SecretReject, Routes[Any, Nothing]] =
    for
      catalog <- AliasCatalog.files(dir)
      _       <- catalog.upsert(alias)
      _       <- ZIO.foreachDiscard(saved) { raw =>
        ZIO.fromEither(Secret.from(raw)).flatMap(secret => catalog.writeCredential(CredentialName("openai"), secret))
      }
      mint <- BearerMint.live(catalog)
      key  <- ZIO.fromEither(EventsKey.from(door).toRight(Fault.Key))
    yield ProxyRoutes.routes(catalog, mint, http, ContextStrategy.failClosed, key)

  private def client(send: Request => IO[ClientError, Response]): Client = new:
    def batched(req: Request): IO[ClientError, Response]           = send(req)
    def streaming(req: Request): ZIO[Scope, ClientError, Response] = send(req)

  private def refreshing(seen: Ref[Chunk[Boolean]]): IO[SecretReject, BearerMint] =
    for
      first <- ZIO.fromEither(Secret.from("sk-first-token"))
      again <- ZIO.fromEither(Secret.from("sk-refreshed-token"))
    yield new BearerMint:
      def bearer(auth: ThinkerAuth, refresh: Boolean): IO[MintFault, Option[Secret]] =
        seen.update(_ :+ refresh).as(Some(if refresh then again else first))

  private def scratch: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(
      ZIO.attempt {
        val root = Path.of("target").toAbsolutePath
        Files.createDirectories(root)
        Files.createTempDirectory(root, "proxy")
      }.orDie
    )(dir => ZIO.attempt(remove(dir)).ignore)

  private def remove(dir: Path): Unit =
    if Files.isDirectory(dir) then
      val children = Files.list(dir)
      try children.forEach(child => remove(child))
      finally children.close()
    Files.deleteIfExists(dir)
    ()
end ProxySpec
