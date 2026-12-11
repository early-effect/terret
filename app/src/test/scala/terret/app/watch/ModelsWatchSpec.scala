package terret.app.watch

import heddle.http.{Body, Form, Request, Response}
import heddle.route.Routes
import heddle.mcp.approval.{ChallengeStore, WebAuthnFault, WebAuthnVerifier}
import heddle.oauth.passkey.{PasskeyPolicy, UserVerification}
import terret.Terret
import terret.app.AuthLog
import terret.catalog.AliasCatalog
import terret.config.TerretConfig
import terret.hooks.Hooks
import terret.mcp.HttpStepUp
import terret.memory.{InMemory, Script}
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, IO, Scope, ZIO, ZLayer}

import java.nio.file.{Files, Path}

object ModelsWatchSpec extends ZIOSpecDefault:
  private val Viewer = "models-editor"
  private val secret = "sk-terret-watch-secret"
  private val policy = PasskeyPolicy("localhost", Set("http://127.0.0.1:8081"), UserVerification.Required)

  def spec = suite("models watch")(
    test("the form saves and deletes an alias, and the page shows picker names without the secret") {
      ZIO.scoped {
        for
          aliases <- opened
          csrf    <- CsrfTokens.make
          token   <- csrf.issue(Viewer)
          routes  <- wired(aliases, csrf)
          before  <- body(routes, Request.get("/watch?view=models"))
          saved   <- bodyResponse(routes, post("/watch/models", token, fields*))
          after   <- body(routes, Request.get("/watch?view=models"))
          deleted <- bodyResponse(routes, post("/watch/models/delete", token, "alias" -> "sol"))
          gone    <- body(routes, Request.get("/watch?view=models"))
        yield assertTrue(
          before.contains("data-source-choice=\"xai\""),
          before.contains("a key is missing"),
          before.contains("data-models=\"catalog\""),
          !before.contains(secret),
          !before.contains("drive/run/sol"),
          saved.status.code == 303,
          after.contains("drive/sol"),
          after.contains("drive/run/sol"),
          after.contains("key saved"),
          !after.contains(secret),
          deleted.status.code == 303,
          !gone.contains("drive/run/sol"),
        )
      }
    },
    test("a saved alias is not offered or accepted as a session model") {
      ZIO.scoped {
        for
          aliases <- opened
          csrf    <- CsrfTokens.make
          token   <- csrf.issue(Viewer)
          space   <- ZIO.fromEither(Workspace.from("/work")).orElseFail("workspace")
          memory  <- InMemory.make(Script.echo)
          terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
          streams <- WatchStreams.make
          steer   <- Steer.make(terret, Chunk(space))
          routes = WatchRoutes.routes(terret, streams, steer, csrf, aliases = aliases)
          _       <- bodyResponse(routes, post("/watch/models", token, fields*))
          page    <- body(routes, Request.get("/watch"))
          alias   <- body(routes, post("/watch/open", token, "workspace" -> "/work", "model" -> "sol"))
          missing <- body(routes, post("/watch/open", token, "workspace" -> "/work", "model" -> "missing"))
        yield assertTrue(
          !page.contains("data-combo-option=\"sol\""),
          alias.contains("sol is a saved alias"),
          alias.contains("harness model key"),
          missing.contains("missing is not a model key this harness opens"),
          !missing.contains("saved alias"),
        )
      }
    },
    test("a passkey wrapper does not challenge the models form") {
      ZIO.scoped {
        for
          aliases <- opened
          csrf    <- CsrfTokens.make
          token   <- csrf.issue(Viewer)
          page    <- wired(aliases, csrf)
          routes = HttpStepUp.watch(page, policy)
          saved <- routes(post("/watch/models", token, fields*)).provide(env)
        yield assertTrue(saved.status.code == 303, saved.body.text.forall(!_.contains("challenge")))
      }
    },
  )

  private val fields = Seq(
    "alias"    -> "sol",
    "baseUrl"  -> "http://127.0.0.1:9/v1",
    "upstream" -> "gpt-6.2-sol",
    "auth"     -> "secret",
    "authName" -> "openai",
    "secret"   -> secret,
    "worker"   -> "",
  )

  private def opened: ZIO[Scope, String, AliasCatalog] =
    scratch.flatMap(dir => AliasCatalog.files(dir).mapError(_.toString))

  private def wired(
      aliases: AliasCatalog,
      csrf: CsrfTokens,
  ): ZIO[Scope, String, Routes[AuthLog & WatchViewer, Nothing]] =
    for
      memory  <- InMemory.make(Script.echo)
      terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
      streams <- WatchStreams.make
      steer   <- Steer.make(terret, zio.Chunk.empty)
    yield WatchRoutes.routes(terret, streams, steer, csrf, aliases = aliases)

  private def body(routes: Routes[AuthLog & WatchViewer, Nothing], request: Request): ZIO[Any, Nothing, String] =
    bodyResponse(routes, request).map(_.body.text.getOrElse(""))

  private def bodyResponse(
      routes: Routes[AuthLog & WatchViewer, Nothing],
      request: Request,
  ): ZIO[Any, Nothing, Response] =
    routes(request).provide(AuthLog.live, viewer)

  private def post(path: String, token: String, fields: (String, String)*): Request =
    Request
      .post(path, Body.form(Form((Seq("csrf" -> token) ++ fields)*)))
      .withHeader("Host", "127.0.0.1:8081")
      .withHeader("Origin", "http://127.0.0.1:8081")
      .withHeader("Sec-Fetch-Site", "same-origin")
      .withHeader("Content-Type", "application/x-www-form-urlencoded")

  private val viewer = ZLayer.succeed[WatchViewer](WatchViewer.Access(Viewer))

  private val env =
    AuthLog.live ++
      viewer ++
      ChallengeStore.memory ++
      ZLayer.succeed(new WebAuthnVerifier:
        def verify(challenge: String, assertion: Json): IO[WebAuthnFault, Unit] =
          ZIO.when(challenge.isEmpty && assertion == Json.Null)(ZIO.unit).unit)

  private def scratch: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(
      ZIO.attempt {
        val root = Path.of("target").toAbsolutePath
        Files.createDirectories(root)
        Files.createTempDirectory(root, "models-watch")
      }.orDie
    )(dir => ZIO.attempt(remove(dir)).ignore)

  private def remove(dir: Path): Unit =
    if Files.isDirectory(dir) then
      val children = Files.list(dir)
      try children.forEach(child => remove(child))
      finally children.close()
    Files.deleteIfExists(dir)
    ()
end ModelsWatchSpec
