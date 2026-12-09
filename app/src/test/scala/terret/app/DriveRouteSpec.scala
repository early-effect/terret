package terret.app

import heddle.client.{Client, ClientError}
import heddle.http.{Body, Request, Response, Status}
import terret.catalog.{
  Alias,
  AliasCatalog,
  AliasRow,
  BaseUrl,
  BearerMint,
  CatalogFault,
  ContextStrategy,
  CredentialName,
  Provider,
  Secret,
  SecretReject,
  StrategyName,
  ThinkerAuth,
  UpstreamModel,
  Worker,
}
import terret.mcp.EventsKey
import terret.model.ModelKey
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, IO, Ref, Scope, ZIO}

import java.nio.file.{Files, Path}

object DriveRouteSpec extends ZIOSpecDefault:
  private val door  = "proxy-door-key"
  private val token = "sk-upstream-token"

  private val row = AliasRow(
    Alias("sol"),
    Provider.OpenAi(BaseUrl("https://api.openai.com/v1")),
    UpstreamModel("gpt-6.2-sol"),
    ThinkerAuth.Secret(CredentialName("openai")),
    Worker.Unset,
    StrategyName.FailClosed,
  )

  def spec = suite("drive routes")(
    test("drive keeps the client's tools and adds the read-only jobs") {
      ZIO.scoped {
        for
          seen <- send(row, "drive/sol")
          body <- seen.get.someOrFail(Fault.Missing).map(requestBody)
        yield assertTrue(
          names(body) == Chunk("read", "find", "status", "export", "inspect"),
          !names(body).contains("open"),
          !names(body).contains("run"),
        )
      }
    },
    test("drive/run adds open and run, and an unset worker does not name a model") {
      ZIO.scoped {
        for
          seen <- send(row, "drive/run/sol")
          body <- seen.get.someOrFail(Fault.Missing).map(requestBody)
        yield assertTrue(
          names(body) == Chunk("read", "find", "status", "export", "inspect", "open", "run"),
          openModel(body).isEmpty,
          runText(body).exists(_.contains("session id")),
          runText(body).exists(_.contains("Chat Stop does not stop the turn")),
        )
      }
    },
    test("a selected worker is a const on open") {
      val selected = row.copy(worker = Worker.Selected(ModelKey("gpt-6.2-sol")))
      ZIO.scoped {
        for
          seen <- send(selected, "drive/run/sol")
          body <- seen.get.someOrFail(Fault.Missing).map(requestBody)
        yield assertTrue(openModel(body).contains("gpt-6.2-sol"))
      }
    },
    test("a tools value that is not an array is rejected") {
      ZIO.scoped {
        for
          dir    <- scratch
          calls  <- Ref.make(0)
          routes <- proxy(dir, client(_ => calls.update(_ + 1).as(Response.json("""{"ok":true}"""))), row)
          denied <- routes(chat("drive/sol", "{}"))
          count  <- calls.get
        yield assertTrue(count == 0, denied.status == Status.BadRequest)
      }
    },
  )

  private enum Fault:
    case Missing, Key

  private def send(
      alias: AliasRow,
      model: String,
  ): ZIO[Scope, Fault | CatalogFault | SecretReject, Ref[Option[Request]]] =
    for
      dir    <- scratch
      seen   <- Ref.make(Option.empty[Request])
      routes <- proxy(dir, client(req => seen.set(Some(req)).as(Response.json("""{"ok":true}"""))), alias)
      _      <- routes(chat(model, """[{"type":"function","name":"read"}]"""))
    yield seen

  private def proxy(
      dir: Path,
      http: Client,
      alias: AliasRow,
  ): ZIO[Any, Fault | CatalogFault | SecretReject, heddle.route.Routes[Any, Nothing]] =
    for
      catalog <- AliasCatalog.files(dir)
      _       <- catalog.upsert(alias)
      secret  <- ZIO.fromEither(Secret.from(token))
      _       <- catalog.writeCredential(CredentialName("openai"), secret)
      mint    <- BearerMint.live(catalog)
      key     <- ZIO.fromEither(EventsKey.from(door).toRight(Fault.Key))
    yield ProxyRoutes.routes(catalog, mint, http, ContextStrategy.failClosed, key)

  private def chat(model: String, tools: String): Request =
    Request
      .post(
        "/v1/chat/completions",
        Body.json(s"""{"model":"$model","messages":[{"role":"user","content":"hi"}],"tools":$tools}"""),
      )
      .withHeader("Authorization", s"Bearer $door")

  private def client(send: Request => IO[ClientError, Response]): Client = new:
    def batched(req: Request): IO[ClientError, Response]           = send(req)
    def streaming(req: Request): ZIO[Scope, ClientError, Response] = send(req)

  private def requestBody(request: Request): Json =
    request.body.text.flatMap(_.fromJson[Json].toOption).getOrElse(Json.Obj())

  private def names(body: Json): Chunk[String] =
    child(body, "tools") match
      case Some(Json.Arr(tools)) => tools.flatMap(toolName)
      case _                     => Chunk.empty

  private def toolName(tool: Json): Option[String] =
    child(tool, "name").collect { case Json.Str(name) => name }.orElse {
      child(tool, "function").flatMap(child(_, "name")).collect { case Json.Str(name) => name }
    }

  private def openModel(body: Json): Option[String] =
    child(body, "tools") match
      case Some(Json.Arr(tools)) =>
        tools.collectFirst {
          case tool if toolName(tool).contains("open") =>
            child(tool, "function")
              .flatMap(child(_, "parameters"))
              .flatMap(child(_, "properties"))
              .flatMap(child(_, "model"))
              .flatMap(child(_, "const"))
              .collect { case Json.Str(value) => value }
        }.flatten
      case _ => None

  private def runText(body: Json): Option[String] =
    child(body, "tools") match
      case Some(Json.Arr(tools)) =>
        tools.collectFirst {
          case tool if toolName(tool).contains("run") =>
            child(tool, "function").flatMap(child(_, "description")).collect { case Json.Str(text) => text }
        }.flatten
      case _ => None

  private def child(json: Json, name: String): Option[Json] = json match
    case Json.Obj(fields) => fields.collectFirst { case (`name`, value) => value }
    case _                => None

  private def scratch: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(
      ZIO.attempt {
        val root = Path.of("target").toAbsolutePath
        Files.createDirectories(root)
        Files.createTempDirectory(root, "drive")
      }.orDie
    )(dir => ZIO.attempt(remove(dir)).ignore)

  private def remove(dir: Path): Unit =
    if Files.isDirectory(dir) then
      val children = Files.list(dir)
      try children.forEach(child => remove(child))
      finally children.close()
    Files.deleteIfExists(dir)
    ()
end DriveRouteSpec
