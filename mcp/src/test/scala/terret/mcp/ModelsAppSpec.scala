package terret.mcp

import heddle.client.Client
import heddle.mcp.Mcp
import heddle.mcp.apps.{ToolUi, UiMeta, Visibility}
import heddle.mcp.approval.StepUp
import heddle.mcp.client.{McpClient, McpSession}
import heddle.mcp.events.{Events, WebhookTransport}
import heddle.mcp.protocol.{Implementation, ResourceContents, ToolName}
import terret.Terret
import terret.card.{DropModel, ModelQuery, RegisterAlias, SaveModel}
import terret.catalog.{
  Alias,
  AliasCatalog,
  AuthProvider,
  AuthProviderName,
  BaseUrl,
  CredentialName,
  HelperCommand,
  Provider,
  RegisterAuth,
  SaveAuth,
  Secret,
  ShownAuth,
  UpstreamModel,
  Worker,
}
import terret.config.TerretConfig
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.milestone.Milestones
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.durationInt
import zio.{Chunk, Scope, ZIO}

import java.nio.file.{Files, Path}

object ModelsAppSpec extends ZIOSpecDefault:
  private val secret = "sk-terret-test-secret"
  private val save   = SaveModel(
    alias = Alias("sol"),
    provider = Provider.OpenAi(BaseUrl("http://127.0.0.1:9/v1")),
    upstream = UpstreamModel("gpt-6.2-sol"),
    auth = SaveAuth.Secret(CredentialName("openai"), Secret.from(secret).toOption),
    worker = Worker.Unset,
  )

  def spec = suite("models app")(
    test("models is for the model, save and delete are for the app, and neither asks for a passkey") {
      connected { (session, mcp, catalog) =>
        for
          tools    <- session.listTools
          args     <- ZIO.fromEither(obj(save))
          name     <- ZIO.fromEither(ToolName.from("upsert_alias")).mapError(_.toString)
          saved    <- StepUpSupport.send(mcp, name, args, 1L, Json.Obj())
          stored   <- catalog.readCredential(CredentialName("openai")).mapError(_.toString)
          dropArgs <- ZIO.fromEither(obj(DropModel(Alias("sol"))))
          dropName <- ZIO.fromEither(ToolName.from("delete_alias")).mapError(_.toString)
          dropped  <- StepUpSupport.send(mcp, dropName, dropArgs, 2L, Json.Obj())
          after    <- catalog.list.mapError(_.toString)
          contents <- session.readResource(ModelsApp.uri.value)
        yield
          val models = tools.find(_.name.value == "models")
          val upsert = tools.find(_.name.value == "upsert_alias")
          val delete = tools.find(_.name.value == "delete_alias")
          val html   = contents.collectFirst { case text: ResourceContents.Text => text.text }
          assertTrue(
            models.map(tool => UiMeta.decodeTool(tool.meta)._1).contains(ToolUi(Some(ModelsApp.uri), Visibility.Model)),
            upsert.map(tool => UiMeta.decodeTool(tool.meta)._1).contains(ToolUi(Some(ModelsApp.uri), Visibility.App)),
            delete.map(tool => UiMeta.decodeTool(tool.meta)._1).contains(ToolUi(Some(ModelsApp.uri), Visibility.App)),
            models.flatMap(_.meta).flatMap(_.get(StepUp.ApprovalKey)).isEmpty,
            upsert.flatMap(_.meta).flatMap(_.get(StepUp.ApprovalKey)).isEmpty,
            delete.flatMap(_.meta).flatMap(_.get(StepUp.ApprovalKey)).isEmpty,
          ) && assertTrue(
            StepUpSupport.challengeOf(saved).isEmpty,
            saved.toJson.contains(""""alias":"sol""""),
            !saved.toJson.contains(secret),
            stored.map(_.wire).contains(secret),
            StepUpSupport.challengeOf(dropped).isEmpty,
            !dropped.toJson.contains(""""alias":"sol""""),
            after.isEmpty,
            html.exists(page => page.contains("id=\"app\"") && page.contains("<title>Models</title>")),
            html.forall(page => !page.contains(secret) && !page.contains("x-terret-key")),
          )
      }
    },
    test("register_alias is model-visible, records a token command, and stores no secret") {
      ZIO.fromEither(bedrock).flatMap { spec =>
        val defined = register(
          Alias("gpt-6.2-sol-bedrock"),
          BaseUrl("https://bedrock-mantle.us-east-1.api.aws/openai/v1"),
          UpstreamModel("openai.gpt-6.2-sol"),
          RegisterAuth.Define(spec),
        )
        val again = register(
          Alias("local-sol"),
          BaseUrl("http://127.0.0.1:9/v1"),
          UpstreamModel("openai.gpt-6.2-sol"),
          RegisterAuth.Existing(AuthProviderName("bedrock-sso-us-east-1")),
        )
        connected { (session, mcp, catalog) =>
          for
            tools     <- session.listTools
            args      <- ZIO.fromEither(obj(defined))
            name      <- ZIO.fromEither(ToolName.from("register_alias")).mapError(_.toString)
            saved     <- StepUpSupport.send(mcp, name, args, 1L, Json.Obj())
            reuseArgs <- ZIO.fromEither(obj(again))
            reused    <- StepUpSupport.send(mcp, name, reuseArgs, 2L, Json.Obj())
            held      <- catalog.readProvider(AuthProviderName("bedrock-sso-us-east-1")).mapError(_.toString)
            listed    <- catalog.list.mapError(_.toString)
          yield
            val tool = tools.find(_.name.value == "register_alias")
            val ui   = tool.map(item => UiMeta.decodeTool(item.meta)._1)
            assertTrue(
              ui.exists(row => row.resourceUri.isEmpty && row.visibility == Visibility.ModelAndApp),
              tool.flatMap(_.meta).flatMap(_.get(StepUp.ApprovalKey)).isEmpty,
              StepUpSupport.challengeOf(saved).isEmpty,
              saved.toJson.contains(""""alias":"gpt-6.2-sol-bedrock""""),
              !saved.toJson.contains("dsh-bedrock-token"),
              !saved.toJson.contains("sk-"),
              StepUpSupport.challengeOf(reused).isEmpty,
              reused.toJson.contains(""""alias":"local-sol""""),
              held == Some(spec),
              listed.map(_.alias.value).toSet == Set("gpt-6.2-sol-bedrock", "local-sol"),
              listed.forall { case row =>
                row.auth match
                  case ShownAuth.Secret(_, _) => false
                  case _                      => true
              },
            )
        }
      }
    },
    test("register_alias rejects a bad token command and a missing provider") {
      ZIO.fromEither(bedrock).flatMap { spec =>
        val defined = register(
          Alias("gpt-6.2-sol-bedrock"),
          BaseUrl("https://bedrock-mantle.us-east-1.api.aws/openai/v1"),
          UpstreamModel("openai.gpt-6.2-sol"),
          RegisterAuth.Define(spec),
        )
        val missing = register(
          Alias("gpt-6.2-sol-bedrock"),
          BaseUrl("https://bedrock-mantle.us-east-1.api.aws/openai/v1"),
          UpstreamModel("openai.gpt-6.2-sol"),
          RegisterAuth.Existing(AuthProviderName("bedrock-sso-us-east-1")),
        )
        connected { (_, mcp, catalog) =>
          for
            name     <- ZIO.fromEither(ToolName.from("register_alias")).mapError(_.toString)
            encoded  <- ZIO.fromEither(obj(defined))
            secret   <- sendJson(mcp, name, replace(encoded, "auth", Json.Str("secret")), 1L)
            relative <- sendJson(mcp, name, replace(encoded, "command", Json.Str("dsh-bedrock-token")), 2L)
            timeout  <- sendJson(mcp, name, replace(encoded, "timeoutSecs", Json.Num(0)), 3L)
            absent   <- sendForm(mcp, name, missing, 4L)
            after    <- catalog.list.mapError(_.toString)
            held     <- catalog.readProvider(AuthProviderName("bedrock-sso-us-east-1")).mapError(_.toString)
          yield assertTrue(
            failed(secret),
            failed(relative),
            failed(timeout),
            rejected(absent),
            after.isEmpty,
            held.isEmpty,
          )
        }
      }
    },
    test("an empty query lists nothing and does not invent a secret") {
      connected { (session, mcp, _) =>
        for
          args   <- ZIO.fromEither(obj(ModelQuery()))
          name   <- ZIO.fromEither(ToolName.from("models")).mapError(_.toString)
          listed <- StepUpSupport.send(mcp, name, args, 1L, Json.Obj())
          _      <- session.listResources
        yield assertTrue(StepUpSupport.challengeOf(listed).isEmpty, listed.toJson.contains(""""aliases":[]"""))
      }
    },
  ) @@ TestAspect.timeout(60.seconds)

  private def register(alias: Alias, base: BaseUrl, upstream: UpstreamModel, auth: RegisterAuth): RegisterAlias =
    RegisterAlias(alias, Provider.OpenAi(base), upstream, auth, Worker.Unset)

  private val bedrock: Either[AuthProvider.Reject, AuthProvider] =
    AuthProvider.from(
      AuthProviderName("bedrock-sso-us-east-1"),
      HelperCommand("/Users/russ/.dsh/bin/dsh-bedrock-token"),
      Chunk("--json", "--region", "us-east-1"),
      Some(3600),
      300,
    )

  private def sendJson(
      mcp: Mcp[CardEnv],
      name: ToolName,
      args: Json.Obj,
      id: Long,
  ): ZIO[CardEnv, String, Json.Obj] =
    StepUpSupport.send(mcp, name, args, id, Json.Obj())

  private def replace(obj: Json.Obj, key: String, value: Json): Json.Obj =
    def walk(json: Json): Json = json match
      case found: Json.Obj =>
        Json.Obj(found.fields.map((name, child) => if name == key then (name, value) else (name, walk(child))))
      case Json.Arr(values) => Json.Arr(values.map(walk))
      case other            => other
    walk(obj) match
      case found: Json.Obj => found
      case other           => Json.Obj("value" -> other)

  private def failed(body: Json.Obj): Boolean =
    body.get("isError").contains(Json.Bool(true))

  private def sendForm(
      mcp: Mcp[CardEnv],
      name: ToolName,
      form: RegisterAlias,
      id: Long,
  ): ZIO[CardEnv, String, Json.Obj] =
    ZIO.fromEither(obj(form)).flatMap(args => StepUpSupport.send(mcp, name, args, id, Json.Obj()))

  private def rejected(body: Json.Obj): Boolean =
    val error = body.get("structuredContent") match
      case Some(content: Json.Obj) =>
        content.get("value") match
          case Some(json) => json.as[JobFailure] == Right(JobFailure.CatalogRejected)
          case None       => false
      case _ => false
    body.get("isError").contains(Json.Bool(true)) && error

  private def obj[A: JsonEncoder](value: A): Either[String, Json.Obj] =
    value.toJsonAST match
      case Right(found: Json.Obj) => Right(found)
      case Right(other)           => Left(other.toJson)
      case Left(error)            => Left(error)

  private type CardEnv = Milestones & Events.Env & StepUp.Env

  private def connected(
      use: (McpSession, Mcp[CardEnv], AliasCatalog) => ZIO[CardEnv, Any, TestResult]
  ): ZIO[Any, Any, TestResult] =
    ZIO.scoped {
      for
        dir     <- scratch
        catalog <- AliasCatalog.files(dir).mapError(_.toString)
        memory  <- InMemory.make(Script.echo)
        terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
        view    <- ZIO.fromEither(TerretMcp.served(terret, "test", mcpStepUp = true, aliases = catalog))
        result  <- McpClient
          .http("http://terret.test/mcp", McpClient.Settings(Implementation("host", "1")))
          .flatMap(session => use(session, view.mcp, catalog))
          .provideSome[Scope](
            Client.inMemory(view.routes),
            view.mcp.eventsLayer,
            WebhookTransport.unavailable,
            Milestones.live,
            StepUpSupport.registered,
          )
      yield result
    }

  private def scratch: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(
      ZIO.attempt {
        val root = Path.of("target").toAbsolutePath
        Files.createDirectories(root)
        Files.createTempDirectory(root, "models-app")
      }.orDie
    )(dir => ZIO.attempt(remove(dir)).ignore)

  private def remove(dir: Path): Unit =
    if Files.isDirectory(dir) then
      val children = Files.list(dir)
      try children.forEach(child => remove(child))
      finally children.close()
    Files.deleteIfExists(dir)
    ()
end ModelsAppSpec
