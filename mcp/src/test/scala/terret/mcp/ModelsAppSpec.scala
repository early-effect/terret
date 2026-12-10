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
import terret.catalog.{AliasCatalog, AuthProvider, AuthProviderName, CredentialName, HelperCommand}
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
    alias = "sol",
    baseUrl = "http://127.0.0.1:9/v1",
    upstream = "gpt-6.2-sol",
    auth = "secret",
    authName = "openai",
    secret = secret,
    worker = "",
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
          dropArgs <- ZIO.fromEither(obj(DropModel("sol")))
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
            saved.toJson.contains("drive/run/sol"),
            !saved.toJson.contains(secret),
            stored.map(_.wire).contains(secret),
            StepUpSupport.challengeOf(dropped).isEmpty,
            !dropped.toJson.contains("drive/run/sol"),
            after.isEmpty,
            html.exists(page => page.contains("id=\"app\"") && page.contains("<title>Models</title>")),
            html.forall(page => !page.contains(secret) && !page.contains("x-terret-key")),
          )
      }
    },
    test("register_alias is model-visible, records a token command, and stores no secret") {
      val form = RegisterAlias(
        alias = "gpt-6.2-sol-bedrock",
        baseUrl = "https://bedrock-mantle.us-east-1.api.aws/openai/v1",
        upstream = "openai.gpt-6.2-sol",
        auth = "provider",
        authName = "bedrock-sso-us-east-1",
        worker = "",
        command = "/Users/russ/.dsh/bin/dsh-bedrock-token",
        args = Chunk("--json", "--region", "us-east-1"),
        tokenTtlSecs = Some(3600),
        timeoutSecs = Some(300),
      )
      val again = form.copy(
        alias = "local-sol",
        baseUrl = "http://127.0.0.1:9/v1",
        command = "",
        args = Chunk.empty,
        tokenTtlSecs = None,
        timeoutSecs = None,
      )
      connected { (session, mcp, catalog) =>
        for
          tools     <- session.listTools
          args      <- ZIO.fromEither(obj(form))
          name      <- ZIO.fromEither(ToolName.from("register_alias")).mapError(_.toString)
          saved     <- StepUpSupport.send(mcp, name, args, 1L, Json.Obj())
          reuseArgs <- ZIO.fromEither(obj(again))
          reused    <- StepUpSupport.send(mcp, name, reuseArgs, 2L, Json.Obj())
          held      <- catalog.readProvider(AuthProviderName("bedrock-sso-us-east-1")).mapError(_.toString)
          listed    <- catalog.list.mapError(_.toString)
        yield
          val register = tools.find(_.name.value == "register_alias")
          val ui       = register.map(tool => UiMeta.decodeTool(tool.meta)._1)
          assertTrue(
            ui.exists(row => row.resourceUri.isEmpty && row.visibility == Visibility.ModelAndApp),
            register.flatMap(_.meta).flatMap(_.get(StepUp.ApprovalKey)).isEmpty,
            StepUpSupport.challengeOf(saved).isEmpty,
            saved.toJson.contains("drive/run/gpt-6.2-sol-bedrock"),
            !saved.toJson.contains("dsh-bedrock-token"),
            !saved.toJson.contains("sk-"),
            StepUpSupport.challengeOf(reused).isEmpty,
            reused.toJson.contains("drive/run/local-sol"),
            held.contains(
              AuthProvider(
                AuthProviderName("bedrock-sso-us-east-1"),
                HelperCommand("/Users/russ/.dsh/bin/dsh-bedrock-token"),
                Chunk("--json", "--region", "us-east-1"),
                Some(3600),
                300,
              )
            ),
            listed.map(_.alias.value).toSet == Set("gpt-6.2-sol-bedrock", "local-sol"),
            listed.forall(row => !row.keySaved),
          )
      }
    },
    test("register_alias rejects a secret, a bad token command, and a missing provider") {
      val form = RegisterAlias(
        alias = "gpt-6.2-sol-bedrock",
        baseUrl = "https://bedrock-mantle.us-east-1.api.aws/openai/v1",
        upstream = "openai.gpt-6.2-sol",
        auth = "provider",
        authName = "bedrock-sso-us-east-1",
        worker = "",
        command = "/Users/russ/.dsh/bin/dsh-bedrock-token",
        args = Chunk("--json", "--region", "us-east-1"),
        tokenTtlSecs = Some(3600),
        timeoutSecs = Some(300),
      )
      connected { (_, mcp, catalog) =>
        for
          name     <- ZIO.fromEither(ToolName.from("register_alias")).mapError(_.toString)
          secret   <- sendForm(mcp, name, form.copy(auth = "secret", authName = "openai", command = ""), 1L)
          stray    <- sendForm(mcp, name, form.copy(auth = "none", authName = "", command = "/usr/bin/true"), 2L)
          relative <- sendForm(mcp, name, form.copy(command = "dsh-bedrock-token"), 3L)
          timeout  <- sendForm(mcp, name, form.copy(timeoutSecs = Some(0)), 4L)
          missing  <- sendForm(mcp, name, form.copy(command = "", args = Chunk.empty), 5L)
          after    <- catalog.list.mapError(_.toString)
          held     <- catalog.readProvider(AuthProviderName("bedrock-sso-us-east-1")).mapError(_.toString)
        yield assertTrue(
          rejected(secret),
          rejected(stray),
          rejected(relative),
          rejected(timeout),
          rejected(missing),
          after.isEmpty,
          held.isEmpty,
        )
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
