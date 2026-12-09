package terret.mcp

import heddle.client.Client
import heddle.mcp.Mcp
import heddle.mcp.apps.{ToolUi, UiMeta, Visibility}
import heddle.mcp.approval.StepUp
import heddle.mcp.client.{McpClient, McpSession}
import heddle.mcp.events.{Events, WebhookTransport}
import heddle.mcp.protocol.{Implementation, ResourceContents, ToolName}
import terret.Terret
import terret.card.{DropModel, ModelQuery, SaveModel}
import terret.catalog.{AliasCatalog, CredentialName}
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
