package terret.mcp

import heddle.client.Client
import heddle.mcp.Mcp
import heddle.mcp.apps.{ToolUi, UiMeta, Visibility}
import heddle.mcp.approval.StepUp
import heddle.mcp.client.{McpClient, McpSession}
import heddle.mcp.events.{Events, WebhookTransport}
import heddle.mcp.protocol.{Implementation, ResourceContents}
import terret.Terret
import terret.config.TerretConfig
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.milestone.Milestones
import terret.permission.Permission
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.durationInt
import zio.{Chunk, Scope, ZIO}

object SessionCardSpec extends ZIOSpecDefault:
  def spec = suite("session card")(
    test("tools/list marks open for the model and cancel for the card") {
      connected { (session, _) =>
        session.listTools.map { tools =>
          val open     = tools.find(_.name.value == "open")
          val cancel   = tools.find(_.name.value == "cancel")
          val decoded  = open.map(tool => UiMeta.decodeTool(tool.meta)._1)
          val cancelUi = cancel.map(tool => UiMeta.decodeTool(tool.meta)._1)
          val legacy   = open.flatMap(_.meta).flatMap(_.get(UiMeta.LegacyResourceKey))
          val owned    = Set("open", "cancel", "models", "upsert_alias", "delete_alias")
          val others   = tools.filter(tool => !owned.contains(tool.name.value))
          val approval = cancel.flatMap(_.meta).flatMap(_.get(StepUp.ApprovalKey))
          assertTrue(
            decoded.contains(ToolUi(Some(SessionCard.uri), Visibility.Model)),
            cancelUi.contains(ToolUi(Some(SessionCard.uri), Visibility.App)),
            approval.isEmpty,
            legacy.forall {
              case Json.Str(value) => value == SessionCard.uri.value
              case _               => false
            },
            others.forall(tool => UiMeta.decodeTool(tool.meta)._1.resourceUri.isEmpty),
          )
        }
      }
    },
    test("resources/read is the static card, text/html;profile=mcp-app") {
      connected { (session, mcp) =>
        for
          args     <- ZIO.fromEither(openArgs).mapError(_.toString)
          opened   <- StepUpSupport.exchange(mcp, "open", args, 1)
          listed   <- session.listResources
          contents <- session.readResource(SessionCard.uri.value)
        yield
          val body      = contents.collectFirst { case text: ResourceContents.Text => text }
          val meta      = body.flatMap(_.meta)
          val html      = body.map(_.text)
          val sessionId = opened.get("structuredContent") match
            case Some(content: Json.Obj) =>
              content.get("session") match
                case Some(Json.Str(id)) => Some(id)
                case _                  => None
            case _ => None
          val card = listed.find(_.uri == SessionCard.uri.value)
          val page = SessionCard.document.html
          assertTrue(
            card.flatMap(_.mimeType).contains(UiMeta.MimeType),
            body.flatMap(_.mimeType).contains(UiMeta.MimeType),
            html.contains(page),
            sessionId.exists(id => id.nonEmpty && html.forall(!_.contains(id))),
            !page.contains("x-terret-key"),
            !page.contains("Cf-Access-Jwt-Assertion"),
            page.contains("id=\"app\""),
            UiMeta.decodeResource(meta)._1 == SessionCard.policy,
            UiMeta.decodeScripts(meta) == (Some(Chunk(SessionCard.document.scriptHash)), Chunk.empty),
          )
      }
    },
  ) @@ TestAspect.timeout(60.seconds)

  private def openArgs: Either[String, Json.Obj] =
    OpenJob("/work", Chunk(Permission.ReadWorkspace)).toJsonAST match
      case Right(obj: Json.Obj) => Right(obj)
      case Right(other)         => Left(other.toJson)
      case Left(error)          => Left(error)

  private type CardEnv = Milestones & Events.Env & StepUp.Env

  private def connected(use: (McpSession, Mcp[CardEnv]) => ZIO[CardEnv, Any, TestResult]): ZIO[Any, Any, TestResult] =
    ZIO.scoped {
      for
        memory <- InMemory.make(Script.echo)
        terret <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
        view   <- ZIO.fromEither(TerretMcp.served(terret, "test"))
        result <- McpClient
          .http("http://terret.test/mcp", McpClient.Settings(Implementation("host", "1")))
          .flatMap(session => use(session, view.mcp))
          .provideSome[Scope](
            Client.inMemory(view.routes),
            view.mcp.eventsLayer,
            WebhookTransport.unavailable,
            Milestones.live,
            StepUpSupport.registered,
          )
      yield result
    }
end SessionCardSpec
