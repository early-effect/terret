package terret.mcp

import heddle.endpoint.Api
import heddle.http.Response
import heddle.mcp.events.Events
import heddle.mcp.protocol.{ToolAnnotations, ToolName}
import heddle.mcp.server.ToolCall
import heddle.mcp.{Mcp, McpBuildError}
import heddle.route.Routes
import terret.Terret
import terret.github.{Gh, GhAccess}
import terret.milestone.Milestones
import zio.{NonEmptyChunk, ZIO}

object TerretMcp:
  val name    = "terret"
  val summary = "Sessions against a coding harness."

  def api(
      terret: Terret,
      version: String,
      tools: ToolSurface = ToolSurface.closed,
      gh: Gh = Gh.closed,
      access: GhAccess = GhAccess.empty,
  ): Either[TerretMcpError, Api[Milestones]] =
    checked(version).map(Jobs.api(terret, _, tools, gh, access))

  enum RemovalAccess:
    case RequireKey, TrustedStdio

  def mcp(
      terret: Terret,
      version: String,
      events: EventPolicy = EventPolicy.terret,
      key: Option[EventsKey] = None,
      tools: ToolSurface = ToolSurface.closed,
      gh: Gh = Gh.closed,
      access: GhAccess = GhAccess.empty,
      removalAccess: RemovalAccess = RemovalAccess.RequireKey,
  ): Either[TerretMcpError, Mcp[Milestones & Events.Env]] =
    served(terret, version, events, key, tools, gh, access, removalAccess).map(_.mcp)

  /** MCP on `/mcp`, plus the API routes. `TrustedStdio` is only for a server dedicated to its owner's stdin. Removal is
    * advertised in both modes, but fails closed in `RequireKey` when no key is configured.
    */
  def served(
      terret: Terret,
      version: String,
      events: EventPolicy = EventPolicy.terret,
      key: Option[EventsKey] = None,
      tools: ToolSurface = ToolSurface.closed,
      gh: Gh = Gh.closed,
      access: GhAccess = GhAccess.empty,
      removalAccess: RemovalAccess = RemovalAccess.RequireKey,
  ): Either[TerretMcpError, Served] =
    api(terret, version, tools, gh, access).flatMap { built =>
      Mcp.from(built).left.map(TerretMcpError.Rejected(_)).flatMap { raw =>
        raw
          .instructions(summary)
          .withTool(removalTool(terret, key, removalAccess))
          .flatMap(
            _.event[MilestoneFilter, MilestoneData]("session.milestone", "A session milestone")
              .pollAndWebhook(MilestoneEvents.accept)
          )
          .flatMap { milestones =>
            milestones
              .event[ActivityFilter, ActivityData]("session.activity", "Fine-grained session activity")
              .pollAndWebhook(ActivityEvents.accept)
          }
          .left
          .map(TerretMcpError.Rejected(_))
          .map { declared =>
            val keyed = declared.principal(EventsKey.principal(key))
            val tuned = keyed.eventPolicy(events.ttl).verificationPolicy(events.verification)
            val jobs: Routes[Milestones & Events.Env, Response] = built.routes
            Served(tuned, tuned.routes ++ jobs)
          }
      }
    }

  private def removalTool(terret: Terret, key: Option[EventsKey], access: RemovalAccess): ToolCall[Any] =
    val native = Mcp.native[Any, RemoveWorktreeJob, JobFailure, RemovedWorktree](
      ToolName("remove_worktree"),
      Jobs.removeWorktreeSummary,
      Jobs.removeWorktree(terret, _),
    )
    val tool = native.tool.copy(annotations = Some(ToolAnnotations(destructiveHint = Some(true))))
    ToolCall(tool) { (args, headers) =>
      val allowed = access match
        case RemovalAccess.RequireKey =>
          headers.get(EventsKey.Header).exists(presented => key.exists(_.accepts(presented)))
        case RemovalAccess.TrustedStdio => true
      if allowed then native.call(args, headers)
      else ZIO.succeed(ToolCall.failed("access denied"))
    }

  private def checked(version: String): Either[TerretMcpError, String] =
    if version.isEmpty then Left(TerretMcpError.EmptyVersion) else Right(version)
end TerretMcp

final case class Served(mcp: Mcp[Milestones & Events.Env], routes: Routes[Milestones & Events.Env, Response])

enum TerretMcpError:
  case EmptyVersion
  case Rejected(errors: NonEmptyChunk[McpBuildError])
