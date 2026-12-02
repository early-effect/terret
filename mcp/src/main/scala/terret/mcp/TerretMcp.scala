package terret.mcp

import heddle.endpoint.Api
import heddle.http.Response
import heddle.mcp.apps.AppBuildError
import heddle.mcp.events.Events
import heddle.mcp.approval.StepUp
import heddle.mcp.protocol.{ToolAnnotations, ToolName}
import heddle.mcp.server.ToolCall
import heddle.mcp.{Mcp, McpBuildError}
import heddle.route.Routes
import terret.Terret
import terret.github.{Gh, GhAccess}
import terret.milestone.Milestones
import zio.{NonEmptyChunk, UIO, ZIO}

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

  private[mcp] enum StepUpMode:
    case Disabled, Inline
    case Watch(queue: McpApprovalQueue)

  def mcp(
      terret: Terret,
      version: String,
      events: EventPolicy = EventPolicy.terret,
      key: Option[EventsKey] = None,
      tools: ToolSurface = ToolSurface.closed,
      gh: Gh = Gh.closed,
      access: GhAccess = GhAccess.empty,
      removalAccess: RemovalAccess = RemovalAccess.RequireKey,
      mcpStepUp: Boolean = false,
  ): Either[TerretMcpError, Mcp[Milestones & Events.Env & StepUp.Env]] =
    served(terret, version, events, key, tools, gh, access, removalAccess, mcpStepUp).map(_.mcp)

  /** MCP on `/mcp`, plus the API routes. `TrustedStdio` is only for a server dedicated to its owner's stdin. Removal is
    * advertised in both modes, but fails closed in `RequireKey` when no key is configured. `mcpStepUp` adds passkey
    * approval to mutating MCP tools; mutating HTTP jobs always require it.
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
      mcpStepUp: Boolean = false,
      approvals: Option[McpApprovalQueue] = None,
  ): Either[TerretMcpError, Served] =
    val mode =
      if !mcpStepUp then StepUpMode.Disabled else approvals.fold[StepUpMode](StepUpMode.Inline)(StepUpMode.Watch(_))
    api(terret, version, tools, gh, access).flatMap { built =>
      CardStepUp
        .build(built, removalTool(terret, key, removalAccess), mode)
        .left
        .map(TerretMcpError.Rejected(_))
        .flatMap { raw =>
          raw
            .instructions(summary)
            .event[MilestoneFilter, MilestoneData]("session.milestone", "A session milestone")
            .pollAndWebhook(MilestoneEvents.accept)
            .flatMap { milestones =>
              milestones
                .event[ActivityFilter, ActivityData]("session.activity", "Fine-grained session activity")
                .pollAndWebhook(ActivityEvents.accept)
            }
            .left
            .map(TerretMcpError.Rejected(_))
            .flatMap { declared =>
              val keyed    = declared.principal(EventsKey.principal(key))
              val tuned    = keyed.eventPolicy(events.ttl).verificationPolicy(events.verification)
              val identity = SessionCard.identity(key, removalAccess)
              for
                jobs   <- HttpStepUp.routes(built).left.map(TerretMcpError.Rejected(_))
                viewed <- Jobs.withSessionCard(tuned).left.map(TerretMcpError.Card(_))
                cards <- viewed.withResources(SessionCard.states(terret, identity)).left.map(TerretMcpError.Rejected(_))
                owned = identity.fold(cards)(i => cards.withSessionOwner(i.resolve))
              yield Served(owned, jobs ++ owned.routes, SessionCard.publish(terret, owned, identity))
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

final case class Served(
    mcp: Mcp[Milestones & Events.Env & StepUp.Env],
    routes: Routes[Milestones & Events.Env & StepUp.Env, Response],
    publishCards: UIO[Unit],
)

enum TerretMcpError:
  case EmptyVersion
  case Rejected(errors: NonEmptyChunk[McpBuildError])
  case Card(errors: NonEmptyChunk[AppBuildError])
