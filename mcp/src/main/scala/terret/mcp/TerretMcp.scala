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
import terret.catalog.AliasCatalog
import terret.github.{Gh, GhAccess}
import terret.milestone.Milestones
import terret.permission.Permission
import zio.json.ast.Json
import zio.{Chunk, NonEmptyChunk, UIO, ZIO}

object TerretMcp:
  val name    = "terret"
  val summary = "Sessions against a coding harness."

  def api(
      terret: Terret,
      version: String,
      tools: ToolSurface = ToolSurface.closed,
      gh: Gh = Gh.closed,
      access: GhAccess = GhAccess.empty,
      aliases: AliasCatalog = AliasCatalog.empty,
  ): Either[TerretMcpError, Api[Milestones]] =
    checked(version).map(Jobs.dispatch(terret, _, tools, gh, access, aliases).api)

  enum RemovalAccess:
    case RequireKey, TrustedStdio

  private[mcp] enum StepUpMode:
    case Inline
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
      authorization: Option[McpStepUpAuthorization] = None,
      aliases: AliasCatalog = AliasCatalog.empty,
  ): Either[TerretMcpError, Mcp[Milestones & Events.Env & StepUp.Env]] =
    served(
      terret,
      version,
      events,
      key,
      tools,
      gh,
      access,
      removalAccess,
      mcpStepUp,
      authorization = authorization,
      aliases = aliases,
    ).map(_.mcp)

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
      authorization: Option[McpStepUpAuthorization] = None,
      aliases: AliasCatalog = AliasCatalog.empty,
  ): Either[TerretMcpError, Served] =
    val mode                        = approvals.fold[StepUpMode](StepUpMode.Inline)(StepUpMode.Watch(_))
    val authorizer                  = authorization.getOrElse(McpStepUpAuthorization.legacy(mcpStepUp))
    val approve: CardStepUp.Approve = (request, name, args, headers, meta) =>
      authorized(authorizer, request, ToolCall.failed("access denied")) {
        CardStepUp.fresh(mode, name, continuationTarget(request).getOrElse(args), binding(request, args), headers, meta)
      }
    val managed = Option.when(authorizer.enabled)(approve)
    val remove  = removalTool(terret, key, removalAccess, managed)
    checked(version).map(Jobs.dispatch(terret, _, tools, gh, access, aliases)).flatMap { built =>
      CardStepUp
        .build(built, remove, managed)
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
                viewed  <- Jobs.withSessionCard(tuned).left.map(TerretMcpError.Card(_))
                modeled <- Jobs.withModelsApp(viewed).left.map(TerretMcpError.Card(_))
                cards   <- modeled
                  .withResources(SessionCard.states(terret, identity))
                  .left
                  .map(TerretMcpError.Rejected(_))
                owned = identity.fold(cards)(i => cards.withSessionOwner(i.resolve))
                jobs  = HttpStepUp.routes(built, httpApproval)
              yield Served(owned, jobs ++ owned.routes, SessionCard.publish(terret, owned, identity))
            }
        }
    }

  private def authorized[E](
      authorizer: McpStepUpAuthorization,
      request: StepUpRequest,
      denied: => E,
  )(fresh: => ZIO[StepUp.Env, E, Long]): ZIO[StepUp.Env, E, Jobs.Remember] =
    import McpStepUpAuthorization.Decision.*
    authorizer.decide(request).flatMap {
      case Allow         => ZIO.succeed(rememberNothing)
      case RequireStepUp => fresh.map(at => session => authorizer.grant(session, at))
      case Deny          => ZIO.fail(denied)
    }

  private val rememberNothing: Jobs.Remember = _ => ZIO.unit

  private def continuationTarget(request: StepUpRequest): Option[Json.Obj] =
    import McpStepUpAction as Action
    request.action match
      case Action.Open | Action.Resume =>
        for
          id        <- request.session
          workspace <- request.workspace
        yield Json.Obj(
          "session"   -> Json.Str(id.value),
          "workspace" -> Json.Str(workspace.toString),
          "allow"     -> Json.Arr(
            Chunk.fromIterator(Permission.values.iterator.filter(request.permissions).map(p => Json.Str(p.toString)))
          ),
        )
      case _ => None

  private def binding(request: StepUpRequest, args: Json.Obj): Json.Obj =
    (request.definition, continuationTarget(request)) match
      case (Some(digest), _) =>
        Json.Obj(
          "args"       -> args,
          "definition" -> Json.Str(digest),
          "root"       -> request.workspace.fold[Json](Json.Null)(root => Json.Str(root.toString)),
        )
      case (None, Some(target)) => Json.Obj("args" -> args, "target" -> target)
      case (None, None)         => args

  private val httpApproval: HttpStepUp.Approve = (request, args, headers) =>
    val action = request.action
    def fresh  =
      ZIO
        .fromEither(ToolName.from(action.toolName))
        .mapError(_ => Response.badRequest("invalid tool name"))
        .flatMap(HttpStepUp.authorize(_, binding(request, args), headers))
    import McpStepUpAction as Action
    action match
      case Action.Find | Action.Status | Action.Export | Action.Inspect | Action.Models | Action.GhPrList |
          Action.GhPrView | Action.GhPrChecks | Action.GhIssueList | Action.GhIssueView | Action.GhRunView =>
        ZIO.unit
      case _ => fresh

  private def removalTool(
      terret: Terret,
      key: Option[EventsKey],
      access: RemovalAccess,
      approve: Option[CardStepUp.Approve],
  ): ToolCall[StepUp.Env] =
    val native = Mcp.native[Any, RemoveWorktreeJob, JobFailure, RemovedWorktree](
      ToolName("remove_worktree"),
      Jobs.removeWorktreeSummary,
      Jobs.removeWorktree(terret, _),
    )
    val tool = native.tool.copy(annotations = Some(ToolAnnotations(destructiveHint = Some(true))))
    def allowed(headers: heddle.http.header.Headers): Boolean = access match
      case RemovalAccess.RequireKey =>
        headers.get(EventsKey.Header).exists(presented => key.exists(_.accepts(presented)))
      case RemovalAccess.TrustedStdio => true
    val denied = ZIO.succeed(ToolCall.failed("access denied"))
    approve match
      case None => ToolCall(tool)((args, headers) => if allowed(headers) then native.call(args, headers) else denied)
      case Some(gate) =>
        CardStepUp.prepared(tool) { (args, headers, meta) =>
          if !allowed(headers) then denied
          else
            gate(StepUpRequest(McpStepUpAction.RemoveWorktree), tool.name, args, headers, meta)
              .foldZIO(ZIO.succeed(_), _ => native.call(args, headers, meta))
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
