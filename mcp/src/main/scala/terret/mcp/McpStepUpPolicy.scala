package terret.mcp

import terret.find.{ServerName, ToolId}
import terret.permission.Permission
import terret.session.SessionId
import zio.Duration

import java.nio.file.Path

final case class ReadOnlyCall(server: ServerName, tool: ToolId)

enum McpStepUpAction(val toolName: String):
  case Open           extends McpStepUpAction("open")
  case Run            extends McpStepUpAction("run")
  case Resume         extends McpStepUpAction("resume")
  case Find           extends McpStepUpAction("find")
  case Call           extends McpStepUpAction("call")
  case Status         extends McpStepUpAction("status")
  case Export         extends McpStepUpAction("export")
  case Inspect        extends McpStepUpAction("inspect")
  case Cancel         extends McpStepUpAction("cancel")
  case ListSessions   extends McpStepUpAction("list_sessions")
  case Close          extends McpStepUpAction("close")
  case RemoveWorktree extends McpStepUpAction("remove_worktree")
  case GhPrList       extends McpStepUpAction("gh_pr_list")
  case GhPrView       extends McpStepUpAction("gh_pr_view")
  case GhPrChecks     extends McpStepUpAction("gh_pr_checks")
  case GhIssueList    extends McpStepUpAction("gh_issue_list")
  case GhIssueView    extends McpStepUpAction("gh_issue_view")
  case GhRunView      extends McpStepUpAction("gh_run_view")
  case GhPush         extends McpStepUpAction("gh_push")
  case GhPrMerge      extends McpStepUpAction("gh_pr_merge")
  case GhPrCreate     extends McpStepUpAction("gh_pr_create")
  case GhIssueCreate  extends McpStepUpAction("gh_issue_create")
  case GhPrComment    extends McpStepUpAction("gh_pr_comment")
  case GhIssueComment extends McpStepUpAction("gh_issue_comment")
  case Models         extends McpStepUpAction("models")
  case UpsertAlias    extends McpStepUpAction("upsert_alias")
  case DeleteAlias    extends McpStepUpAction("delete_alias")
  case RegisterAlias  extends McpStepUpAction("register_alias")

  private[mcp] def alwaysFresh: Boolean = this match
    case Resume | Cancel | Close | RemoveWorktree | GhPush | GhPrMerge | GhPrCreate | GhIssueCreate | GhPrComment |
        GhIssueComment =>
      true
    case _ => false

  private[mcp] def workspaceRead: Boolean = this match
    case Open | GhPrList | GhPrView | GhPrChecks | GhIssueList | GhIssueView | GhRunView => true
    case _                                                                               => false
end McpStepUpAction

object McpStepUpAction:
  def from(name: String): Option[McpStepUpAction] = values.find(_.toolName == name)

final case class McpStepUpPolicy(
    enabled: Boolean = false,
    autoAllowReads: Boolean = false,
    alwaysRequire: Set[McpStepUpAction] = Set.empty,
    readOnlyCalls: Set[ReadOnlyCall] = Set.empty,
    sessionGrantTtl: Duration = Duration.Zero,
)

/** Evidence derived by the MCP handler from its prepared operation, never from client-supplied policy flags. */
private[mcp] final case class StepUpRequest(
    action: McpStepUpAction,
    workspace: Option[Path] = None,
    session: Option[SessionId] = None,
    readOnly: Boolean = false,
    call: Option[ReadOnlyCall] = None,
    permissions: Set[Permission] = Set.empty,
    definition: Option[String] = None,
)
