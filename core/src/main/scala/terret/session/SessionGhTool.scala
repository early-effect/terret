package terret.session

import terret.permission.Permission

/** A `terret.gh` grant. Write does not include read. */
enum SessionGhSide:
  case Read, Write

  def permission: Permission = this match
    case Read  => Permission.GitHubRead
    case Write => Permission.GitHubWrite

  def name: String = this match
    case Read  => "read"
    case Write => "write"
end SessionGhSide

/** Session GitHub tool names and the grant each one needs. `gh_push` is write. `gh_pr_list` is read. Write does not
  * include read.
  */
enum SessionGhTool:
  case PrList, PrView, PrChecks, IssueList, IssueView, RunView
  case PrCreate, PrComment, PrMerge, IssueCreate, IssueComment, Push

  def wire: String = this match
    case PrList       => "gh_pr_list"
    case PrView       => "gh_pr_view"
    case PrChecks     => "gh_pr_checks"
    case IssueList    => "gh_issue_list"
    case IssueView    => "gh_issue_view"
    case RunView      => "gh_run_view"
    case PrCreate     => "gh_pr_create"
    case PrComment    => "gh_pr_comment"
    case PrMerge      => "gh_pr_merge"
    case IssueCreate  => "gh_issue_create"
    case IssueComment => "gh_issue_comment"
    case Push         => "gh_push"

  def side: SessionGhSide = this match
    case PrList | PrView | PrChecks | IssueList | IssueView | RunView       => SessionGhSide.Read
    case PrCreate | PrComment | PrMerge | IssueCreate | IssueComment | Push => SessionGhSide.Write
end SessionGhTool

object SessionGhTool:
  def fromWire(name: String): Option[SessionGhTool] =
    SessionGhTool.values.find(_.wire == name)
