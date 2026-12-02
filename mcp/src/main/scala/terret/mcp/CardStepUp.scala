package terret.mcp

import heddle.mcp.Mcp
import heddle.mcp.approval.StepUp
import heddle.mcp.protocol.ToolName
import zio.NonEmptyChunk

/** Passkey step-up on every mutating tool. Read-only tools are not wrapped: `requireStepUp` refuses them.
  *
  * The card does not call tools. A later grant that lets it call one of these still has to present a fresh assertion,
  * and so does every other caller. An empty passkey store denies the assertion.
  */
private[mcp] object CardStepUp:
  def require[R](mcp: Mcp[R]): Either[NonEmptyChunk[heddle.mcp.McpBuildError], Mcp[R & StepUp.Env]] =
    val open = mcp.requireStepUp(ToolName("open"))
    mutating.foldLeft(open)((stepped, name) => stepped.flatMap(_.requireStepUp(name)))

  private val mutating =
    List(
      ToolName("run"),
      ToolName("cancel"),
      ToolName("remove_worktree"),
      ToolName("call"),
      ToolName("gh_pr_create"),
      ToolName("gh_pr_comment"),
      ToolName("gh_pr_merge"),
      ToolName("gh_issue_create"),
      ToolName("gh_issue_comment"),
      ToolName("gh_push"),
    )
end CardStepUp
