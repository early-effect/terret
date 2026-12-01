package terret.config

import terret.git.WorktreeRoot
import terret.permission.PermissionPolicy
import terret.workspace.Workspace

final case class TerretConfig(
    policy: PermissionPolicy,
    root: Option[Workspace],
    worktreeRoot: WorktreeRoot = WorktreeRoot.default,
)

object TerretConfig:
  val closed: TerretConfig = TerretConfig(PermissionPolicy.Closed, None)
