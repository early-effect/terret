package terret.config

import terret.git.WorktreeRoot
import terret.permission.PermissionPolicy
import terret.session.RetireAfter
import terret.workspace.Workspace

final case class TerretConfig(
    policy: PermissionPolicy,
    root: Option[Workspace],
    worktreeRoot: WorktreeRoot = WorktreeRoot.default,
    retireAfter: RetireAfter = RetireAfter.default,
)

object TerretConfig:
  val closed: TerretConfig = TerretConfig(PermissionPolicy.Closed, None)
