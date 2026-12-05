package terret.session

import terret.model.ModelKey
import terret.permission.{Ceiling, Permission, SessionTools}
import terret.workspace.Workspace

final case class Session(
    id: SessionId,
    workspace: Workspace,
    effective: Ceiling,
    dropped: Set[Permission],
    state: SessionState,
    model: Option[ModelKey] = None,
    tools: SessionTools = SessionTools.Unset,
):
  private[terret] def sameAdmission(other: Session): Boolean =
    id == other.id && workspace == other.workspace && effective == other.effective && tools == other.tools &&
      model == other.model
