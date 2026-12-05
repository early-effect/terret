package terret.session

import terret.workspace.{Workspace, WorkspaceError}

import java.nio.file.Path

/** A directory a harness created for one session.
  *
  * It is a read root and a write root of that session, and of no other. It is not `terret.writeRoots`.
  */
final case class ManagedDir private (workspace: Workspace)

object ManagedDir:
  def from(path: Path): Either[ManagedDirError, ManagedDir] =
    Workspace.from(path.toString).left.map(rejected).map(ManagedDir(_))

  private def rejected(error: WorkspaceError): ManagedDirError = error match
    case WorkspaceError.Empty         => ManagedDirError.Empty
    case WorkspaceError.Relative(raw) => ManagedDirError.Relative(raw)
    case WorkspaceError.Invalid(raw)  => ManagedDirError.Invalid(raw)
end ManagedDir

enum ManagedDirError:
  case Empty
  case Relative(raw: String)
  case Invalid(raw: String)
