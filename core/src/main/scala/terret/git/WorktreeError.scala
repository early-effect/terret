package terret.git

/** Why a managed checkout operation failed. */
enum WorktreeError:
  /** `terret.root` is unset, so the source repository cannot be authorized. */
  case NoRoot

  /** The workspace is not the top of a repository. */
  case NotRepository

  /** The branch is not a git ref name. */
  case BadBranch

  /** The base is not a git ref name. */
  case BadBase

  /** The branch is `main`, `master`, `HEAD`, or the repository default. */
  case Protected

  /** The destination exists and is not this repository's worktree for that branch. */
  case Occupied

  /** The branch already exists and is not checked out as a worktree of this repository. */
  case BranchTaken

  /** The repository or the destination does not stay inside the root. */
  case Escaped

  /** The base ref does not resolve to a commit. */
  case MissingBase

  /** The repository `HEAD` is detached, so the default branch is unknown. */
  case Detached

  /** Git failed, or its output was not a worktree list. */
  case Failed

  case InvalidRoot(error: WorktreeRootError)
  case NotManaged
  case WrongRepository
  case MainWorktree
  case NestedCheckout
  case AddIncomplete
  case Locked
  case UnsafeGitConfig
  case Dirty
  case InUse
  case RetirementFailed

  /** The checkout was deleted, but repository-wide pruning failed. */
  case PruneFailed
end WorktreeError

enum WorktreeRemoval:
  case CleanOnly, Force
