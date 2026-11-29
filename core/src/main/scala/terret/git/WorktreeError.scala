package terret.git

/** Why terret refused to add or reuse a session worktree. */
enum WorktreeError:
  /** `terret.root` is unset, so a sibling cannot be placed under an allowed root. */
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
end WorktreeError
