package terret.git

import java.util.Locale

/** A branch and a base ref for one session worktree. */
final case class WorktreeRequest(branch: String, base: String)

/** Branch and base that already passed the ref-name rules. */
final case class CheckedRef(branch: String, base: String)

/** Git ref-name checks for a session worktree.
  *
  * The shape matches `git check-ref-format` for `refs/heads/<name>`, plus a rejection of a leading `-`. `main`,
  * `master`, and `HEAD` are protected here. The repository's own default branch is checked once that name is known.
  */
object GitRef:
  val Max: Int = 1024

  def checked(request: WorktreeRequest): Either[WorktreeError, CheckedRef] =
    name(request.branch, WorktreeError.BadBranch).flatMap { branch =>
      if protectedName(branch) then Left(WorktreeError.Protected)
      else name(request.base, WorktreeError.BadBase).map(base => CheckedRef(branch, base))
    }

  /** `true` for `main`, `master`, and `HEAD` in any letter case. */
  def protectedName(raw: String): Boolean =
    val folded = raw.toLowerCase(Locale.ROOT)
    folded == "main" || folded == "master" || folded == "head"

  private def name(raw: String, error: WorktreeError): Either[WorktreeError, String] =
    if ok(raw) then Right(raw) else Left(error)

  private def ok(raw: String): Boolean =
    raw.nonEmpty &&
      raw.length <= Max &&
      raw != "@" &&
      raw != "HEAD" &&
      !raw.startsWith("-") &&
      !raw.startsWith("/") &&
      !raw.endsWith("/") &&
      !raw.endsWith(".") &&
      !raw.endsWith(".lock") &&
      !raw.contains("..") &&
      !raw.contains("@{") &&
      !raw.contains("//") &&
      parts(raw) &&
      raw.forall(allowed)

  private def parts(raw: String): Boolean =
    raw.split("/", -1).forall { part =>
      part.nonEmpty &&
      !part.startsWith(".") &&
      !part.startsWith("-") &&
      !part.startsWith("+") &&
      !part.endsWith(".lock")
    }

  private def allowed(char: Char): Boolean =
    char.isLetterOrDigit || char == '.' || char == '_' || char == '-' || char == '/' || char == '+'
end GitRef
