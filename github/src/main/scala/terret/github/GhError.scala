package terret.github

import terret.redact.Redact

/** Why a gh operation did not finish. `Failed.detail` is already redacted. */
enum GhError:
  case NotGranted(grant: GhGrant, op: String)
  case BadRequest(problem: GhProblem)
  case Failed(code: Int, detail: String)
  case Unavailable
  case TooLarge

enum GhProblem:
  case Limit(value: Int)
  case Number(value: Int)
  case Run(value: Long)
  case Title
  case Body
  case Branch(raw: String)
  case Detached
  case GitDir
  case Main
  case DefaultBranch
  case Protected
  case NotFastForward
  case Force
  case Lookup(detail: String)
  case Unresolved(detail: String)
  case Formatted
  case Repo
  case Origin
  case NotAllowed
  case Sha

  /** Text returned to the caller. It does not include a credential. */
  def message: String = this match
    case Limit(value)       => s"limit $value is outside 1..30"
    case Number(value)      => s"number $value is not positive"
    case Run(value)         => s"run $value is not positive"
    case Title              => "title is empty or too long"
    case Body               => "body is empty or too long"
    case Branch(_)          => "branch name is not allowed"
    case Detached           => "HEAD is detached"
    case GitDir             => "git dir is outside the project"
    case Main               => "refusing to push main"
    case DefaultBranch      => "refusing to push the default branch"
    case Protected          => "refusing to push a protected branch"
    case NotFastForward     => "refusing a non-fast-forward push"
    case Force              => "refusing a force push"
    case Lookup(detail)     => GhProblem.told("refusing to push because branch protection could not be checked", detail)
    case Unresolved(detail) =>
      GhProblem.told("refusing to push because the GitHub repository lookup failed", detail)
    case Formatted          => "output had terminal formatting"
    case Repo               => "refusing to push because the GitHub repository is not configured"
    case Origin             => "the session origin could not be determined"
    case NotAllowed         => "the session repository is not allowed"
    case Sha                => "commit sha is not valid"
end GhProblem

object GhProblem:
  val NotARepository: String = "response was not a repository"
  val NotABranch: String     = "response was not a branch"
  val BadTip: String         = "remote tip is not a sha"
  val Cap: Int               = 400

  /** Redacted process text. A token does not survive. The result is one capped line. */
  def detail(stderr: String, stdout: String): String =
    val raw  = if stderr.nonEmpty then stderr else stdout
    val flat = Redact
      .text(raw)
      .map(ch => if ch == '\n' || ch == '\t' || ch == '\r' then ' ' else ch)
      .filter(_ >= ' ')
      .trim
    if flat.length <= Cap then flat else flat.substring(0, Cap)

  private def told(base: String, detail: String): String =
    if detail.isEmpty then base else s"$base: $detail"
end GhProblem

enum GhGrant:
  case Read, Write

  def name: String = this match
    case Read  => "read"
    case Write => "write"
end GhGrant
