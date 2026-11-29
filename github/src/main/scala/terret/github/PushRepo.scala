package terret.github

/** The GitHub repository a push may target. The URL is always `https://github.com/<owner>/<name>.git`. */
final case class PushRepo(owner: String, name: String, defaultBranch: String):
  def https: String = s"https://github.com/$owner/$name.git"

object PushRepo:
  def from(owner: String, name: String, defaultBranch: String): Either[GhProblem, PushRepo] =
    AllowedRepo.accept(owner, name).flatMap { coords =>
      if BranchName.ok(defaultBranch) then Right(PushRepo(coords.owner, coords.name, defaultBranch))
      else Left(GhProblem.Repo)
    }

/** One GitHub path segment. It cannot change the host or add a query. */
object Slug:
  def ok(raw: String): Boolean =
    raw.nonEmpty &&
      raw.length <= 100 &&
      raw != "." &&
      raw != ".." &&
      !raw.contains("..") &&
      !raw.startsWith("-") &&
      !raw.startsWith(".") &&
      raw.forall(char => char.isLetterOrDigit || char == '-' || char == '_' || char == '.')

/** `owner/name` passed to `gh --repo` and to the push URL. Constructed values are checked again at use. */
final case class GhCoordinates(owner: String, name: String):
  def slug: String = s"$owner/$name"

object GhCoordinates:
  def from(raw: String): Either[GhProblem, GhCoordinates] =
    raw.split("/", -1) match
      case Array(owner, name) if Slug.ok(owner) && Slug.ok(name) => Right(GhCoordinates(owner, name))
      case _                                                     => Left(GhProblem.Repo)
