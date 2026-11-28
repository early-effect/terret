package terret.github

/** A branch name that cannot be read as a git option or a refspec.
  *
  * The checks are `git check-ref-format` for `refs/heads/<name>` (one-level names allowed) plus a rejection of a
  * leading `-`, `+`, or `.`, control characters, and whitespace.
  */
object BranchName:
  val Max: Int = 1024

  def check(raw: String): Either[GhProblem, String] =
    if ok(raw) then Right(raw) else Left(GhProblem.Branch(clip(raw)))

  def ok(raw: String): Boolean =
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
      part.nonEmpty && !part.startsWith(".") && !part.startsWith("-") && !part.startsWith("+") && !part.endsWith(
        ".lock"
      )
    }

  private def allowed(char: Char): Boolean =
    char.isLetterOrDigit || char == '.' || char == '_' || char == '-' || char == '/' || char == '+'

  private def clip(raw: String): String =
    val cleaned = raw.filter(char => char >= ' ' && char != '\u007f')
    if cleaned.length <= 128 then cleaned else cleaned.take(128)
end BranchName
