package terret.github

import java.util.Locale

/** A GitHub remote URL. Only `https://github.com/owner/name`, `git@github.com:owner/name`, and
  * `ssh://git@github.com/owner/name` are accepted, with one optional `.git` suffix. Credentials, a port, a query, a
  * fragment, and an extra path segment are refused. The parsed value does not echo the input.
  */
private[github] object RemoteUrl:
  def parse(raw: String): Either[GhProblem, GhCoordinates] =
    if raw.isEmpty || raw.length > 300 || !raw.forall(allowed) then Left(GhProblem.Origin)
    else
      val text = raw.toLowerCase(Locale.ROOT)
      if text.startsWith(Https) then https(text.drop(Https.length))
      else if text.startsWith(Scp) then segments(text.drop(Scp.length))
      else if text.startsWith(Ssh) then ssh(text.drop(Ssh.length))
      else Left(GhProblem.Origin)

  private val Https = "https://"
  private val Scp   = "git@github.com:"
  private val Ssh   = "ssh://git@github.com/"
  private val Host  = "github.com/"

  private def https(rest: String): Either[GhProblem, GhCoordinates] =
    if rest.contains('@') || rest.contains(':') || !rest.startsWith(Host) then Left(GhProblem.Origin)
    else segments(rest.drop(Host.length))

  private def ssh(rest: String): Either[GhProblem, GhCoordinates] =
    if rest.contains(':') || rest.contains('@') then Left(GhProblem.Origin)
    else segments(rest)

  private def segments(path: String): Either[GhProblem, GhCoordinates] =
    if path.endsWith("/") then Left(GhProblem.Origin)
    else
      path.split("/", -1) match
        case Array(owner, name) =>
          val kept = stripGit(name)
          if kept.isEmpty then Left(GhProblem.Origin)
          else AllowedRepo.accept(owner, kept)
        case _ => Left(GhProblem.Origin)

  private def stripGit(name: String): String =
    if name.endsWith(".git") then name.dropRight(".git".length) else name

  private def allowed(char: Char): Boolean =
    char.isDigit ||
      (char >= 'a' && char <= 'z') ||
      (char >= 'A' && char <= 'Z') ||
      char == '@' ||
      char == ':' ||
      char == '/' ||
      char == '.' ||
      char == '-' ||
      char == '_'
end RemoteUrl
