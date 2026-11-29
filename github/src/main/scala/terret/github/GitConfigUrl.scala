package terret.github

import java.util.Locale

/** The `origin` fetch URL and optional push URL from one git config file.
  *
  * `include`, `includeIf`, `url` (insteadOf), and `alias` sections are refused. A `pushRemote`, `pushDefault`,
  * `sshCommand`, askpass, proxy, or credential helper is refused. A branch `remote` must be `origin`. A second `url`
  * or `pushurl` in `origin` is refused. Other remotes are ignored. The text is not returned in the error.
  */
private[github] final case class OriginUrls(fetch: String, push: Option[String])

private[github] object GitConfigUrl:
  private val Cap = 262144

  def origin(text: String): Either[GhProblem, OriginUrls] =
    if text.length > Cap || text.indexOf('\u0000') >= 0 then Left(GhProblem.Origin)
    else walk(text.split("\n", -1).toList, Cursor.start)

  private enum Section:
    case Origin, Branch, Other

  private final case class Cursor(section: Section, fetch: Option[String], push: Option[String])

  private object Cursor:
    val start: Cursor = Cursor(Section.Other, None, None)

  private def walk(lines: List[String], cursor: Cursor): Either[GhProblem, OriginUrls] =
    lines match
      case Nil =>
        cursor.fetch match
          case Some(url) => Right(OriginUrls(url, cursor.push))
          case None      => Left(GhProblem.Origin)
      case raw :: rest =>
        val line = if raw.endsWith("\r") then raw.dropRight(1) else raw
        step(line, cursor).flatMap(next => walk(rest, next))

  private def step(line: String, cursor: Cursor): Either[GhProblem, Cursor] =
    val trimmed = line.trim
    if trimmed.isEmpty || trimmed.startsWith("#") || trimmed.startsWith(";") then Right(cursor)
    else if trimmed.startsWith("[") then header(trimmed).map(section => cursor.copy(section = section))
    else key(trimmed, cursor)

  private def header(line: String): Either[GhProblem, Section] =
    val end = line.indexOf(']')
    if end < 1 then Left(GhProblem.Origin)
    else
      val body  = line.substring(1, end).trim
      val space = body.indexWhere(_.isWhitespace)
      val kind  = (if space < 0 then body else body.substring(0, space)).toLowerCase(Locale.ROOT)
      val rest  = if space < 0 then "" else body.substring(space).trim
      if kind == "url" || kind == "include" || kind == "includeif" || kind == "alias" then
        Left(GhProblem.NotAllowed)
      else if kind == "branch" then Right(Section.Branch)
      else if kind != "remote" then Right(Section.Other)
      else remoteName(rest).map(name => if name == "origin" then Section.Origin else Section.Other)

  private def remoteName(raw: String): Either[GhProblem, String] =
    if raw.length >= 2 && raw.startsWith("\"") && raw.endsWith("\"") && !raw.substring(1, raw.length - 1).contains('"')
    then Right(raw.substring(1, raw.length - 1))
    else if raw.length >= 2 && raw.startsWith("'") && raw.endsWith("'") then Right(raw.substring(1, raw.length - 1))
    else if raw.nonEmpty && raw.forall(char => char != '"' && char != '\'') then Right(raw)
    else Left(GhProblem.Origin)

  private def key(line: String, cursor: Cursor): Either[GhProblem, Cursor] =
    val shown = line.substring(0, commentCut(line)).trim
    val eq    = shown.indexOf('=')
    if eq <= 0 then Right(cursor)
    else
      val name  = shown.substring(0, eq).trim.toLowerCase(Locale.ROOT)
      val value = shown.substring(eq + 1).trim
      if redirected(name) then Left(GhProblem.NotAllowed)
      else
        cursor.section match
          case Section.Origin => originValue(name, value, cursor)
          case Section.Branch => branchValue(name, value, cursor)
          case Section.Other  => Right(cursor)

  private def redirected(name: String): Boolean =
    name == "insteadof" ||
      name == "pushinsteadof" ||
      name == "pushremote" ||
      name == "pushdefault" ||
      name == "sshcommand" ||
      name == "askpass" ||
      name == "proxy" ||
      name == "helper"

  private def originValue(name: String, value: String, cursor: Cursor): Either[GhProblem, Cursor] =
    unquote(value).flatMap { text =>
      name match
        case "url" =>
          cursor.fetch match
            case Some(_) => Left(GhProblem.Origin)
            case None    => Right(cursor.copy(fetch = Some(text)))
        case "pushurl" =>
          cursor.push match
            case Some(_) => Left(GhProblem.Origin)
            case None    => Right(cursor.copy(push = Some(text)))
        case "push" | "mirror" => Left(GhProblem.NotAllowed)
        case _                 => Right(cursor)
    }

  private def branchValue(name: String, value: String, cursor: Cursor): Either[GhProblem, Cursor] =
    if name != "remote" then Right(cursor)
    else
      unquote(value).flatMap { text =>
        if text == "origin" then Right(cursor) else Left(GhProblem.NotAllowed)
      }

  private def commentCut(line: String): Int =
    def loop(index: Int, quoted: Boolean): Int =
      if index >= line.length then line.length
      else if line.charAt(index) == '"' then loop(index + 1, !quoted)
      else if !quoted && (line.charAt(index) == '#' || line.charAt(index) == ';') &&
        (index == 0 || line.charAt(index - 1).isWhitespace)
      then index
      else loop(index + 1, quoted)
    loop(0, false)

  private def unquote(raw: String): Either[GhProblem, String] =
    if raw.startsWith("\"") then quoted(raw)
    else if raw.exists(char => char < ' ') then Left(GhProblem.Origin)
    else Right(raw)

  private def quoted(raw: String): Either[GhProblem, String] =
    if raw.length < 2 || !raw.endsWith("\"") then Left(GhProblem.Origin)
    else decode(raw.substring(1, raw.length - 1), 0, Nil)

  private def decode(body: String, index: Int, acc: List[Char]): Either[GhProblem, String] =
    if index >= body.length then Right(acc.reverse.mkString)
    else if body.charAt(index) != '\\' then decode(body, index + 1, body.charAt(index) :: acc)
    else if index + 1 >= body.length then Left(GhProblem.Origin)
    else
      body.charAt(index + 1) match
        case '\\' => decode(body, index + 2, '\\' :: acc)
        case '"'  => decode(body, index + 2, '"' :: acc)
        case 'n'  => decode(body, index + 2, '\n' :: acc)
        case 't'  => decode(body, index + 2, '\t' :: acc)
        case _    => Left(GhProblem.Origin)
end GitConfigUrl
