package terret.github

import java.util.Locale

/** A git object id. Anything else is refused, so command output is not treated as a sha. */
object Sha:
  def check(raw: String): Either[GhProblem, String] =
    val text = raw.trim.toLowerCase(Locale.ROOT)
    if hex(text) then Right(text) else Left(GhProblem.Sha)

  private def hex(text: String): Boolean =
    (text.length == 40 || text.length == 64) && text.forall(digit)

  private def digit(char: Char): Boolean =
    char.isDigit || (char >= 'a' && char <= 'f')
end Sha
