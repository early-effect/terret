package terret.github

import java.util.Locale

/** Repositories a gh tool may name.
  *
  * The owner is `early-effect`. The name is the session origin's repository, lowercased. A slug cannot change the host,
  * add a query, or be read as a git option.
  */
private[github] object AllowedRepo:
  val Owner: String = "early-effect"

  def accept(owner: String, name: String): Either[GhProblem, GhCoordinates] =
    val keptOwner = owner.toLowerCase(Locale.ROOT)
    val keptName  = name.toLowerCase(Locale.ROOT)
    if keptOwner == Owner && slug(keptName) then Right(GhCoordinates(Owner, keptName))
    else if slug(keptOwner) && slug(keptName) then Left(GhProblem.NotAllowed)
    else Left(GhProblem.Origin)

  private def slug(raw: String): Boolean =
    raw.nonEmpty &&
      raw.length <= 100 &&
      raw != "." &&
      raw != ".." &&
      !raw.contains("..") &&
      !raw.startsWith("-") &&
      !raw.startsWith(".") &&
      !raw.endsWith(".") &&
      raw.forall(ascii)

  private def ascii(char: Char): Boolean =
    char.isDigit || (char >= 'a' && char <= 'z') || char == '-' || char == '_' || char == '.'
end AllowedRepo
