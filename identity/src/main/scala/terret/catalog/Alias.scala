package terret.catalog

import scala.annotation.publicInBinary
import scala.quoted.*

import zio.json.JsonCodec

/** One picker segment. `drive` and `run` are route words, so they are not aliases. */
opaque type Alias = String

object Alias:
  inline def apply(inline raw: String): Alias = ${ AliasMacro.literal('raw) }

  def from(raw: String): Either[AliasReject, Alias] =
    if raw.isEmpty then Left(AliasReject.Empty)
    else if accept(raw) then Right(trusted(raw))
    else Left(AliasReject.Illegal)

  extension (alias: Alias) def value: String = alias

  given JsonCodec[Alias] = textJson(raw => Alias.from(raw).left.map(_.message), _.value)

  @publicInBinary private[terret] def trusted(raw: String): Alias = raw

  private[catalog] def accept(raw: String): Boolean =
    raw.nonEmpty &&
      raw.length <= 128 &&
      raw != "drive" &&
      raw != "run" &&
      raw.head.isLetterOrDigit &&
      raw.forall(c => c.isLetterOrDigit || c == '-' || c == '_' || c == '.')
end Alias

enum AliasReject:
  case Empty, Illegal

  def message: String = this match
    case Empty   => "alias is empty"
    case Illegal => "alias must be one segment and not a route word"
end AliasReject

private object AliasMacro:
  def literal(raw: Expr[String])(using Quotes): Expr[Alias] =
    import quotes.reflect.report
    raw.value match
      case None       => report.errorAndAbort("Alias(...) takes a literal. Use Alias.from at runtime.", raw)
      case Some(text) =>
        Alias.from(text) match
          case Left(error) => report.errorAndAbort(error.message, raw)
          case Right(_)    => '{ Alias.trusted(${ Expr(text) }) }
