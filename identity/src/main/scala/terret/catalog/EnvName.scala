package terret.catalog

import scala.annotation.publicInBinary
import scala.quoted.*

import zio.json.JsonCodec

/** An environment variable an alias reads at request time. The value is not stored. */
opaque type EnvName = String

object EnvName:
  inline def apply(inline raw: String): EnvName = ${ EnvNameMacro.literal('raw) }

  def from(raw: String): Either[EnvReject, EnvName] =
    if raw.isEmpty then Left(EnvReject.Empty)
    else if accept(raw) then Right(trusted(raw))
    else Left(EnvReject.Illegal)

  extension (name: EnvName) def value: String = name

  given JsonCodec[EnvName] = textJson(raw => EnvName.from(raw).left.map(_.message), _.value)

  @publicInBinary private[terret] def trusted(raw: String): EnvName = raw

  private def accept(raw: String): Boolean =
    raw.length <= 128 &&
      (raw.head.isLetter || raw.head == '_') &&
      raw.forall(c => c.isLetterOrDigit || c == '_')
end EnvName

enum EnvReject:
  case Empty, Illegal

  def message: String = this match
    case Empty   => "environment name is empty"
    case Illegal => "environment name must be a shell variable"
end EnvReject

private object EnvNameMacro:
  def literal(raw: Expr[String])(using Quotes): Expr[EnvName] =
    import quotes.reflect.report
    raw.value match
      case None =>
        report.errorAndAbort("EnvName(...) takes a literal. Use EnvName.from at runtime.", raw)
      case Some(text) =>
        EnvName.from(text) match
          case Left(error) => report.errorAndAbort(error.message, raw)
          case Right(_)    => '{ EnvName.trusted(${ Expr(text) }) }
