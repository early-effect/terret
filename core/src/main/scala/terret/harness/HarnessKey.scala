package terret.harness

import scala.annotation.publicInBinary
import scala.quoted.*

opaque type HarnessKey = String

object HarnessKey:
  private val Syntax = "[a-z][a-z0-9-]{0,63}".r

  inline def apply(inline raw: String): HarnessKey = ${ HarnessKeyMacro.literal('raw) }

  def from(raw: String): Either[HarnessKeyError, HarnessKey] =
    if raw.length <= 64 && Syntax.matches(raw) then Right(trusted(raw))
    else Left(HarnessKeyError.Invalid)

  extension (key: HarnessKey) def value: String = key

  @publicInBinary private[harness] def trusted(raw: String): HarnessKey = raw
end HarnessKey

enum HarnessKeyError:
  case Invalid

private object HarnessKeyMacro:
  def literal(raw: Expr[String])(using Quotes): Expr[HarnessKey] =
    import quotes.reflect.report
    raw.value match
      case None       => report.errorAndAbort("HarnessKey(...) takes a literal. Use HarnessKey.from at runtime.", raw)
      case Some(text) =>
        HarnessKey.from(text) match
          case Left(HarnessKeyError.Invalid) =>
            report.errorAndAbort(
              "A harness key uses 1 to 64 lowercase ASCII letters, digits, or hyphens and starts with a letter.",
              raw,
            )
          case Right(_) => '{ HarnessKey.trusted(${ Expr(text) }) }
