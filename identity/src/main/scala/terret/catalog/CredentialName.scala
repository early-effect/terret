package terret.catalog

import scala.annotation.publicInBinary
import scala.quoted.*

import zio.json.JsonCodec

/** The name of a secret. The catalog row stores this, not the secret. */
opaque type CredentialName = String

object CredentialName:
  inline def apply(inline raw: String): CredentialName = ${ CredentialNameMacro.literal('raw) }

  def from(raw: String): Either[CredentialReject, CredentialName] =
    if raw.isEmpty then Left(CredentialReject.Empty)
    else if accept(raw) then Right(trusted(raw))
    else Left(CredentialReject.Illegal)

  extension (name: CredentialName) def value: String = name

  given JsonCodec[CredentialName] = textJson(raw => CredentialName.from(raw).left.map(_.message), _.value)

  @publicInBinary private[terret] def trusted(raw: String): CredentialName = raw

  private def accept(raw: String): Boolean =
    raw.nonEmpty &&
      raw.length <= 128 &&
      raw.head.isLetterOrDigit &&
      raw.forall(c => c.isLetterOrDigit || c == '-' || c == '_' || c == '.')
end CredentialName

enum CredentialReject:
  case Empty, Illegal

  def message: String = this match
    case Empty   => "credential name is empty"
    case Illegal => "credential name must be one segment"
end CredentialReject

private object CredentialNameMacro:
  def literal(raw: Expr[String])(using Quotes): Expr[CredentialName] =
    import quotes.reflect.report
    raw.value match
      case None =>
        report.errorAndAbort("CredentialName(...) takes a literal. Use CredentialName.from at runtime.", raw)
      case Some(text) =>
        CredentialName.from(text) match
          case Left(error) => report.errorAndAbort(error.message, raw)
          case Right(_)    => '{ CredentialName.trusted(${ Expr(text) }) }
