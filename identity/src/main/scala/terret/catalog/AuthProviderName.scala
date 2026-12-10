package terret.catalog

import scala.annotation.publicInBinary
import scala.quoted.*

import zio.json.JsonCodec

/** The name of a token command. Several aliases can share one. */
opaque type AuthProviderName = String

object AuthProviderName:
  inline def apply(inline raw: String): AuthProviderName = ${ AuthProviderNameMacro.literal('raw) }

  def from(raw: String): Either[AuthProviderReject, AuthProviderName] =
    if raw.isEmpty then Left(AuthProviderReject.Empty)
    else if accept(raw) then Right(trusted(raw))
    else Left(AuthProviderReject.Illegal)

  extension (name: AuthProviderName) def value: String = name

  given JsonCodec[AuthProviderName] = textJson(raw => AuthProviderName.from(raw).left.map(_.message), _.value)

  @publicInBinary private[terret] def trusted(raw: String): AuthProviderName = raw

  private def accept(raw: String): Boolean =
    raw.length <= 128 &&
      raw.head.isLetterOrDigit &&
      raw.forall(c => c.isLetterOrDigit || c == '-' || c == '_' || c == '.')
end AuthProviderName

enum AuthProviderReject:
  case Empty, Illegal

  def message: String = this match
    case Empty   => "auth provider name is empty"
    case Illegal => "auth provider name must be one segment"
end AuthProviderReject

private object AuthProviderNameMacro:
  def literal(raw: Expr[String])(using Quotes): Expr[AuthProviderName] =
    import quotes.reflect.report
    raw.value match
      case None =>
        report.errorAndAbort("AuthProviderName(...) takes a literal. Use AuthProviderName.from at runtime.", raw)
      case Some(text) =>
        AuthProviderName.from(text) match
          case Left(error) => report.errorAndAbort(error.message, raw)
          case Right(_)    => '{ AuthProviderName.trusted(${ Expr(text) }) }
