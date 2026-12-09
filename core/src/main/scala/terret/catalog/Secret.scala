package terret.catalog

import terret.redact.Redact

/** An upstream bearer token. Printing it yields a fixed redaction, not the token. */
final class Secret private (private val raw: String):
  /** The token an upstream `Authorization` header carries. */
  def wire: String = raw

  override def toString: String = Redact.Token

  override def equals(other: Any): Boolean = other match
    case that: Secret => raw == that.raw
    case _            => false

  override def hashCode: Int = raw.hashCode
end Secret

object Secret:
  def from(raw: String): Either[SecretReject, Secret] =
    if raw.isEmpty then Left(SecretReject.Empty)
    else if raw.exists(c => c.isWhitespace || c < ' ' || c > 126) then Left(SecretReject.Illegal)
    else Right(new Secret(raw))

enum SecretReject:
  case Empty, Illegal
