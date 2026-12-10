package terret.catalog

import zio.json.JsonCodec

/** An upstream bearer token. Printing it yields a fixed redaction, not the token. */
final class Secret private (private val raw: String):
  /** The token an upstream `Authorization` header carries. */
  def wire: String = raw

  override def toString: String = Secret.Redacted

  override def equals(other: Any): Boolean = other match
    case that: Secret => raw == that.raw
    case _            => false

  override def hashCode: Int = raw.hashCode
end Secret

object Secret:
  val Redacted: String = "[redacted]"

  def from(raw: String): Either[SecretReject, Secret] =
    if raw.isEmpty then Left(SecretReject.Empty)
    else if raw.exists(c => c.isWhitespace || c < ' ' || c > 126) then Left(SecretReject.Illegal)
    else Right(new Secret(raw))

  given JsonCodec[Secret] =
    JsonCodec.string.transformOrFail(
      raw => Secret.from(raw).left.map(_.message),
      _.wire,
    )
end Secret

enum SecretReject:
  case Empty, Illegal

  def message: String = this match
    case Empty   => "secret is empty"
    case Illegal => "secret must be one visible token"
end SecretReject
