package terret.grok

import zio.{Random, UIO, ZIO}

/** Why a string is not a per-command denial tag. */
enum TagError:
  case Shape

/** `terret:<command>:<nonce>`. The nonce is 32 hex characters. The command id is `[A-Za-z0-9_-]{1,64}`.
  *
  * The tag is embedded in a seatbelt message. The grammar excludes quotes, slashes, and whitespace, so a tag cannot
  * close the message string or add a rule.
  */
opaque type DenialTag = String

object DenialTag:
  def from(raw: String): Either[TagError, DenialTag] =
    raw.split(":", -1) match
      case Array(prefix, id, nonce) if prefix == Label && commandId(id) && hexNonce(nonce) => Right(raw)
      case _                                                                               => Left(TagError.Shape)

  /** A tag that is not routed. `profile` renders with it so the rule shape stays the one commands use. */
  val probe: DenialTag = trusted(s"$Label:probe:${"0" * NonceLength}")

  def mint(commandId: String): UIO[Option[DenialTag]] =
    if !validId(commandId) then ZIO.succeed(None)
    else
      Random.nextBytes(NonceLength / 2).map { bytes =>
        val nonce = bytes.foldLeft(new StringBuilder)((acc, byte) => acc.append(f"${byte & 0xff}%02x")).toString
        from(s"$Label:$commandId:$nonce").toOption
      }

  extension (tag: DenialTag) def text: String = tag

  private[grok] def trusted(raw: String): DenialTag = raw

  private val Label       = "terret"
  private val NonceLength = 32

  private def commandId(raw: String): Boolean =
    validId(raw)

  private def validId(raw: String): Boolean =
    raw.length >= 1 && raw.length <= 64 && raw.forall(idChar)

  private def idChar(ch: Char): Boolean =
    ch.isLetterOrDigit || ch == '_' || ch == '-'

  private def hexNonce(raw: String): Boolean =
    raw.length == NonceLength && raw.forall(hex)

  private def hex(ch: Char): Boolean =
    (ch >= '0' && ch <= '9') || (ch >= 'a' && ch <= 'f')
end DenialTag
