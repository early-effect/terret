package heddle.oauth.passkey

import heddle.crypto.P256Public
import zio.Chunk
import zio.json.*
import zio.json.ast.Json

/** Registration with WebAuthn's `none` attestation conveyance. No authenticator vendor trust is asserted. */
object RegistrationAttestation:
  enum Error:
    case ClientData, Challenge, Origin, Attestation, RpId, Flags, CredentialId, Key

  final case class Credential(id: Chunk[Byte], cose: Chunk[Byte])

  def client(encoded: String, challenge: String, origin: String): Either[Error, Unit] =
    for
      bytes <- B64.decode(encoded).left.map(_ => Error.ClientData)
      text  <- B64.utf8(bytes).left.map(_ => Error.ClientData)
      data  <- text.fromJson[Json.Obj].left.map(_ => Error.ClientData)
      _     <- Either.cond(
        data.fields.map(_._1).distinct.size == data.fields.size &&
          data.get("type").contains(Json.Str("webauthn.create")) &&
          data.get("crossOrigin").forall(_ == Json.Bool(false)) && data.get("topOrigin").isEmpty,
        (),
        Error.ClientData,
      )
      _ <- Either.cond(data.get("challenge").contains(Json.Str(B64.encode(B64.utf8(challenge)))), (), Error.Challenge)
      _ <- Either.cond(data.get("origin").contains(Json.Str(origin)), (), Error.Origin)
    yield ()

  def credential(
      attestation: String,
      rawId: String,
      rpHash: Chunk[Byte],
      verification: UserVerification,
  ): Either[Error, Credential] =
    for
      id    <- B64.decode(rawId).left.map(_ => Error.CredentialId)
      bytes <- B64.decode(attestation).left.map(_ => Error.Attestation)
      data  <- Cbor.decode(bytes).left.map(_ => Error.Attestation)
      auth  <- authenticator(data)
      _     <- Either.cond(B64.same(rpHash, auth.take(32)), (), Error.RpId)
      flags <- auth.lift(32).map(_ & 0xff).toRight(Error.Flags)
      _     <- Either.cond(
        (flags & 0x41) == 0x41 &&
          (verification == UserVerification.Preferred || (flags & 0x04) != 0) &&
          ((flags & 0x10) == 0 || (flags & 0x08) != 0),
        (),
        Error.Flags,
      )
      // RP hash, flags, counter, and AAGUID occupy the first 53 bytes.
      high <- auth.lift(53).toRight(Error.CredentialId)
      low  <- auth.lift(54).toRight(Error.CredentialId)
      length = ((high & 0xff) << 8) | (low & 0xff)
      end    = 55 + length
      _ <- Either.cond(
        length > 0 && length <= 1023 && end < auth.length && B64.same(id, auth.slice(55, end)),
        (),
        Error.CredentialId,
      )
      cose <- credentialKey(auth.drop(end), hasExtensions = (flags & 0x80) != 0)
      key  <- CoseKey.p256(cose).left.map(_ => Error.Key)
      _    <- Either.cond(onCurve(key), (), Error.Key)
    yield Credential(id, cose)

  private def authenticator(data: Cbor.Value): Either[Error, Chunk[Byte]] = data match
    case Cbor.Value.Pairs(pairs) if pairs.size == 3 =>
      def field(name: String): Option[Cbor.Value] = pairs.collectFirst { case (Cbor.Value.Text(`name`), value) =>
        value
      }
      (field("fmt"), field("attStmt"), field("authData")) match
        case (Some(Cbor.Value.Text("none")), Some(Cbor.Value.Pairs(statement)), Some(Cbor.Value.Bytes(auth)))
            if statement.isEmpty =>
          Right(auth)
        case _ => Left(Error.Attestation)
    case _ => Left(Error.Attestation)

  private def credentialKey(bytes: Chunk[Byte], hasExtensions: Boolean): Either[Error, Chunk[Byte]] =
    def es256(key: Chunk[Byte]): Boolean = Cbor.decode(key) match
      case Right(Cbor.Value.Pairs(pairs)) =>
        pairs.contains((Cbor.Value.UInt(CoseKey.Alg), Cbor.Value.NInt(CoseKey.AlgEs256)))
      case _ => false

    if !hasExtensions then Either.cond(es256(bytes), bytes, Error.Key)
    else
      // The credential public key and extension map are adjacent CBOR values with no length delimiter.
      (1 until math.min(bytes.length, 513)).iterator
        .find { end =>
          es256(bytes.take(end)) && (Cbor.decode(bytes.drop(end)) match
            case Right(Cbor.Value.Pairs(_)) => true
            case _                          => false)
        }
        .map(bytes.take)
        .toRight(Error.Key)
  end credentialKey

  private val prime = BigInt("ffffffff00000001000000000000000000000000ffffffffffffffffffffffff", 16)
  private val b     = BigInt("5ac635d8aa3a93e7b3ebbd55769886bc651d06b0cc53b0f63bce3c3e27d2604b", 16)

  private def onCurve(key: P256Public): Boolean =
    val x = BigInt(1, key.x.toArray)
    val y = BigInt(1, key.y.toArray)
    x < prime && y < prime && (y * y - (x * x * x - 3 * x + b)).mod(prime) == 0
end RegistrationAttestation
