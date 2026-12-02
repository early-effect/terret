package terret.mcp

import heddle.mcp.Mcp
import heddle.mcp.approval.{ChallengeStore, StepUp}
import heddle.mcp.protocol.{ClientRequest, Message, RequestId, ToolName}
import heddle.crypto.{Digest, P256}
import heddle.oauth.passkey.{PasskeyPolicy, PasskeyStore, PasskeyStoreError, Passkeys, UserVerification}
import zio.json.*
import zio.json.ast.Json
import zio.{Chunk, IO, ZIO, ZLayer}

import java.math.BigInteger
import java.nio.charset.StandardCharsets
import java.security.interfaces.{ECPrivateKey, ECPublicKey}
import java.security.spec.ECGenParameterSpec
import java.security.{KeyPairGenerator, MessageDigest, Signature}
import scala.util.Try

/** Real ES256 assertions for tests. The same key is registered into each memory store the suite builds. Count 0 may
  * repeat, so the automatic client stays at 0. There is no bypass in the server.
  */
private[mcp] object StepUpSupport:
  val rpId            = "localhost"
  val origin          = "http://localhost"
  val policy          = PasskeyPolicy(rpId, Set(origin), UserVerification.Required)
  val id: Chunk[Byte] = Chunk(1.toByte)

  enum Fault:
    case Key
    case Sign(kind: String)
    case Der
    case Store(error: PasskeyStoreError)

  def present: ZLayer[Any, Nothing, StepUp.Env & PasskeyStore] =
    parts >+> Passkeys.verifier(policy)

  def registered: ZLayer[Any, Nothing, StepUp.Env & PasskeyStore] =
    registeredWithPolicy(policy)

  /** Key generation is a fixed fixture. A failure here indicates a broken fixture. */
  def registeredWithPolicy(verifierPolicy: PasskeyPolicy): ZLayer[Any, Nothing, StepUp.Env & PasskeyStore] =
    (parts >+> Passkeys.verifier(verifierPolicy)) >+>
      ZLayer.fromZIO(register.mapError(fault => new IllegalStateException(fault.toString)).orDie)

  def file(path: String): ZLayer[Any, Fault, StepUp.Env & PasskeyStore] =
    val store = PasskeyStore.file(path).mapError(Fault.Store(_))
    (store ++ P256.live ++ Digest.live ++ ChallengeStore.memory) >+> Passkeys.verifier(policy)

  def register: ZIO[PasskeyStore, Fault, Unit] =
    ZIO.fromEither(generated).flatMap { key =>
      ZIO.serviceWithZIO[PasskeyStore](_.register(id, key.cose, None)).mapError(Fault.Store(_))
    }

  def assertion(challenge: String): IO[Fault, Json] =
    signed(challenge, 0L).map(_.assertion)

  def meta(challenge: String, assertion: Json): Json.Obj =
    Json.Obj(StepUp.MetaKey -> Json.Obj("challenge" -> Json.Str(challenge), "assertion" -> assertion))

  def challengeOf(body: Json.Obj): Option[String] =
    body.get("structuredContent") match
      case Some(content: Json.Obj) =>
        (content.get("error"), content.get("challenge")) match
          case (Some(Json.Str(StepUp.ApprovalRequired)), Some(Json.Str(challenge))) if challenge.nonEmpty =>
            Some(challenge)
          case _ => None
      case _ => None

  def codeOf(body: Json.Obj): Option[String] =
    body.get("structuredContent") match
      case Some(content: Json.Obj) =>
        content.get("error") match
          case Some(Json.Str(code)) => Some(code)
          case _                    => None
      case _ => None

  def exchange[R <: StepUp.Env, A: JsonEncoder](
      mcp: Mcp[R],
      name: String,
      args: A,
      id: Long,
  ): ZIO[R, String, Json.Obj] =
    for
      encoded <- ZIO.fromEither(asObj(args))
      tool    <- ZIO.fromEither(ToolName.from(name)).mapError(_ => name)
      first   <- send(mcp, tool, encoded, id, Json.Obj())
      result  <- challengeOf(first) match
        case None            => ZIO.succeed(first)
        case Some(challenge) =>
          assertion(challenge).mapError(_.toString).flatMap { signed =>
            send(mcp, tool, encoded, id + 1, meta(challenge, signed))
          }
    yield result

  def send[R <: StepUp.Env](
      mcp: Mcp[R],
      tool: ToolName,
      args: Json.Obj,
      id: Long,
      extra: Json.Obj,
  ): ZIO[R, String, Json.Obj] =
    mcp.handle(Message.stateless(RequestId.Num(id), ClientRequest.CallTool(tool, args, extra)).json).flatMap { json =>
      ZIO.fromOption(json).orElseFail("no response").flatMap { body =>
        ZIO.fromEither(Message.decode(body).left.map(_.json.toJson)).flatMap {
          case Message.Result(_, found) => ZIO.succeed(found)
          case other                    => ZIO.fail(other.json.toJson)
        }
      }
    }

  final case class Signed(assertion: Json, raw: Chunk[Byte])

  def signed(challenge: String, count: Long): IO[Fault, Signed] =
    ZIO.fromEither(generated).flatMap { key =>
      ZIO
        .attempt {
          val hash    = sha256(utf8(rpId))
          val auth    = hash ++ Chunk(0x05.toByte) ++ countBytes(count)
          val client  = clientJson(challenge)
          val payload = (auth ++ sha256(client)).toArray
          val signer  = Signature.getInstance("SHA256withECDSA")
          signer.initSign(key.priv)
          signer.update(payload)
          (auth, client, signer.sign())
        }
        .mapError(error => Fault.Sign(error.getClass.getName))
        .flatMap { (auth, client, der) =>
          rawRs(Chunk.fromArray(der)) match
            case None      => ZIO.fail(Fault.Der)
            case Some(raw) =>
              ZIO.succeed(Signed(assertionJson(id, auth, client, raw), raw))
        }
    }

  def forged(row: Signed): Option[Json] =
    val last = row.raw.length - 1
    row.raw.lift(last).map { byte =>
      val flipped = row.raw.updated(last, (byte ^ 1).toByte)
      replaceSig(row.assertion, flipped)
    }

  private val parts =
    PasskeyStore.memory ++ P256.live ++ Digest.live ++ ChallengeStore.memory

  private final case class KeyMaterial(cose: Chunk[Byte], priv: ECPrivateKey)

  private lazy val generated: Either[Fault, KeyMaterial] =
    Try {
      val gen = KeyPairGenerator.getInstance("EC")
      gen.initialize(new ECGenParameterSpec("secp256r1"))
      gen.generateKeyPair()
    }.toEither.left.map(error => Fault.Sign(error.getClass.getName)).flatMap { pair =>
      (pair.getPublic, pair.getPrivate) match
        case (pub: ECPublicKey, priv: ECPrivateKey) =>
          (coord(pub.getW.getAffineX), coord(pub.getW.getAffineY)) match
            case (Some(x), Some(y)) => Right(KeyMaterial(cose(x, y), priv))
            case _                  => Left(Fault.Key)
        case _ => Left(Fault.Key)
    }

  private def asObj[A: JsonEncoder](value: A): Either[String, Json.Obj] =
    value.toJsonAST.flatMap {
      case obj: Json.Obj => Right(obj)
      case other         => Left(other.toJson)
    }

  private def replaceSig(assertion: Json, raw: Chunk[Byte]): Json =
    assertion match
      case obj: Json.Obj =>
        Json.Obj(obj.fields.map { (key, value) =>
          if key == "signature" then key -> Json.Str(b64(raw)) else key -> value
        })
      case other => other

  private def assertionJson(id: Chunk[Byte], auth: Chunk[Byte], client: Chunk[Byte], sig: Chunk[Byte]): Json =
    Json.Obj(
      "credentialId"      -> Json.Str(b64(id)),
      "authenticatorData" -> Json.Str(b64(auth)),
      "clientDataJSON"    -> Json.Str(b64(client)),
      "signature"         -> Json.Str(b64(sig)),
    )

  private def clientJson(challenge: String): Chunk[Byte] =
    val encoded =
      java.util.Base64.getUrlEncoder.withoutPadding.encodeToString(challenge.getBytes(StandardCharsets.UTF_8))
    utf8(s"""{"type":"webauthn.get","challenge":"$encoded","origin":"$origin"}""")

  private def cose(x: Chunk[Byte], y: Chunk[Byte]): Chunk[Byte] =
    Chunk(0xa5.toByte, 0x01, 0x02, 0x03, 0x26, 0x20, 0x01, 0x21, 0x58, 32.toByte) ++ x ++
      Chunk(0x22, 0x58, 32.toByte) ++ y

  private def countBytes(count: Long): Chunk[Byte] =
    Chunk(
      ((count >>> 24) & 0xff).toByte,
      ((count >>> 16) & 0xff).toByte,
      ((count >>> 8) & 0xff).toByte,
      (count & 0xff).toByte,
    )

  private def sha256(bytes: Chunk[Byte]): Chunk[Byte] =
    Chunk.fromArray(MessageDigest.getInstance("SHA-256").digest(bytes.toArray))

  private def utf8(text: String): Chunk[Byte] =
    Chunk.fromArray(text.getBytes(StandardCharsets.UTF_8))

  private def b64(bytes: Chunk[Byte]): String =
    java.util.Base64.getUrlEncoder.withoutPadding.encodeToString(bytes.toArray)

  private def coord(n: BigInteger): Option[Chunk[Byte]] =
    val raw = Chunk.fromArray(n.toByteArray)
    val mag = if raw.lift(0).contains(0.toByte) && raw.length > 1 then raw.drop(1) else raw
    if mag.length > 32 then None else Some(Chunk.fill(32 - mag.length)(0.toByte) ++ mag)

  private def rawRs(der: Chunk[Byte]): Option[Chunk[Byte]] =
    (der.lift(0), der.lift(1)) match
      case (Some(tag), Some(len)) if (tag & 0xff) == 0x30 =>
        val body = len & 0xff
        if body >= 128 || body != der.length - 2 then None
        else
          integer(der, 2).flatMap { (r, at) =>
            integer(der, at).flatMap { (s, end) =>
              if end != der.length then None
              else pad32(r).flatMap(left => pad32(s).map(right => left ++ right))
            }
          }
      case _ => None

  private def integer(der: Chunk[Byte], i: Int): Option[(Chunk[Byte], Int)] =
    der.lift(i).zip(der.lift(i + 1)) match
      case Some((tag, len)) if (tag & 0xff) == 0x02 =>
        val n     = len & 0xff
        val start = i + 2
        val end   = start + n
        if n >= 128 || end > der.length then None
        else Some((der.slice(start, end), end))
      case _ => None

  private def pad32(mag: Chunk[Byte]): Option[Chunk[Byte]] =
    val stripped = mag.dropWhile(_ == 0)
    if stripped.length > 32 then None
    else Some(Chunk.fill(32 - stripped.length)(0.toByte) ++ stripped)
end StepUpSupport
