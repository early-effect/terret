package terret.app.watch

import ascent.dom.*
import zio.{Clock, IO, UIO, ZIO}

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64
import java.util.concurrent.TimeUnit
import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal
import scala.scalajs.js.typedarray.ArrayBuffer
import scala.util.Try

private[watch] enum EnrollmentFailure:
  case Unsupported, Cancelled, Creation, Duplicate, OriginsMissing, Origin, Expired, Invalid, Unavailable
  case Approval(error: ApprovalError)

  def message: String = this match
    case Unsupported     => "Passkey enrollment requires a secure browser with WebAuthn support."
    case Cancelled       => "Passkey enrollment was cancelled or timed out."
    case Creation        => "This device could not create a discoverable passkey. Try another device."
    case Duplicate       => "This passkey is already enrolled. Use a different authenticator."
    case OriginsMissing  => "Passkey enrollment is disabled until an allowed origin is configured."
    case Origin          => "This address is not allowed to enroll passkeys."
    case Expired         => "Passkey enrollment expired. Start again."
    case Invalid         => "The server could not verify the new passkey."
    case Unavailable     => "Passkey enrollment could not finish. Check the watch page before retrying."
    case Approval(error) => s"Existing passkey approval failed. ${error.message}"
end EnrollmentFailure

private[watch] trait CreateOptions extends CredentialCreationOptions:
  val publicKey: PublicKeyCredentialCreationOptions

private[watch] trait CreatedCredential extends js.Object:
  val `type`: js.UndefOr[String]
  val rawId: js.UndefOr[ArrayBuffer]
  val response: js.UndefOr[AttestationResult]

private[watch] trait AttestationResult extends js.Object:
  val clientDataJSON: js.UndefOr[ArrayBuffer]
  val attestationObject: js.UndefOr[ArrayBuffer]

private[watch] trait CreationBrowser:
  def supported: Boolean
  def create(options: CreateOptions): js.Promise[CreatedCredential | Null]

private[watch] object CreationBrowser:
  val live: CreationBrowser = new CreationBrowser:
    def supported: Boolean =
      js.special.strictEquals(js.Dynamic.global.window.isSecureContext, true) &&
        js.typeOf(js.Dynamic.global.window.PublicKeyCredential) == "function" &&
        js.typeOf(js.Dynamic.global.window.AbortController) == "function" &&
        js.typeOf(js.Dynamic.global.window.navigator.credentials) != "undefined" &&
        js.typeOf(js.Dynamic.global.window.navigator.credentials.create) == "function"
    def create(options: CreateOptions): js.Promise[CreatedCredential | Null] = Credentials.create(options)

  @js.native
  @JSGlobal("window.navigator.credentials")
  private object Credentials extends js.Object:
    def create(options: CreateOptions): js.Promise[CreatedCredential | Null] = js.native
end CreationBrowser

private[watch] final class EnrollPasskey(creation: CreationBrowser, approval: Approval):
  import EnrollmentFailure.{Approval as ApprovalFailed, *}
  import EnrollPasskey.*

  def enroll(csrf: String, open: () => Boolean, confirming: UIO[Unit]): IO[EnrollmentFailure, Unit] =
    for
      supported <- ZIO.attempt(creation.supported).mapError(_ => Unsupported)
      _         <- ZIO.fail(Unsupported).unless(supported)
      started   <- post(Begin, form("csrf" -> csrf), open)
      _         <- ZIO.fail(refused(started.body)).unless(started.status == 200)
      options   <- ZIO.fromEither(decode(started.body))
      result    <- create(options, open)
      body = form(
        "csrf"              -> csrf,
        "challenge"         -> options.challenge,
        "credentialId"      -> result.id,
        "clientDataJSON"    -> result.clientData,
        "attestationObject" -> result.attestation,
      )
      unsigned  <- post(Complete, body, open)
      completed <-
        if unsigned.status == 403 && Approval.errorCode(unsigned.body).contains("approval_required") then
          confirming *> approval
            .retry(Complete, body, unsigned.body, open, options.excluded)
            .mapError(ApprovalFailed(_))
            .flatMap { reply =>
              ZIO
                .fail(ApprovalFailed(Approval.refusal(reply.body)))
                .when(reply.status == 403 && Approval.errorCode(reply.body).exists(_.startsWith("step_up_")))
                .as(reply)
            }
        else ZIO.succeed(unsigned)
      _ <- ZIO.fail(refused(completed.body)).unless(completed.status == 200)
      _ <- ZIO
        .fail(Invalid)
        .unless(
          Try(js.special.strictEquals(js.JSON.parse(completed.body).selectDynamic("enrolled"), true)).getOrElse(false)
        )
    yield ()

  private def post(url: String, encoded: String, open: () => Boolean): IO[EnrollmentFailure, Reply] =
    approval.post(url, encoded, None, open).mapError(_ => Unavailable)

  private def create(options: Options, open: () => Boolean): IO[EnrollmentFailure, Encoded] =
    ZIO.scoped {
      for
        controller <- ZIO.acquireRelease(ZIO.attempt(new AbortController()).mapError(_ => Unsupported))(c =>
          ZIO.succeed(c.abort())
        )
        now <- Clock.currentTime(TimeUnit.MILLISECONDS)
        remaining = options.expiresAt - now
        _       <- ZIO.fail(Expired).when(remaining <= 0)
        request <- ZIO
          .attempt(creationOptions(options, controller.signal, math.min(remaining, 120000L).toInt))
          .mapError(_ => Invalid)
        raw        <- Approval.promise(creation.create(request), Creation, open, Some(creationError))
        credential <- ZIO.fromOption(Option(raw).filterNot(js.isUndefined(_))).orElseFail(Cancelled)
        result     <- ZIO.attempt(encode(credential)).mapError(_ => Invalid).flatMap(ZIO.fromEither(_))
      yield result
    }
end EnrollPasskey

private[watch] object EnrollPasskey:
  import EnrollmentFailure.{Approval as _, *}

  private val Begin      = "/watch/passkeys/begin"
  private val Complete   = "/watch/passkeys/complete"
  private val HandleSize = 32
  private val Base64Url  = "[A-Za-z0-9_-]+".r
  private val Uuid       = "[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}".r

  private final case class Encoded(id: String, clientData: String, attestation: String)
  private final case class Options(
      challenge: String,
      expiresAt: Long,
      rp: String,
      uv: Verification,
      handle: Vector[Byte],
      excluded: Vector[Vector[Byte]],
  )

  private def creationOptions(options: Options, abort: AbortSignal, waitMillis: Int): CreateOptions =
    val relyingParty = new PublicKeyCredentialRpEntity:
      name = "Terret Watch"
      id = options.rp
    val owner = new PublicKeyCredentialUserEntity:
      name = "Terret owner"
      displayName = "Terret owner"
      id = Approval.bytes(options.handle).buffer
    val es256 = new PublicKeyCredentialParameters:
      `type` = "public-key"
      alg = -7
    val selection = new AuthenticatorSelectionCriteria:
      residentKey = "required"
      requireResidentKey = true
      userVerification = options.uv.wire
    val exclusions = options.excluded.map(Approval.descriptor)
    val key        = new PublicKeyCredentialCreationOptions:
      rp = relyingParty
      user = owner
      challenge = Approval.bytes(options.challenge.getBytes(UTF_8).toVector).buffer
      pubKeyCredParams = js.Array(es256)
      timeout = waitMillis
      excludeCredentials = js.Array(exclusions*)
      authenticatorSelection = selection
      attestation = "none"
    new CreateOptions:
      val publicKey = key
      signal = abort

  private def form(fields: (String, String)*): String =
    val params = new URLSearchParams()
    fields.foreach((key, value) => params.append(key, value))
    params.toString

  private def decode(text: String): Either[EnrollmentFailure, Options] =
    Try {
      val value                                   = js.JSON.parse(text)
      def string(raw: js.Dynamic): Option[String] = Option.when(js.typeOf(raw) == "string")(raw.toString)
      def binary(raw: js.Dynamic, max: Int): Option[Vector[Byte]] =
        string(raw)
          .filter(s => s.length <= ((max + 2) / 3) * 4 && Base64Url.matches(s))
          .flatMap(s => Try(Base64.getUrlDecoder.decode(s).toVector).toOption)
          .filter(b => b.nonEmpty && b.length <= max)
      val expires  = value.selectDynamic("expiresAt")
      val list     = value.selectDynamic("excludeCredentials")
      val excluded = Option
        .when(js.Array.isArray(list))(list.selectDynamic("length").toString.toInt)
        .filter(_ <= 256)
        .flatMap { size =>
          val ids = Vector.tabulate(size)(i => binary(list.selectDynamic(i.toString), 1023))
          Option.when(ids.forall(_.nonEmpty))(ids.flatten)
        }
      for
        id     <- string(value.selectDynamic("challenge")).filter(Uuid.matches)
        expiry <- Option
          .when(js.typeOf(expires) == "number")(expires.toString.toDoubleOption)
          .flatten
          .filter(n => n > 0 && n <= 9007199254740991d && n == math.floor(n))
        rp <- string(value.selectDynamic("rpId")).filter(_.matches("[A-Za-z0-9.-]+"))
        uv <- string(value.selectDynamic("userVerification")).flatMap {
          case "required"  => Some(Verification.Required)
          case "preferred" => Some(Verification.Preferred)
          case _           => None
        }
        handle <- binary(value.selectDynamic("userHandle"), HandleSize).filter(_.size == HandleSize)
        ids    <- excluded
      yield Options(id, expiry.toLong, rp, uv, handle, ids)
    }.toOption.flatten.toRight(Invalid)

  private def encode(credential: CreatedCredential): Either[EnrollmentFailure, Encoded] =
    for
      _        <- Either.cond(credential.`type`.contains("public-key"), (), Invalid)
      response <- credential.response.toOption.flatMap(Option(_)).toRight(Invalid)
      id       <- Approval.buffer(credential.rawId).left.map(_ => Invalid)
      client   <- Approval.buffer(response.clientDataJSON).left.map(_ => Invalid)
      attested <- Approval.buffer(response.attestationObject).left.map(_ => Invalid)
    yield Encoded(Approval.base64(id), Approval.base64(client), Approval.base64(attested))

  private def refused(body: String): EnrollmentFailure = Approval.errorCode(body) match
    case Some("registration_origins_missing")                           => OriginsMissing
    case Some("registration_origin_denied")                             => Origin
    case Some("registration_expired" | "registration_challenge_denied") => Expired
    case Some("registration_duplicate")                                 => Duplicate
    case Some("registration_invalid")                                   => Invalid
    case _                                                              => Unavailable

  private def creationError(raw: Any): EnrollmentFailure =
    raw match
      case error: DOMException =>
        error.name match
          case "AbortError" | "NotAllowedError" => Cancelled
          case "InvalidStateError"              => Duplicate
          case "NotSupportedError"              => Unsupported
          case _                                => Creation
      case _ => Creation
end EnrollPasskey
