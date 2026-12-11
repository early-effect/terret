package terret.app.watch

import ascent.dom.*
import zio.{Clock, IO, ZIO}

import java.nio.charset.StandardCharsets
import java.util.Base64
import java.util.concurrent.TimeUnit
import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal
import scala.scalajs.js.typedarray.{ArrayBuffer, Uint8Array}

private[watch] enum ApprovalError:
  case Unsupported, NoCredential, Cancelled, Expired, Malformed, Network, Refused, UnsafeTarget
  case Stated(words: String)

  def message: String = this match
    case Unsupported   => "This browser does not support passkey approval."
    case NoCredential  => "No enrolled discoverable passkey was available."
    case Cancelled     => "Passkey approval was cancelled or no enrolled passkey was available."
    case Expired       => "Passkey approval expired. Submit again to request approval."
    case Malformed     => "Passkey approval could not be verified."
    case Network       => "The approval request failed. Your inputs have been kept."
    case Refused       => "The server refused passkey approval. Your inputs have been kept."
    case UnsafeTarget  => "The watch action or destination is not allowed."
    case Stated(words) => words
end ApprovalError

private[watch] final case class Submission(
    url: String,
    body: String,
    form: HTMLFormElement,
    action: SubmissionAction = SubmissionAction.Steer,
)

private[watch] enum SubmissionAction:
  case Steer, ApproveMcp, DenyMcp

private[watch] enum Verification(val wire: String):
  case Required  extends Verification("required")
  case Preferred extends Verification("preferred")

private[watch] final case class Challenge(id: String, expiresAt: Long, rpId: String, verification: Verification)
private[watch] final case class Reply(status: Int, body: String)

/** Only the missing WebAuthn dictionary member and untyped binary response fields are bridged here. */
private[watch] trait GetOptions extends CredentialRequestOptions:
  val publicKey: PublicKeyCredentialRequestOptions

private[watch] trait CredentialResult extends js.Object:
  val `type`: js.UndefOr[String]
  val rawId: js.UndefOr[ArrayBuffer]
  val response: js.UndefOr[AssertionResult]

private[watch] trait AssertionResult extends js.Object:
  val authenticatorData: js.UndefOr[ArrayBuffer]
  val clientDataJSON: js.UndefOr[ArrayBuffer]
  val signature: js.UndefOr[ArrayBuffer]
  val userHandle: js.UndefOr[ArrayBuffer | Null]

private[watch] trait BrowserPorts:
  def supported: Boolean
  def fetch(url: String, options: RequestInit): js.Promise[Response]
  def get(options: GetOptions): js.Promise[CredentialResult | Null]
  def navigate(url: String): Unit
  def reload(): Unit

private[watch] object BrowserPorts:
  val live: BrowserPorts = new BrowserPorts:
    def supported: Boolean =
      js.typeOf(js.Dynamic.global.window.PublicKeyCredential) != "undefined" &&
        js.typeOf(js.Dynamic.global.window.SubmitEvent) == "function" &&
        js.typeOf(js.Dynamic.global.window.AbortController) == "function" &&
        js.typeOf(js.Dynamic.global.window.navigator.credentials) != "undefined" &&
        js.typeOf(js.Dynamic.global.window.navigator.credentials.get) == "function"
    def fetch(url: String, options: RequestInit): js.Promise[Response] = window.fetch(url, options)
    def get(options: GetOptions): js.Promise[CredentialResult | Null]  = Credentials.get(options)
    def navigate(url: String): Unit                                    = window.location.assign(url)
    def reload(): Unit                                                 = window.location.reload()

  @js.native
  @JSGlobal("window.navigator.credentials")
  private object Credentials extends js.Object:
    def get(options: GetOptions): js.Promise[CredentialResult | Null] = js.native
end BrowserPorts

private[watch] final class Approval(browser: BrowserPorts):
  import Approval.*

  def submit(request: Submission, open: () => Boolean): IO[ApprovalError, Unit] =
    request.action match
      case SubmissionAction.Steer      => steer(request, open)
      case SubmissionAction.ApproveMcp => approveMcp(request, open)
      case SubmissionAction.DenyMcp    =>
        post(request.url, request.body, None, open).flatMap(requireOk)

  private def approveMcp(request: Submission, open: () => Boolean): IO[ApprovalError, Unit] =
    for
      _       <- supported
      initial <- post(request.url, request.body, None, open)
      _       <- ZIO.fail(refusal(initial.body)).unless(initial.status == 403)
      signed  <- assertAndPost(request.url, request.body, initial.body, open, Vector.empty, ChallengeUse.Mcp)
      _       <- requireOk(signed)
    yield ()

  private def requireOk(reply: Reply): IO[ApprovalError, Unit] =
    ZIO.fail(refusal(reply.body)).unless(reply.status == 200).unit

  private def supported: IO[ApprovalError, Unit] =
    ZIO.attempt(browser.supported).mapError(_ => ApprovalError.Unsupported).flatMap { available =>
      ZIO.fail(ApprovalError.Unsupported).unless(available).unit
    }

  private def steer(request: Submission, open: () => Boolean): IO[ApprovalError, Unit] =
    for
      _       <- supported
      initial <- post(request.url, request.body, None, open)
      _       <-
        if initial.status == 200 then complete(initial, request.url, open)
        else
          for
            _        <- ZIO.fail(ApprovalError.Refused).unless(initial.status == 403)
            approved <- retry(request.url, request.body, initial.body, open)
            _        <- complete(approved, request.url, open)
          yield ()
    yield ()

  private def complete(reply: Reply, url: String, open: () => Boolean): IO[ApprovalError, Unit] =
    for
      _        <- ZIO.fail(refusal(reply.body)).unless(reply.status == 200)
      location <- decodeLocation(reply.body, url)
      _        <- active(open)
      _        <- ZIO.attempt(if open() then browser.navigate(location)).mapError(_ => ApprovalError.Network)
    yield ()

  def retry(
      url: String,
      body: String,
      challengeBody: String,
      open: () => Boolean,
      allowed: Vector[Vector[Byte]] = Vector.empty,
  ): IO[ApprovalError, Reply] =
    supported *> assertAndPost(url, body, challengeBody, open, allowed, ChallengeUse.Mutation)

  private def assertAndPost(
      url: String,
      body: String,
      challengeBody: String,
      open: () => Boolean,
      allowed: Vector[Vector[Byte]],
      use: ChallengeUse,
  ): IO[ApprovalError, Reply] =
    for
      challenge <- decodeChallenge(challengeBody, use)
      _         <- fresh(challenge)
      assertion <- credential(challenge, open, allowed)
      _         <- fresh(challenge)
      approved  <- post(url, body, Some(assertion), open)
    yield approved

  def signIn(csrf: String, open: () => Boolean): IO[ApprovalError, Unit] =
    def body(fields: (String, String)*): String =
      val params = new URLSearchParams()
      fields.foreach((name, value) => params.append(name, value))
      params.toString
    for
      _         <- supported
      started   <- post("/watch/login/begin", body("csrf" -> csrf), None, open)
      _         <- ZIO.fail(ApprovalError.Refused).unless(started.status == 200)
      challenge <- decodeChallenge(started.body, ChallengeUse.Login)
      proof     <- credential(challenge, open, Vector.empty)
      _         <- fresh(challenge)
      completed <- post("/watch/login/complete", body("csrf" -> csrf, "assertion" -> proof), None, open)
      _         <- ZIO.fail(ApprovalError.Refused).unless(completed.status == 200)
      _         <- active(open)
      _         <- ZIO.attempt(browser.navigate("/watch")).mapError(_ => ApprovalError.Network)
    yield ()

  private def active(open: () => Boolean): IO[ApprovalError, Unit] =
    ZIO.suspendSucceed(if open() then ZIO.unit else ZIO.interrupt)

  private def fresh(challenge: Challenge): IO[ApprovalError, Unit] =
    Clock.currentTime(TimeUnit.MILLISECONDS).flatMap { now =>
      ZIO.fail(ApprovalError.Expired).when(now >= challenge.expiresAt).unit
    }

  def post(url: String, encodedBody: String, assertion: Option[String], open: () => Boolean): IO[ApprovalError, Reply] =
    ZIO.scoped {
      for
        controller <- ZIO.acquireRelease(ZIO.attempt(new AbortController()).mapError(_ => ApprovalError.Unsupported))(
          c => ZIO.succeed(c.abort())
        )
        options <- ZIO.succeed {
          val requestHeaders = new Headers()
          requestHeaders.set("Accept", "application/json")
          requestHeaders.set("Content-Type", "application/x-www-form-urlencoded")
          assertion.foreach(requestHeaders.set("x-terret-step-up", _))
          new RequestInit:
            method = "POST"
            body = encodedBody
            headers = requestHeaders
            mode = "same-origin"
            credentials = "same-origin"
            cache = "no-store"
            redirect = "error"
            signal = controller.signal
        }
        response <- promise(browser.fetch(url, options), ApprovalError.Network, open)
        _        <- ZIO.fail(ApprovalError.Refused).when(response.redirected || response.status / 100 == 3)
        text     <- promise(response.text(), ApprovalError.Network)
        json = response.headers
          .get("Content-Type")
          .exists(_.takeWhile(_ != ';').trim.equalsIgnoreCase("application/json"))
        _ <- ZIO.fail(ApprovalError.Stated(noticeText(text))).unless(json)
      yield Reply(response.status, text)
    }

  private def credential(
      approval: Challenge,
      open: () => Boolean,
      allowed: Vector[Vector[Byte]],
  ): IO[ApprovalError, String] =
    ZIO.scoped {
      for
        controller <- ZIO.acquireRelease(ZIO.attempt(new AbortController()).mapError(_ => ApprovalError.Unsupported))(
          c => ZIO.succeed(c.abort())
        )
        now <- Clock.currentTime(TimeUnit.MILLISECONDS)
        remaining = approval.expiresAt - now
        _       <- ZIO.fail(ApprovalError.Expired).when(remaining <= 0)
        options <- ZIO.succeed {
          val key = new PublicKeyCredentialRequestOptions:
            challenge = bytes(approval.id.getBytes(StandardCharsets.UTF_8).toVector).buffer
            rpId = approval.rpId
            userVerification = approval.verification.wire
            timeout = math.min(remaining, 60000L).toInt
            if allowed.nonEmpty then allowCredentials = js.Array(allowed.map(descriptor)*)
          new GetOptions:
            val publicKey = key
            signal = controller.signal
        }
        result  <- promise(browser.get(options), ApprovalError.Cancelled, open)
        value   <- ZIO.fromOption(Option(result).filterNot(js.isUndefined(_))).orElseFail(ApprovalError.NoCredential)
        encoded <- ZIO.attempt(encodeAssertion(approval, value)).mapError(_ => ApprovalError.Malformed)
        header  <- ZIO.fromEither(encoded)
      yield header
    }
end Approval

private[watch] object Approval:
  private val segment  = "[A-Za-z0-9_-]+"
  private val mutation =
    s"/watch/(?:open|models(?:/(?:login|delete))?|$segment/(?:run|cancel|resume|delete|queue/$segment(?:/drop)?))".r
  private val page = s"/watch(?:/$segment)?".r
  private val uuid = "[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}".r

  private val approve = McpDecision.Approve.pattern
  private val deny    = McpDecision.Deny.pattern

  private def target(raw: String, base: String): Option[(String, SubmissionAction)] =
    safeUrl(raw, base, mutation)
      .map(_ -> SubmissionAction.Steer)
      .orElse(safeUrl(raw, base, approve).map(_ -> SubmissionAction.ApproveMcp))
      .orElse(safeUrl(raw, base, deny).map(_ -> SubmissionAction.DenyMcp))

  def action(raw: String, base: String): Option[String]      = target(raw, base).map(_._1)
  def destination(raw: String, base: String): Option[String] = safeUrl(raw, base, page)

  private def lexicalUrl(raw: String): Boolean =
    !raw.exists(c => c == '\\' || c.isControl) && !raw.startsWith("//") &&
      !raw.takeWhile(_ != '?').contains('%') && !raw.takeWhile(_ != '?').split('/').exists(p => p == "." || p == "..")

  private def safeUrl(raw: String, base: String, path: scala.util.matching.Regex): Option[String] =
    Option
      .when(lexicalUrl(raw) && URL.canParse(base) && URL.canParse(raw, base)) {
        val url    = new URL(raw, base)
        val origin = new URL(base).origin
        Option.when(
          url.origin == origin && (url.protocol == "https:" || url.protocol == "http:") &&
            url.username.isEmpty && url.password.isEmpty && url.hash.isEmpty && path.matches(url.pathname)
        )(url.href)
      }
      .flatten

  def snapshot(form: HTMLFormElement, submitter: Option[HTMLElement], base: String): Either[ApprovalError, Submission] =
    val raw     = submitter.flatMap(_.getAttribute("formaction")).getOrElse(form.getAttribute("action").getOrElse(base))
    val method  = submitter.flatMap(_.getAttribute("formmethod")).getOrElse(form.method)
    val enctype = submitter.flatMap(_.getAttribute("formenctype")).getOrElse(form.enctype)
    val browsingTarget = submitter.flatMap(_.getAttribute("formtarget")).getOrElse(form.target)
    val resolved       = Option.when(URL.canParse(raw, document.baseURI))(new URL(raw, document.baseURI).href)
    for
      _        <- Either.cond(lexicalUrl(raw), (), ApprovalError.UnsafeTarget)
      selected <- resolved.flatMap(target(_, base)).toRight(ApprovalError.UnsafeTarget)
      (url, action) = selected
      _ <- Either.cond(
        method.equalsIgnoreCase("post") && enctype == "application/x-www-form-urlencoded" &&
          (browsingTarget.isEmpty || browsingTarget.equalsIgnoreCase("_self")),
        (),
        ApprovalError.UnsafeTarget,
      )
      body <- encodeForm(form, submitter)
    yield Submission(url, body, form, action)

  private def encodeForm(form: HTMLFormElement, submitter: Option[HTMLElement]): Either[ApprovalError, String] =
    val data  = submitter.fold(new FormData(form))(button => new FormData(form, button))
    val pairs = data.jsIterator().toIterator.toVector
    pairs
      .foldLeft[Either[ApprovalError, URLSearchParams]](Right(new URLSearchParams())) { (acc, pair) =>
        acc.flatMap { params =>
          pair._2 match
            case text: String =>
              params.append(newlines(pair._1), newlines(text))
              Right(params)
            case _ => Left(ApprovalError.Malformed)
        }
      }
      .map(_.toString)

  private def newlines(text: String): String = text.replaceAll("\r\n|\r|\n", "\r\n")

  private enum ChallengeUse:
    case Mutation, Login, Mcp

  private def decodeChallenge(text: String, use: ChallengeUse): IO[ApprovalError, Challenge] =
    ZIO
      .attempt {
        val value       = js.JSON.parse(text)
        val id          = value.selectDynamic("challenge")
        val rp          = value.selectDynamic("rpId")
        val expiry      = value.selectDynamic("expiresAt")
        val isChallenge = use match
          case ChallengeUse.Login    => true
          case ChallengeUse.Mcp      => value.selectDynamic("error").toString == "approval_required"
          case ChallengeUse.Mutation =>
            val hash = value.selectDynamic("argsHash")
            value.selectDynamic("error").toString == "approval_required" && js.typeOf(
              hash
            ) == "string" && hash.toString.nonEmpty
        val verification = value.selectDynamic("userVerification")
        val policy       = if js.typeOf(verification) != "string" then None
        else
          verification.toString match
            case "required"  => Some(Verification.Required)
            case "preferred" => Some(Verification.Preferred)
            case _           => None
        Option
          .when(
            isChallenge && js.typeOf(id) == "string" && uuid.matches(
              id.toString
            ) &&
              js.typeOf(rp) == "string" && rp.toString.nonEmpty && rp.toString.matches("[A-Za-z0-9.-]+") &&
              js.typeOf(expiry) == "number" &&
              policy.nonEmpty
          )(
            expiry.toString.toDoubleOption
              .filter(n => n > 0 && n <= 9007199254740991d && n == math.floor(n))
              .flatMap(n => policy.map(v => Challenge(id.toString, n.toLong, rp.toString, v)))
          )
          .flatten
      }
      .mapError(_ => ApprovalError.Malformed)
      .flatMap(ZIO.fromOption(_).orElseFail(ApprovalError.Malformed))

  /** The heading of a watch notice. The client shows this instead of treating the page as a passkey failure. */
  def noticeText(raw: String): String =
    val open  = "<h1>"
    val at    = raw.indexOf(open)
    val end   = if at < 0 then -1 else raw.indexOf("</h1>", at + open.length)
    val words =
      if at < 0 || end < 0 then "The request was refused."
      else raw.substring(at + open.length, end)
    decode(words).trim match
      case ""    => "The request was refused."
      case found => found

  private def decode(raw: String): String =
    raw.replace("&quot;", "\"").replace("&lt;", "<").replace("&gt;", ">").replace("&amp;", "&")

  def errorCode(text: String): Option[String] =
    scala.util.Try(js.JSON.parse(text).selectDynamic("error").toString).toOption

  def refusal(text: String): ApprovalError =
    errorCode(text) match
      case Some("step_up_unknown_credential") => ApprovalError.NoCredential
      case Some("step_up_expired")            => ApprovalError.Expired
      case Some("step_up_malformed")          => ApprovalError.Malformed
      case _                                  => ApprovalError.Refused

  private def decodeLocation(text: String, base: String): IO[ApprovalError, String] =
    ZIO
      .attempt {
        val location = js.JSON.parse(text).selectDynamic("location")
        Option.when(js.typeOf(location) == "string")(location.toString).flatMap(destination(_, base))
      }
      .mapError(_ => ApprovalError.Malformed)
      .flatMap(ZIO.fromOption(_).orElseFail(ApprovalError.UnsafeTarget))

  def buffer(raw: js.UndefOr[ArrayBuffer]): Either[ApprovalError, Vector[Byte]] =
    raw.toOption match
      case Some(value: ArrayBuffer) if value.byteLength > 0 =>
        val view = new Uint8Array(value)
        Right(Vector.tabulate(view.length)(i => view(i).toByte))
      case _ => Left(ApprovalError.Malformed)

  private def encodeAssertion(challenge: Challenge, value: CredentialResult): Either[ApprovalError, String] =
    for
      _         <- Either.cond(value.`type`.contains("public-key"), (), ApprovalError.Malformed)
      id        <- buffer(value.rawId)
      response  <- value.response.toOption.flatMap(Option(_)).toRight(ApprovalError.Malformed)
      auth      <- buffer(response.authenticatorData)
      _         <- Either.cond(auth.size >= 37, (), ApprovalError.Malformed)
      client    <- buffer(response.clientDataJSON)
      der       <- buffer(response.signature)
      signature <- derToRaw(der)
      handle    <- response.userHandle.toOption match
        case None | Some(null)      => Right(None)
        case Some(raw: ArrayBuffer) => buffer(raw).map(Some(_))
    yield
      val assertion = js.Dynamic.literal(
        credentialId = base64(id),
        authenticatorData = base64(auth),
        clientDataJSON = base64(client),
        signature = base64(signature),
      )
      handle.foreach(h => assertion.updateDynamic("userHandle")(base64(h)))
      js.JSON.stringify(js.Dynamic.literal(challenge = challenge.id, assertion = assertion))

  def derToRaw(der: Vector[Byte]): Either[ApprovalError, Vector[Byte]] =
    WebAuthnSignature.raw(der).left.map(_ => ApprovalError.Malformed)

  def base64(data: Vector[Byte]): String = Base64.getUrlEncoder.withoutPadding().encodeToString(data.toArray)
  def descriptor(value: Vector[Byte]): PublicKeyCredentialDescriptor =
    new PublicKeyCredentialDescriptor:
      `type` = "public-key"
      id = bytes(value).buffer

  def bytes(data: Vector[Byte]): Uint8Array =
    val result = new Uint8Array(data.size)
    data.zipWithIndex.foreach { (b, i) => result(i) = (b & 0xff).toShort }
    result

  def promise[A, E](
      start: => js.Promise[A],
      failure: E,
      open: () => Boolean = () => true,
      rejected: Option[Any => E] = None,
  ): IO[E, A] =
    ZIO.attempt(Option.when(open())(start)).mapError(_ => failure).flatMap {
      case None          => ZIO.interrupt
      case Some(pending) =>
        ZIO.asyncInterrupt { complete =>
          scala.util
            .Try {
              val _ = pending.`then`[Unit](
                value => complete(ZIO.succeed(value)),
                reason => complete(ZIO.fail(rejected.fold(failure)(_(reason)))),
              )
            }
            .fold(_ => Right(ZIO.fail(failure)), _ => Left(ZIO.unit))
        }
    }
end Approval

@js.native
@JSGlobal("SubmitEvent")
private[watch] class BrowserSubmitEvent extends Event:
  @js.annotation.JSName("submitter")
  def submitterOrNull: HTMLElement | Null = js.native
