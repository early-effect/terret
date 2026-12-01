package terret.app.watch

import ascent.dom.*
import terret.test.NodeDom
import zio.{Scope, UIO, ZIO, durationInt}
import zio.test.*

import java.nio.charset.StandardCharsets.UTF_8
import scala.scalajs.js
import scala.scalajs.js.typedarray.{ArrayBuffer, Uint8Array}

object EnrollPasskeySpec extends ZIOSpecDefault:
  private val Challenge = "da965523-041f-4dba-a456-3f0477ce4740"
  private val Created   = "{\"enrolled\":true}"
  private val Options   =
    s"""{"challenge":"$Challenge","expiresAt":180000,"rpId":"localhost","userVerification":"required","userHandle":"${Approval
        .base64(Vector.fill(32)(1.toByte))}","excludeCredentials":["Aw"]}"""
  private val StepUp =
    s"""{"error":"approval_required","challenge":"$Challenge","expiresAt":60000,"argsHash":"bound","rpId":"localhost","userVerification":"required"}"""

  def spec =
    val scoped = cases.provideSomeLayer[TestEnvironment](Scope.default)
    scoped @@ TestAspect.sequential @@ NodeDom.aspect @@ TestAspect.timeout(30.seconds)

  private def cases = suite("watch passkey enrollment control")(
    test("creates a discoverable ES256 passkey and submits only the born credential and frozen CSRF") {
      for
        browser <- fixture(List(200 -> Options, 200 -> Created))
        _       <- browser.click
        _       <- browser.page.awaitIdle
      yield
        val first     = browser.posts().lift(0)
        val second    = browser.posts().lift(1)
        val publicKey = browser.created().flatMap(_.publicKey.authenticatorSelection.toOption)
        val params    = browser.created().flatMap(_.publicKey.pubKeyCredParams.toOption).flatMap(_.lift(0))
        val challenge = browser.created().flatMap(_.publicKey.challenge.toOption).collect { case value: ArrayBuffer =>
          val view = new Uint8Array(value)
          Vector.tabulate(view.length)(i => view(i).toByte)
        }
        val excluded = browser.created().flatMap(_.publicKey.excludeCredentials.toOption).flatMap(_.lift(0))
        assertTrue(
          first.exists(post => post.url == "/watch/passkeys/begin" && post.options.body.contains("csrf=token%2B%26")),
          second.exists(post =>
            post.url == "/watch/passkeys/complete" && post.options.body.contains(
              s"csrf=token%2B%26&challenge=$Challenge&credentialId=AQ&clientDataJSON=Ag&attestationObject=Aw"
            )
          ),
          second.forall(_.header.get("x-terret-step-up").isEmpty),
          browser.posts().size == 2,
          browser.gets() == 0,
          browser.created().exists(_.signal.exists(_.aborted)),
          browser.created().exists(_.publicKey.rp.exists(_.id.contains("localhost"))),
          browser.created().exists(_.publicKey.attestation.contains("none")),
          publicKey.exists(_.residentKey.contains("required")),
          publicKey.exists(_.requireResidentKey.contains(true)),
          publicKey.exists(_.userVerification.contains("required")),
          params.exists(_.alg.contains(-7)),
          params.exists(_.`type`.contains("public-key")),
          challenge.contains(Challenge.getBytes(UTF_8).toVector),
          excluded.exists(_.`type`.contains("public-key")),
          browser.control.state.textContent.exists(_.startsWith("Passkeys are enrolled.")),
          browser.feedback.contains("Passkey enrolled."),
          !browser.control.button.disabled,
        )
    },
    test("additional enrollment retries the same completion once with an existing passkey assertion") {
      for
        browser <- fixture(List(200 -> Options, 403 -> StepUp, 200 -> Created))
        _       <- browser.click
        _       <- browser.page.awaitIdle
      yield
        val initial = browser.posts().lift(1)
        val retried = browser.posts().lift(2)
        assertTrue(
          initial.map(_.url) == retried.map(_.url),
          initial.map(_.options.body) == retried.map(_.options.body),
          retried.flatMap(_.header.get("x-terret-step-up")).exists(_.contains("\"credentialId\":\"BA\"")),
          browser.posts().size == 3,
          browser.gets() == 1,
          browser.feedback.contains("Passkey enrolled."),
        )
    },
    test("cancelled and unavailable creation stop before a registration submission") {
      val samples = List(
        (true, true, EnrollmentFailure.Cancelled, 1),
        (false, false, EnrollmentFailure.Unsupported, 0),
      )
      ZIO
        .foreach(samples) { (supported, cancelled, expected, requests) =>
          ZIO.scoped {
            for
              browser <- fixture(List(200 -> Options), supports = supported, cancels = cancelled)
              _       <- browser.click
              _       <- browser.page.awaitIdle
            yield
              val feedback = browser.feedback
              val count    = browser.posts().size
              val enabled  = !browser.control.button.disabled
              assertTrue(feedback.contains(expected.message), count == requests, enabled)
          }
        }
        .map(_.foldLeft(assertTrue(true))(_ && _))
    },
    test("origin configuration, failed approval, and rejected registration show fixed safe feedback") {
      val samples = List(
        (List(403 -> "{\"error\":\"registration_origins_missing\"}"), false, EnrollmentFailure.OriginsMissing, 1),
        (List(200 -> Options, 403 -> StepUp), true, EnrollmentFailure.Approval(ApprovalError.NoCredential), 2),
        (
          List(200 -> Options, 403 -> StepUp, 403 -> "{\"error\":\"step_up_bad_signature\"}"),
          false,
          EnrollmentFailure.Approval(ApprovalError.Refused),
          3,
        ),
        (
          List(200 -> Options, 400 -> "{\"error\":\"registration_invalid\",\"debug\":\"sensitive\"}"),
          false,
          EnrollmentFailure.Invalid,
          2,
        ),
      )
      ZIO
        .foreach(samples) { (responses, deny, expected, requests) =>
          ZIO.scoped {
            for
              browser <- fixture(responses, denies = deny)
              _       <- browser.click
              _       <- browser.page.awaitIdle
            yield
              val feedback = browser.feedback
              val count    = browser.posts().size
              val enabled  = !browser.control.button.disabled
              assertTrue(feedback.contains(expected.message), count == requests, enabled)
          }
        }
        .map(_.foldLeft(assertTrue(true))(_ && _))
    },
  )

  private final case class Post(url: String, options: RequestInit):
    def header: Headers = options.headers.toOption.collect { case value: Headers => value }.getOrElse(new Headers())

  private final case class Fixture(
      page: Installed,
      control: EnrollmentControl,
      posts: () => Vector[Post],
      created: () => Option[CreateOptions],
      gets: () => Int,
  ):
    def click: UIO[Unit]         = ZIO.succeed(control.button.click())
    def feedback: Option[String] = control.feedback.textContent

  private def fixture(
      replies: List[(Int, String)],
      supports: Boolean = true,
      cancels: Boolean = false,
      denies: Boolean = false,
  ): ZIO[Scope, ApprovalError, Fixture] =
    val mount = ZIO.succeed {
      document.body.foreach(_.innerHTML =
        """<section data-watch-passkeys data-csrf="token+&amp;"><button data-enroll-passkey type="button" disabled>Enroll passkey</button><span data-passkey-state>No passkeys enrolled.</span><span data-passkey-feedback role="status"></span></section>"""
      )
    }
    for
      _       <- ZIO.acquireRelease(mount)(_ => ZIO.succeed(document.body.foreach(_.textContent = Some(""))))
      control <- ZIO.fromOption(EnrollmentControl.find()).orElseFail(ApprovalError.Malformed)
      ports   <- ZIO.succeed {
        var posts   = Vector.empty[Post]
        var created = Option.empty[CreateOptions]
        var gets    = 0
        val browser = new BrowserPorts:
          def supported: Boolean                                             = true
          def fetch(url: String, options: RequestInit): js.Promise[Response] =
            val (statusCode, body) = replies.lift(posts.size).getOrElse((500, "{}"))
            posts = posts :+ Post(url, options)
            val fields = new Headers()
            fields.set("Content-Type", "application/json")
            js.Promise.resolve(
              new Response(
                body,
                new ResponseInit:
                  status = statusCode
                  headers = fields,
              )
            )
          def get(options: GetOptions): js.Promise[CredentialResult | Null] =
            gets += 1
            js.Promise.resolve[CredentialResult | Null](if denies then null else existingCredential)
          def navigate(url: String): Unit = ()
          def reload(): Unit              = ()
        val creation = new CreationBrowser:
          def supported: Boolean                                                   = supports
          def create(options: CreateOptions): js.Promise[CreatedCredential | Null] =
            created = Some(options)
            if cancels then js.Promise.reject(new DOMException("private browser details", "NotAllowedError"))
            else js.Promise.resolve[CreatedCredential | Null](newCredential)
        (browser, creation, () => posts, () => created, () => gets)
      }
      (browser, creation, posts, created, gets) = ports
      page <- Client.start(browser, creation)
    yield Fixture(page, control, posts, created, gets)

  private def binary(values: Byte*): ArrayBuffer = Approval.bytes(values.toVector).buffer

  private def newCredential: CreatedCredential = new CreatedCredential:
    val `type`: js.UndefOr[String]              = "public-key"
    val rawId: js.UndefOr[ArrayBuffer]          = binary(1)
    val response: js.UndefOr[AttestationResult] = new AttestationResult:
      val clientDataJSON: js.UndefOr[ArrayBuffer]    = binary(2)
      val attestationObject: js.UndefOr[ArrayBuffer] = binary(3)

  private def existingCredential: CredentialResult = new CredentialResult:
    val `type`: js.UndefOr[String]            = "public-key"
    val rawId: js.UndefOr[ArrayBuffer]        = binary(4)
    val response: js.UndefOr[AssertionResult] = new AssertionResult:
      val authenticatorData: js.UndefOr[ArrayBuffer] = Approval.bytes(Vector.fill(37)(0.toByte)).buffer
      val clientDataJSON: js.UndefOr[ArrayBuffer]    = binary(5)
      val signature: js.UndefOr[ArrayBuffer]         = binary(0x30, 6, 2, 1, 1, 2, 1, 1)
      val userHandle: js.UndefOr[ArrayBuffer | Null] = js.undefined
end EnrollPasskeySpec
