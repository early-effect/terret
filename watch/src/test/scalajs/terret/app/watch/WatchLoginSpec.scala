package terret.app.watch

import ascent.dom.*
import terret.test.NodeDom
import zio.{Scope, ZIO, durationInt}
import zio.test.*

import scala.scalajs.js

object WatchLoginSpec extends ZIOSpecDefault:
  def spec =
    val scoped = cases.provideSomeLayer[TestEnvironment](Scope.default)
    scoped @@ TestAspect.sequential @@ NodeDom.aspect @@ TestAspect.timeout(30.seconds)

  private val Challenge = "da965523-041f-4dba-a456-3f0477ce4740"
  private val Options   =
    s"""{"challenge":"$Challenge","expiresAt":180000,"rpId":"localhost","userVerification":"required"}"""

  private def cases = suite("watch browser authentication")(
    test("login requests a discoverable passkey, posts the assertion, and opens watch on success") {
      for
        fixture <- mount(
          """<button data-watch-login="csrf+&amp;">Sign in</button><p data-watch-login-status role="status"></p>""",
          List(200 -> Options, 200 -> "{}"),
        )
        control <- ZIO.fromOption(LoginControl.find()).orElseFail(ApprovalError.Malformed)
        _       <- ZIO.succeed { control.button.click(); control.button.click() }
        _       <- fixture.page.awaitIdle
      yield
        val requests = fixture.requests()
        val proof    =
          requests
            .lift(1)
            .flatMap(_._2.body.toOption)
            .filter(js.typeOf(_) == "string")
            .map(value => new URLSearchParams(value.toString))
        assertTrue(
          requests.map(_._1) == Vector("/watch/login/begin", "/watch/login/complete"),
          proof.flatMap(_.get("csrf")).contains("csrf+&"),
          proof
            .flatMap(_.get("assertion"))
            .exists(text => text.contains(Challenge) && text.contains("\"credentialId\":\"BA\"")),
          requests.lift(1).forall { (_, options) =>
            options.headers.toOption
              .collect { case value: Headers => value }
              .flatMap(_.get("x-terret-step-up"))
              .isEmpty
          },
          fixture.get().exists(_.publicKey.allowCredentials.isEmpty),
          fixture.destinations() == Vector("/watch"),
        )
    },
    test("login keeps OAuth form navigation and displays a safe denial with no watch navigation") {
      for
        fixture <- mount(
          """<button data-watch-login="csrf">Sign in</button><p data-watch-login-status role="status"></p><form id="oauth" action="/watch/github/start" method="post" data-watch-auth-form></form>""",
          List(200 -> Options, 401 -> """{"error":"access_denied","private":"sensitive"}"""),
        )
        control <- ZIO.fromOption(LoginControl.find()).orElseFail(ApprovalError.Malformed)
        oauth   <- submit("oauth")
        _       <- ZIO.succeed(control.button.click())
        _       <- fixture.page.awaitIdle
      yield assertTrue(
        !oauth.defaultPrevented,
        !control.button.disabled,
        fixture.destinations().isEmpty,
        control.status.textContent.contains(ApprovalError.Refused.message),
      )
    },
    test("watch leaves the sign-out form to the browser and still intercepts steering forms") {
      for
        fixture <- mount(
          """<form id="logout" action="/watch/logout" method="post" data-watch-auth-form></form><form id="steer" action="/watch/open" method="post"></form>""",
          List(403 -> "{}"),
        )
        logout <- submit("logout")
        steer  <- submit("steer")
        _      <- fixture.page.awaitIdle
      yield assertTrue(
        !logout.defaultPrevented,
        steer.defaultPrevented,
        fixture.requests().map(_._1) == Vector("http://localhost/watch/open"),
      )
    },
  )

  private def submit(id: String): ZIO[Any, ApprovalError, Event] =
    ZIO.fromOption(document.getElementById(id)).orElseFail(ApprovalError.Malformed).map { node =>
      val event = new Event(
        "submit",
        new EventInit:
          bubbles = true
          cancelable = true,
      )
      val _ = node.dispatchEvent(event)
      event
    }

  private final case class Fixture(
      page: Installed,
      requests: () => Vector[(String, RequestInit)],
      get: () => Option[GetOptions],
      destinations: () => Vector[String],
  )

  private def mount(markup: String, replies: List[(Int, String)]): ZIO[Scope, ApprovalError, Fixture] =
    val dom = ZIO.succeed(document.body.foreach(_.innerHTML = markup))
    for
      _       <- ZIO.acquireRelease(dom)(_ => ZIO.succeed(document.body.foreach(_.textContent = Some(""))))
      fixture <- ZIO.suspendSucceed {
        var seen      = Vector.empty[(String, RequestInit)]
        var assertion = Option.empty[GetOptions]
        var locations = Vector.empty[String]
        val browser   = new BrowserPorts:
          def supported: Boolean                                          = true
          def fetch(url: String, init: RequestInit): js.Promise[Response] =
            val (code, body) = replies.lift(seen.size).getOrElse(500 -> "{}")
            seen = seen :+ (url -> init)
            val fields       = new Headers()
            fields.set("Content-Type", "application/json")
            js.Promise.resolve(
              new Response(
                body,
                new ResponseInit:
                  status = code
                  headers = fields,
              )
            )
          def get(options: GetOptions): js.Promise[CredentialResult | Null] =
            assertion = Some(options)
            js.Promise.resolve[CredentialResult | Null](credential)
          def navigate(url: String): Unit = locations = locations :+ url
          def reload(): Unit              = ()
        Client.start(browser).map(page => Fixture(page, () => seen, () => assertion, () => locations))
      }
    yield fixture

  private val credential: CredentialResult = new CredentialResult:
    val `type`                                = "public-key"
    val rawId                                 = Approval.bytes(Vector(4.toByte)).buffer
    val response: js.UndefOr[AssertionResult] = new AssertionResult:
      val authenticatorData = Approval.bytes(Vector.fill(37)(0.toByte)).buffer
      val clientDataJSON    = Approval.bytes(Vector(5.toByte)).buffer
      val signature         = Approval.bytes(Vector[Byte](0x30, 6, 2, 1, 1, 2, 1, 1)).buffer
      val userHandle: js.UndefOr[scala.scalajs.js.typedarray.ArrayBuffer | Null] = js.undefined
end WatchLoginSpec
