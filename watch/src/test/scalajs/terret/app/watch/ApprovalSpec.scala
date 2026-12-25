package terret.app.watch

import ascent.dom.*
import terret.test.NodeDom
import zio.{IO, Scope, ZIO, durationInt}
import zio.test.*

import scala.annotation.unused
import java.nio.charset.StandardCharsets
import java.util.Base64
import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal
import scala.scalajs.js.typedarray.{ArrayBuffer, Uint8Array}

object ApprovalSpec extends ZIOSpecDefault:
  def spec =
    val tests = cases.provideSomeLayer[TestEnvironment](Scope.default)
    tests @@ TestAspect.sequential @@ NodeDom.aspect @@ TestAspect.timeout(60.seconds)

  private val challengeId = "da965523-041f-4dba-a456-3f0477ce4740"
  private val challenge   =
    s"""{"error":"approval_required","challenge":"$challengeId","expiresAt":60000,"argsHash":"bound-args","rpId":"localhost","userVerification":"preferred"}"""
  private val actions = List(
    "/watch/open",
    "/watch/session/run",
    "/watch/session/cancel",
    "/watch/session/resume",
    "/watch/session/queue/item",
    "/watch/session/queue/item/drop",
  )

  private def cases = suite("watch passkey approval")(
    test("every mutation is delegated, freezes successful controls, and uses exactly two bound POSTs") {
      ZIO
        .foreach(actions) { path =>
          ZIO.scoped {
            for
              fixture <- mounted(path + "?keys=vim&q=%CE%BB", Some("stop"))
              (page, form, browser) = fixture
              prevented <- ZIO.succeed(submit(form, Some("stop")))
              first     <- browser.first.await
              _         <- ZIO.succeed(dispatch(form, Some("send")))
              _         <- ZIO.succeed(browser.initial.resolve(json(403, challenge)))
              options   <- browser.ceremony.await
              _         <- ZIO.succeed {
                form.action = "/watch/evil/cancel?changed=true"
                form.querySelector("textarea").foreach(_.textContent = Some("changed"))
                form.querySelector("input[name='csrf']").foreach(_.setAttribute("value", "changed"))
                val _ = dispatch(form, Some("send"))
                browser.credential.resolve(validCredential())
              }
              second   <- browser.second.await
              _        <- ZIO.succeed(dispatch(form, Some("send")))
              _        <- ZIO.succeed(browser.approved.resolve(json(200, """{"location":"/watch/session?keys=vim"}""")))
              location <- browser.navigation.await
              _        <- page.awaitIdle
            yield
              val initialHeaders  = headers(first.options)
              val approvedHeaders = headers(second.options)
              val approvalHeader  = approvedHeaders.get("x-terret-step-up").getOrElse("")
              val expectedBody    =
                "csrf=token%2B%26&keys=vim&prompt=%CE%BB+%F0%9F%8C%B2%0D%0Anext&check=yes&tag=one&tag=two&mode=stop"
              val key            = options.publicKey
              val challengeBytes = key.challenge.toOption.collect { case buffer: ArrayBuffer => vector(buffer) }
              assertTrue(
                prevented,
                first.url == "http://localhost" + path + "?keys=vim&q=%CE%BB",
                second.url == first.url,
                first.options.body.contains(expectedBody),
                second.options.body == first.options.body,
                initialHeaders.get("Accept").contains("application/json"),
                initialHeaders.get("Content-Type").contains("application/x-www-form-urlencoded"),
                initialHeaders.get("x-terret-step-up").isEmpty,
                second.options.method.contains("POST"),
                second.options.mode.contains("same-origin"),
                second.options.credentials.contains("same-origin"),
                second.options.cache.contains("no-store"),
                second.options.redirect.contains("error"),
                first.options.redirect.contains("error"),
                first.options.signal.exists(_.aborted),
                options.signal.exists(_.aborted),
                key.allowCredentials.isEmpty,
                key.rpId.contains("localhost"),
                key.userVerification.contains("preferred"),
                key.timeout.contains(60000),
                challengeBytes.contains(challengeId.getBytes(StandardCharsets.UTF_8).toVector),
                approvalHeader == expectedHeader,
                browser.requestCount() == 2,
                browser.ceremonyCount() == 1,
                location == "http://localhost/watch/session?keys=vim",
                !document.body.flatMap(_.textContent).exists(_.contains(approvalHeader)),
              )
          }
        }
        .map(results => results.foldLeft(assertTrue(true))(_ && _))
    },
    test("the actual Send submitter is distinct from implicit submission and patched forms still work") {
      ZIO.scoped {
        for
          fixture <- mounted("/watch/session/run", Some("send"))
          (page, _, browser) = fixture
          _ <- ZIO.succeed(
            page.applyPatch(
              "selector #host\nmode inner\nelements <form method=\"post\" action=\"/watch/session/run\"><input name=\"csrf\" value=\"fresh\"><button name=\"mode\" value=\"send\">Send</button><button name=\"mode\" value=\"stop\">Stop and send</button></form>\n"
            )
          )
          form         <- currentForm
          _            <- ZIO.succeed(submit(form, Some("send")))
          first        <- browser.first.await
          _            <- ZIO.succeed(browser.initial.resolve(json(403, """{"error":"refused"}""")))
          _            <- page.awaitIdle
          implicitBody <- ZIO.fromEither(Approval.snapshot(form, None, window.location.href))
        yield assertTrue(
          first.options.body.contains("csrf=fresh&mode=send"),
          implicitBody.body == "csrf=fresh",
          browser.requestCount() == 1,
        )
      }
    },
    test("a live MCP approval form requests Touch ID and submits its proof without navigation") {
      ZIO.scoped {
        val path            = s"/watch/mcp/approvals/$challengeId/approve"
        val queuedChallenge = challenge.replace("\"argsHash\":\"bound-args\",", "").replace("preferred", "required")
        for
          fixture <- mounted("/watch/open", None)
          (page, _, browser) = fixture
          _ <- ZIO.succeed(
            page.applyPatch(
              s"""selector #host
               |mode inner
               |elements <form method="post" action="$path" data-watch-mcp-form><input name="csrf" value="fresh"><button>Approve</button></form>""".stripMargin
            )
          )
          form    <- currentForm
          blocked <- ZIO.succeed(submit(form, None))
          first   <- browser.first.await
          _       <- ZIO.succeed(browser.initial.resolve(json(403, queuedChallenge)))
          options <- browser.ceremony.await
          _       <- ZIO.succeed(browser.credential.resolve(validCredential()))
          second  <- browser.second.await
          _       <- ZIO.succeed(browser.approved.resolve(json(200, "{}")))
          _       <- page.awaitIdle
        yield assertTrue(
          blocked,
          first.url == s"http://localhost$path",
          second.url == first.url,
          second.options.body.contains("csrf=fresh"),
          headers(second.options).get("x-terret-step-up").contains(expectedHeader),
          options.publicKey.userVerification.contains("required"),
          browser.ceremonyCount() == 1,
          browser.navigationCount() == 0,
        )
      }
    },
    test("Deny makes one CSRF-protected POST without requesting a credential") {
      ZIO.scoped {
        val path = s"/watch/mcp/approvals/$challengeId"
        for
          fixture <- mounted(s"$path/approve", None, supported = false)
          (page, form, browser) = fixture
          blocked <- ZIO.succeed {
            form.querySelector("[value='stop']").foreach(_.setAttribute("formaction", s"$path/deny"))
            submit(form, Some("stop"))
          }
          first <- browser.first.await
          _     <- ZIO.succeed(browser.initial.resolve(json(200, "{}")))
          _     <- page.awaitIdle
        yield assertTrue(
          blocked,
          first.url == s"http://localhost$path/deny",
          first.options.body.toOption.exists(_.toString.contains("csrf=token%2B%26")),
          headers(first.options).get("x-terret-step-up").isEmpty,
          browser.requestCount() == 1,
          browser.ceremonyCount() == 0,
          browser.navigationCount() == 0,
        )
      }
    },
    test("deleting a session is a watch mutation") {
      val base = "http://127.0.0.1:8081/watch"
      assertTrue(
        Approval.action("/watch/9a0b1484-e82d-4730-bec2-2d8d5da09975/delete", base).isDefined,
        Approval.action("/watch/delete", base).isEmpty,
      )
    },
    test("a models sign-in follows a finished response without a passkey") {
      val base = "http://127.0.0.1:8081/watch?view=models&source=bedrock"
      for
        allowed <- ZIO.succeed(
          List("/watch/models/login", "/watch/models", "/watch/models/delete").flatMap(Approval.action(_, base))
        )
        fixture <- mounted("/watch/models/login", None)
        (page, form, browser) = fixture
        prevented <- ZIO.succeed(submit(form, None))
        first     <- browser.first.await
        _         <- ZIO.succeed(
          browser.initial.resolve(json(200, """{"location":"/watch?view=models&source=bedrock&profile=us-dev"}"""))
        )
        _    <- page.awaitIdle
        gone <- browser.navigation.await
      yield assertTrue(
        allowed == List(
          "http://127.0.0.1:8081/watch/models/login",
          "http://127.0.0.1:8081/watch/models",
          "http://127.0.0.1:8081/watch/models/delete",
        ),
        prevented,
        first.url.endsWith("/watch/models/login"),
        browser.requestCount() == 1,
        browser.ceremonyCount() == 0,
        gone.contains("/watch?view=models&source=bedrock&profile=us-dev"),
      )
    },
    test("GET forms stay native and a POST submitter cannot bypass interception with GET") {
      for
        fixture <- mounted("/watch/open", None)
        (_, form, browser) = fixture
        flags <- ZIO.succeed {
          form.method = "get"
          val get = dispatch(form, None)
          form.method = "post"
          form.querySelector("button").foreach(_.setAttribute("formmethod", "get"))
          val overridden = dispatch(form, Some("send"))
          (get, overridden)
        }
      yield assertTrue(
        !flags._1,
        flags._2,
        browser.requestCount() == 0,
        message(form).contains(ApprovalError.UnsafeTarget.message),
      )
    },
    test("form and submitter overrides cannot redirect native submission or change its encoding") {
      ZIO
        .foreach(
          List(
            "formtarget"  -> "_blank",
            "formenctype" -> "multipart/form-data",
            "formaction"  -> "https://evil.example/watch/open",
          )
        ) { (attribute, value) =>
          ZIO.scoped {
            for
              fixture <- mounted("/watch/open", None)
              (page, form, browser) = fixture
              prevented <- ZIO.succeed {
                form.querySelector("button[value='send']").foreach(_.setAttribute(attribute, value))
                dispatch(form, Some("send"))
              }
              _ <- page.awaitIdle
              _ <- ZIO.succeed {
                form.querySelector("button[value='send']").foreach(_.removeAttribute(attribute))
                form.target = "_blank"
              }
              targetPrevented <- ZIO.succeed(dispatch(form, None))
              _               <- page.awaitIdle
              shown           <- ZIO.succeed(message(form))
            yield assertTrue(
              prevented,
              targetPrevented,
              browser.requestCount() == 0,
              shown.contains(ApprovalError.UnsafeTarget.message),
            )
          }
        }
        .map(results => results.foldLeft(assertTrue(true))(_ && _))
    },
    test("unsupported browsers deny with fixed text and preserve input without a request") {
      for
        fixture <- mounted("/watch/open", None, supported = false)
        (page, form, browser) = fixture
        prevented <- ZIO.succeed(dispatch(form, None))
        _         <- page.awaitIdle
      yield assertTrue(
        prevented,
        browser.requestCount() == 0,
        message(form).contains(ApprovalError.Unsupported.message),
        prompt(form).contains("λ 🌲\nnext"),
      )
    },
    test("missing discoverable passkey, cancellation, and malformed assertions never retry") {
      ZIO
        .foreach(List("missing", "cancel", "malformed", "der")) { kind =>
          ZIO.scoped {
            for
              fixture <- mounted("/watch/session/run", None)
              (page, form, browser) = fixture
              _ <- ZIO.succeed(dispatch(form, None))
              _ <- browser.first.await
              _ <- ZIO.succeed(browser.initial.resolve(json(403, challenge)))
              _ <- browser.ceremony.await
              _ <- ZIO.succeed {
                kind match
                  case "missing" => browser.credential.resolve(null)
                  case "cancel"  => browser.credential.reject()
                  case "der"     =>
                    browser.credential.resolve(validCredential(Vector(0x30, 6, 2, 1, 0, 2, 1, 1).map(_.toByte)))
                  case _ =>
                    browser.credential.resolve(new CredentialResult:
                      val `type`: js.UndefOr[String]            = "public-key"
                      val rawId: js.UndefOr[ArrayBuffer]        = js.undefined
                      val response: js.UndefOr[AssertionResult] = js.undefined)
              }
              _     <- page.awaitIdle
              shown <- ZIO.succeed(message(form))
            yield assertTrue(
              browser.requestCount() == 1,
              browser.ceremonyCount() == 1,
              shown.nonEmpty,
              prompt(form).contains("λ 🌲\nnext"),
            )
          }
        }
        .map(results => results.foldLeft(assertTrue(true))(_ && _))
    },
    test("initial success, redirect, refusal, malformed challenge, or network rejection never starts a ceremony") {
      ZIO
        .foreach(
          List("success", "redirect", "refusal", "uuid", "expiry", "policy", "policy-array", "rp", "json", "network")
        ) { kind =>
          ZIO.scoped {
            for
              fixture <- mounted("/watch/open", None)
              (page, form, browser) = fixture
              _ <- ZIO.succeed(dispatch(form, None))
              _ <- browser.first.await
              _ <- ZIO.succeed {
                kind match
                  case "success"  => browser.initial.resolve(json(200, """{"location":"/watch/session"}"""))
                  case "redirect" => browser.initial.resolve(json(303, challenge))
                  case "refusal"  => browser.initial.resolve(json(403, """{"error":"<img src=x onerror=alert(1)>"}"""))
                  case "uuid"     => browser.initial.resolve(json(403, challenge.replace(challengeId, "not-a-uuid")))
                  case "expiry"   => browser.initial.resolve(json(403, challenge.replace("60000", "0")))
                  case "policy"   => browser.initial.resolve(json(403, challenge.replace("preferred", "discouraged")))
                  case "policy-array" =>
                    browser.initial.resolve(json(403, challenge.replace("\"preferred\"", "[\"preferred\"]")))
                  case "rp" =>
                    browser.initial.resolve(json(403, challenge.replace("localhost", "https://evil.example")))
                  case "json" => browser.initial.resolve(json(403, "not json"))
                  case _      => browser.initial.reject()
              }
              _     <- page.awaitIdle
              shown <- ZIO.succeed(message(form))
            yield
              val finished =
                if kind == "success" then browser.navigationCount() == 1 && shown.isEmpty
                else browser.navigationCount() == 0 && shown.nonEmpty
              assertTrue(
                browser.requestCount() == 1,
                browser.ceremonyCount() == 0,
                finished,
                form.querySelector("img").isEmpty,
              )
          }
        }
        .map(results => results.foldLeft(assertTrue(true))(_ && _))
    },
    test("an html refusal shows the notice heading and does not start a ceremony") {
      val heading = "us.zai.glm-5.4 is not a model key this harness opens"
      val body    = s"""<!DOCTYPE html><html><body><main><h1>$heading</h1></main></body></html>"""
      for
        fixture <- mounted("/watch/open", None)
        (page, form, browser) = fixture
        _ <- ZIO.succeed(dispatch(form, None))
        _ <- browser.first.await
        _ <- ZIO.succeed(browser.initial.resolve(html(400, body)))
        _ <- page.awaitIdle
      yield assertTrue(
        browser.requestCount() == 1,
        browser.ceremonyCount() == 0,
        message(form).contains(heading),
        Approval.noticeText("<h1>a &amp; b</h1>") == "a & b",
      )
    },
    test("expiry while the ceremony is pending prevents an approved retry") {
      for
        fixture <- mounted("/watch/open", None)
        (page, form, browser) = fixture
        _ <- ZIO.succeed(dispatch(form, None))
        _ <- browser.first.await
        _ <- ZIO.succeed(browser.initial.resolve(json(403, challenge)))
        _ <- browser.ceremony.await
        _ <- TestClock.adjust(60.seconds)
        _ <- ZIO.succeed(browser.credential.resolve(validCredential()))
        _ <- page.awaitIdle
      yield assertTrue(browser.requestCount() == 1, message(form).contains(ApprovalError.Expired.message))
    },
    test("an authenticator without userHandle produces an approval header without that optional field") {
      for
        fixture <- mounted("/watch/open", None)
        (page, form, browser) = fixture
        _      <- ZIO.succeed(dispatch(form, None))
        _      <- browser.first.await
        _      <- ZIO.succeed(browser.initial.resolve(json(403, challenge)))
        _      <- browser.ceremony.await
        _      <- ZIO.succeed(browser.credential.resolve(validCredential(handle = None)))
        second <- browser.second.await
        header = headers(second.options).get("x-terret-step-up")
        _ <- ZIO.succeed(browser.approved.resolve(json(403, """{"error":"refused"}""")))
        _ <- page.awaitIdle
      yield assertTrue(header.contains(expectedHeader.replace(",\"userHandle\":\"Aw\"", "")))
    },
    test("missing verification policy denies the ceremony") {
      for
        fixture <- mounted("/watch/open", None)
        (page, form, browser) = fixture
        _ <- ZIO.succeed(dispatch(form, None))
        _ <- browser.first.await
        _ <- ZIO.succeed(
          browser.initial.resolve(json(403, challenge.replace(",\"userVerification\":\"preferred\"", "")))
        )
        _ <- page.awaitIdle
      yield assertTrue(
        browser.ceremonyCount() == 0,
        browser.requestCount() == 1,
        message(form).contains(ApprovalError.Malformed.message),
      )
    },
    test("successful navigation treats error-shaped query text as ordinary view data") {
      for
        fixture <- approvedPending
        (page, _, browser) = fixture
        _ <- ZIO.succeed(
          browser.approved.resolve(
            json(200, """{"location":"/watch/session?q=step_up_unknown_credential"}""")
          )
        )
        location <- browser.navigation.await
        _        <- page.awaitIdle
      yield assertTrue(
        location == "http://localhost/watch/session?q=step_up_unknown_credential",
        browser.requestCount() == 2,
      )
    },
    test("approved server denials and redirects never loop or navigate") {
      ZIO
        .foreach(
          List(
            "step_up_unknown_credential",
            "step_up_expired",
            "step_up_bad_signature",
            "approval_required",
            "redirect",
            "network",
          )
        ) { code =>
          ZIO.scoped {
            for
              fixture <- approvedPending
              (page, form, browser) = fixture
              _ <- ZIO.succeed {
                code match
                  case "redirect" => browser.approved.resolve(json(303, "{}"))
                  case "network"  => browser.approved.reject()
                  case _          => browser.approved.resolve(json(403, s"""{"error":"$code"}"""))
              }
              _     <- page.awaitIdle
              shown <- ZIO.succeed(message(form))
            yield assertTrue(
              browser.requestCount() == 2,
              browser.ceremonyCount() == 1,
              browser.navigationCount() == 0,
              shown.nonEmpty,
            )
          }
        }
        .map(results => results.foldLeft(assertTrue(true))(_ && _))
    },
    test("hostile action URLs are blocked before fetch or native navigation") {
      ZIO
        .foreach(hostileActions) { url =>
          ZIO.scoped {
            for
              fixture <- mounted(url, None)
              (page, form, browser) = fixture
              prevented <- ZIO.succeed(dispatch(form, None))
              _         <- page.awaitIdle
              shown     <- ZIO.succeed(message(form))
            yield assertTrue(
              prevented,
              browser.requestCount() == 0,
              shown.contains(ApprovalError.UnsafeTarget.message),
            )
          }
        }
        .map(results => results.foldLeft(assertTrue(true))(_ && _))
    },
    test("a cross-origin document base cannot reinterpret an otherwise allowed action") {
      for
        fixture <- mounted("/watch/open", None)
        (page, form, browser) = fixture
        _ <- ZIO.acquireRelease(ZIO.succeed {
          val base = document.createElement(HtmlTag.base)
          base.href = "https://evil.example/"
          document.head.foreach(_.appendChild(base))
          base
        })(base => ZIO.succeed(base.remove()))
        prevented <- ZIO.succeed(dispatch(form, None))
        _         <- page.awaitIdle
      yield assertTrue(
        prevented,
        browser.requestCount() == 0,
        message(form).contains(ApprovalError.UnsafeTarget.message),
      )
    },
    test("hostile success destinations cannot navigate or issue another request") {
      ZIO
        .foreach(
          hostileActions ++ List(
            "/watch/session/run",
            "/watch/session/queue/item",
            "/sessions",
            "/watch/session#fragment",
          )
        ) { url =>
          ZIO.scoped {
            for
              fixture <- approvedPending
              (page, form, browser) = fixture
              payload               = js.JSON.stringify(js.Dynamic.literal(location = url))
              _     <- ZIO.succeed(browser.approved.resolve(json(200, payload)))
              _     <- page.awaitIdle
              shown <- ZIO.succeed(message(form))
            yield assertTrue(browser.navigationCount() == 0, browser.requestCount() == 2, shown.nonEmpty)
          }
        }
        .map(results => results.foldLeft(assertTrue(true))(_ && _))
    },
    test("closing during either POST or WebAuthn aborts it and prevents late retry, navigation and patches") {
      ZIO
        .foreach(List("initial", "ceremony", "approved")) { phase =>
          ZIO.scoped {
            for
              fixture <- mounted("/watch/open", None)
              (page, form, browser) = fixture
              _      <- ZIO.succeed(dispatch(form, None))
              first  <- browser.first.await
              signal <- phase match
                case "initial" => ZIO.succeed(first.options.signal)
                case _         =>
                  for
                    _       <- ZIO.succeed(browser.initial.resolve(json(403, challenge)))
                    options <- browser.ceremony.await
                    result  <-
                      if phase == "ceremony" then ZIO.succeed(options.signal)
                      else
                        for
                          _      <- ZIO.succeed(browser.credential.resolve(validCredential()))
                          second <- browser.second.await
                        yield second.options.signal
                  yield result
              _ <- ZIO.succeed(page.close())
              _ <- page.awaitIdle
              _ <- ZIO.succeed {
                browser.initial.resolve(json(403, challenge))
                browser.credential.resolve(validCredential())
                browser.approved.resolve(json(200, """{"location":"/watch/session"}"""))
                page.applyPatch("selector #host\nmode inner\nelements <p>late</p>\n")
              }
              _ <- ZIO.fromPromiseJS(js.Promise.resolve[Unit](())).mapError(_ => ApprovalError.Network)
            yield
              val formKept        = document.querySelector("form").nonEmpty
              val listenerRemoved = !dispatch(form, None)
              assertTrue(
                signal.exists(_.aborted),
                browser.navigationCount() == 0,
                browser.requestCount() == (if phase == "approved" then 2 else 1),
                formKept,
                listenerRemoved,
              )
          }
        }
        .map(results => results.foldLeft(assertTrue(true))(_ && _))
    },
    test("page unload aborts the active ceremony and removes the delegated listener") {
      for
        fixture <- mounted("/watch/open", None)
        (page, form, browser) = fixture
        _       <- ZIO.succeed(submit(form, None))
        first   <- browser.first.await
        _       <- ZIO.succeed(browser.initial.resolve(json(403, challenge)))
        options <- browser.ceremony.await
        _       <- ZIO.succeed(window.dispatchEvent(new Event("pagehide")))
        _       <- page.awaitIdle
        _       <- ZIO.succeed(browser.credential.resolve(validCredential()))
        _       <- ZIO.fromPromiseJS(js.Promise.resolve[Unit](())).mapError(_ => ApprovalError.Network)
      yield
        val listenerRemoved = !dispatch(form, None)
        assertTrue(
          !page.isOpen,
          options.signal.exists(_.aborted),
          browser.requestCount() == 1,
          browser.navigationCount() == 0,
          listenerRemoved,
          first.options.body.exists(_.toString.endsWith("tag=two")),
        )
    },
    test("failed installation unwinds delegated listeners registered before the feed opens") {
      for
        fixture <- mounted("/watch/open", None)
        (page, form, _) = fixture
        _ <- ZIO.succeed {
          page.close()
          val feed = document.createElement(HtmlTag.div)
          feed.id = "feed"
          feed.setAttribute("data-stream", "http://[")
          document.body.foreach(_.appendChild(feed))
        }
        result    <- Client.install().either
        _         <- ZIO.addFinalizer(ZIO.foreachDiscard(result.toOption)(installed => ZIO.succeed(installed.close())))
        prevented <- ZIO.succeed(dispatch(form, None))
      yield assertTrue(result == Left(ApprovalError.Unsupported), !prevented)
    },
    test("a restored cached document reloads after closing its page scope and removes its restoration listener") {
      for
        fixture <- mounted("/watch/open", None)
        (page, _, browser) = fixture
        beforeRestore <- ZIO.scoped {
          for
            _ <- Client.restoreOnReturn(browser.ports)
            _ <- ZIO.succeed {
              page.close()
              val _ = window.dispatchEvent(
                new BrowserPageEvent(
                  "pageshow",
                  new BrowserPageEventInit:
                    persisted = false,
                )
              )
            }
            before <- ZIO.succeed(browser.navigationCount())
            _      <- ZIO.succeed(
              window.dispatchEvent(
                new BrowserPageEvent(
                  "pageshow",
                  new BrowserPageEventInit:
                    persisted = true,
                )
              )
            )
          yield before
        }
        _ <- ZIO.succeed(
          window.dispatchEvent(
            new BrowserPageEvent(
              "pageshow",
              new BrowserPageEventInit:
                persisted = true,
            )
          )
        )
      yield assertTrue(beforeRestore == 0, browser.navigationCount() == 1, browser.requestCount() == 0)
    },
    test("a denied submission releases the lock and a subsequent submission captures fresh inputs") {
      for
        fixture <- mounted("/watch/session/run", None)
        (page, form, browser) = fixture
        _     <- ZIO.succeed(submit(form, None))
        first <- browser.first.await
        _     <- ZIO.succeed(browser.initial.resolve(json(403, """{"error":"refused"}""")))
        _     <- page.awaitIdle
        _     <- ZIO.succeed {
          form.querySelector("textarea").foreach(_.textContent = Some("fresh"))
          val _ = submit(form, Some("send"))
        }
        second <- browser.second.await
      yield assertTrue(
        !first.options.body.exists(_.toString.contains("mode=")),
        second.options.body.exists(_.toString.contains("prompt=fresh")),
        second.options.body.exists(_.toString.endsWith("mode=send")),
        browser.requestCount() == 2,
      )
    },
    test("DER conversion pads scalars and rejects negative, zero, nonminimal, oversized and trailing encodings") {
      val valid   = Vector(0x30, 6, 2, 1, 1, 2, 1, 2).map(_.toByte)
      val padded  = Vector(0x30, 7, 2, 2, 0, 0x80, 2, 1, 2).map(_.toByte)
      val invalid = List(
        Vector.empty,
        valid.updated(0, 0x31.toByte),
        valid.updated(1, 7.toByte),
        valid.updated(4, 0x80.toByte),
        valid.updated(4, 0.toByte),
        Vector(0x30, 7, 2, 2, 0, 1, 2, 1, 2).map(_.toByte),
        valid :+ 0.toByte,
        Vector(0x30, 0x81, 6, 2, 1, 1, 2, 1, 2).map(_.toByte),
        Vector(0x30, 38, 2, 33).map(_.toByte) ++ Vector.fill(33)(1.toByte) ++ Vector(2, 1, 2).map(_.toByte),
      )
      assertTrue(
        Approval
          .derToRaw(valid)
          .contains(Vector.fill(31)(0.toByte) ++ Vector(1.toByte) ++ Vector.fill(31)(0.toByte) ++ Vector(2.toByte)),
        Approval.derToRaw(padded).exists(_.lift(31).contains(0x80.toByte)),
        invalid.forall(Approval.derToRaw(_).isLeft),
      )
    },
  )

  private val hostileActions = List(
    "https://evil.example/watch/open",
    "//evil.example/watch/open",
    "/watching/open",
    "/watch/open/extra",
    "/watch/../watch/open",
    "/watch/%6fpen",
    "/watch/session%2frun",
    "/watch/session/queue/item/other",
    "/watch/open#fragment",
    "http://user@localhost/watch/open",
    "javascript:alert(1)",
    "/watch/\\evil/open",
  )

  private final case class Captured(url: String, options: RequestInit)
  private final case class Gate[A](promise: js.Promise[A], resolve: A => Unit, reject: () => Unit):
    def await: IO[ApprovalError, A] = ZIO.fromPromiseJS(promise).mapError(_ => ApprovalError.Network)

  private def gate[A](): Gate[A] =
    var resolve = Option.empty[js.Function1[A | js.Thenable[A], ?]]
    var reject  = Option.empty[js.Function1[scala.Any, ?]]
    val promise = new js.Promise[A]((yes, no) =>
      resolve = Some(yes)
      reject = Some(no)
    )
    Gate(promise, value => resolve.foreach(_(value)), () => reject.foreach(_("denied")))

  private final case class Browser(
      ports: BrowserPorts,
      first: Gate[Captured],
      second: Gate[Captured],
      initial: Gate[Response],
      approved: Gate[Response],
      ceremony: Gate[GetOptions],
      credential: Gate[CredentialResult | Null],
      navigation: Gate[String],
      requestCount: () => Int,
      ceremonyCount: () => Int,
      navigationCount: () => Int,
  )

  private def browser(supported: Boolean): Browser =
    val first       = gate[Captured]()
    val second      = gate[Captured]()
    val initial     = gate[Response]()
    val approved    = gate[Response]()
    val ceremony    = gate[GetOptions]()
    val credential  = gate[CredentialResult | Null]()
    val navigation  = gate[String]()
    var requests    = 0
    var ceremonies  = 0
    var navigations = 0
    val enabled     = supported
    val ports       = new BrowserPorts:
      def supported: Boolean                                             = enabled
      def fetch(url: String, options: RequestInit): js.Promise[Response] =
        requests += 1
        if requests == 1 then
          first.resolve(Captured(url, options))
          initial.promise
        else
          second.resolve(Captured(url, options))
          approved.promise
      def get(options: GetOptions): js.Promise[CredentialResult | Null] =
        ceremonies += 1
        ceremony.resolve(options)
        credential.promise
      def navigate(url: String): Unit =
        navigations += 1
        navigation.resolve(url)
      def reload(): Unit = navigate(window.location.href)
    Browser(
      ports,
      first,
      second,
      initial,
      approved,
      ceremony,
      credential,
      navigation,
      () => requests,
      () => ceremonies,
      () => navigations,
    )

  private def mounted(
      action: String,
      selected: Option[String],
      supported: Boolean = true,
  ): ZIO[Scope, ApprovalError, (Installed, HTMLFormElement, Browser)] =
    for
      form <- ZIO.acquireRelease(
        ZIO
          .attempt {
            document.body.foreach(_.textContent = Some(""))
            val host = document.createElement(HtmlTag.div)
            host.id = "host"
            val form = document.createElement(HtmlTag.form)
            form.method = "post"
            form.setAttribute("action", action)
            form.innerHTML = """<input name="csrf" value="token+&"><input name="keys" value="vim"><textarea name="prompt">λ 🌲
next</textarea><input type="checkbox" name="check" value="yes" checked><input type="checkbox" name="unchecked" value="no"><input name="disabled" value="omit" disabled><input value="nameless"><input name="tag" value="one"><input name="tag" value="two"><button name="mode" value="send">Send</button><button name="mode" value="stop">Stop and send</button>"""
            selected.foreach(value => form.setAttribute("data-test-submitter", value))
            val _ = host.appendChild(form)
            document.body.foreach(_.appendChild(host))
            form
          }
          .mapError(_ => ApprovalError.Malformed)
      )(_ => ZIO.succeed(document.body.foreach(_.textContent = Some(""))))
      ports <- ZIO.succeed(browser(supported))
      page  <- Client.start(ports.ports)
    yield (page, form, ports)

  private def approvedPending: ZIO[Scope, ApprovalError, (Installed, HTMLFormElement, Browser)] =
    for
      fixture <- mounted("/watch/open", None)
      (_, form, browser) = fixture
      _ <- ZIO.succeed(dispatch(form, None))
      _ <- browser.first.await
      _ <- ZIO.succeed(browser.initial.resolve(json(403, challenge)))
      _ <- browser.ceremony.await
      _ <- ZIO.succeed(browser.credential.resolve(validCredential()))
      _ <- browser.second.await
    yield fixture

  private def currentForm: IO[ApprovalError, HTMLFormElement] =
    ZIO
      .fromOption(document.querySelector("form").collect { case form: HTMLFormElement => form })
      .orElseFail(ApprovalError.Malformed)

  private def submit(form: HTMLFormElement, mode: Option[String]): Boolean =
    var prevented                           = false
    val observer: js.Function1[Event, Unit] = event => prevented = event.defaultPrevented
    document.addEventListener("submit", observer)
    try
      mode.flatMap(value =>
        form.querySelector(s"button[value='$value']").collect { case button: HTMLElement => button }
      ) match
        case Some(button) => form.requestSubmit(button)
        case None         => form.requestSubmit()
    finally document.removeEventListener("submit", observer)
    prevented

  private def dispatch(form: HTMLFormElement, mode: Option[String]): Boolean =
    val options = new SubmitOptions:
      bubbles = true
      cancelable = true
      val submitter = mode
        .flatMap(value => form.querySelector(s"button[value='$value']").collect { case button: HTMLElement => button })
        .orNull
    val event = new TestSubmitEvent("submit", options)
    val _     = form.dispatchEvent(event)
    event.defaultPrevented

  private def message(form: HTMLFormElement): Option[String] =
    val inForm = form.querySelector("[data-watch-approval]").flatMap(_.textContent).filter(_.nonEmpty)
    val alert  = document.querySelector("[data-watch-approval]").flatMap(_.textContent).filter(_.nonEmpty)
    inForm.orElse(alert)
  private def prompt(form: HTMLFormElement): Option[String] =
    form.querySelector("textarea").collect { case area: HTMLTextAreaElement => area.value }
  private def headers(options: RequestInit): Headers  = new Headers(options.headers.getOrElse(js.undefined))
  private def html(code: Int, body: String): Response = new Response(
    body,
    new ResponseInit:
      status = code
      this.headers = js.Dictionary("Content-Type" -> "text/html; charset=utf-8"),
  )

  private def json(code: Int, body: String): Response = new Response(
    body,
    new ResponseInit:
      status = code
      this.headers = js.Dictionary("Content-Type" -> "application/json"),
  )

  private def buffer(bytes: Vector[Byte]): ArrayBuffer =
    val array = new Uint8Array(bytes.size)
    bytes.zipWithIndex.foreach { (b, i) => array(i) = (b & 0xff).toShort }
    array.buffer

  private def vector(buffer: ArrayBuffer): Vector[Byte] =
    val bytes = new Uint8Array(buffer)
    Vector.tabulate(bytes.length)(i => bytes(i).toByte)

  private def validCredential(
      der: Vector[Byte] = Vector(0x30, 6, 2, 1, 1, 2, 1, 2).map(_.toByte),
      handle: Option[Vector[Byte]] = Some(Vector(3.toByte)),
  ): CredentialResult =
    val result = new AssertionResult:
      val authenticatorData: js.UndefOr[ArrayBuffer] = buffer(Vector.fill(37)(1.toByte))
      val clientDataJSON: js.UndefOr[ArrayBuffer]    = buffer("client json".getBytes(StandardCharsets.UTF_8).toVector)
      val signature: js.UndefOr[ArrayBuffer]         = buffer(der)
      val userHandle: js.UndefOr[ArrayBuffer | Null] = handle match
        case Some(bytes) => buffer(bytes)
        case None        => js.undefined
    new CredentialResult:
      val `type`: js.UndefOr[String]            = "public-key"
      val rawId: js.UndefOr[ArrayBuffer]        = buffer(Vector(0xfb.toByte, 0xff.toByte))
      val response: js.UndefOr[AssertionResult] = result

  private def expectedHeader: String =
    def b64(data: Vector[Byte]): String = Base64.getUrlEncoder.withoutPadding().encodeToString(data.toArray)
    val raw = Vector.fill(31)(0.toByte) ++ Vector(1.toByte) ++ Vector.fill(31)(0.toByte) ++ Vector(2.toByte)
    js.JSON.stringify(
      js.Dynamic.literal(
        challenge = challengeId,
        assertion = js.Dynamic.literal(
          credentialId = "-_8",
          authenticatorData = b64(Vector.fill(37)(1.toByte)),
          clientDataJSON = b64("client json".getBytes(StandardCharsets.UTF_8).toVector),
          signature = b64(raw),
          userHandle = "Aw",
        ),
      )
    )

  private trait SubmitOptions extends EventInit:
    val submitter: HTMLElement | Null

  @js.native
  @JSGlobal("SubmitEvent")
  private class TestSubmitEvent(@unused kind: String, @unused options: SubmitOptions) extends Event
end ApprovalSpec
