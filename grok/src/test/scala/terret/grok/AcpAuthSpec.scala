package terret.grok

import zio.json.ast.Json
import zio.test.*

object AcpAuthSpec extends ZIOSpecDefault:
  private val automatic = AcpAuthStrategy.Automatic
  private val cached    = method("cached_token")
  private val apiKey    = method("xai.api_key", Some("agent"))
  private val browser   = method("grok.com", Some("agent"))
  private val custom    = method("vendor.custom-auth")

  def spec = suite("ACP auth selection")(
    test("automatic prefers cached_token and then xai.api_key by advertised ID") {
      assertTrue(
        AcpAuth.select(automatic, offered(apiKey, cached, browser, custom)) == Right(Some("cached_token")),
        AcpAuth.select(automatic, offered(method("cached_token", Some("terminal")), apiKey)) ==
          Right(Some("xai.api_key")),
      )
    },
    test("automatic fails when a nonempty list offers only unknown or interactive methods") {
      val failed = AcpAuth.select(automatic, offered(custom, browser))
      assertTrue(
        failed == Left(AcpAuth.Error.NoKnownMethod(List("grok.com", "vendor.custom-auth"))),
        failed.left.exists { error =>
          error.message.contains("grok.com") && error.message.contains("vendor.custom-auth") &&
          error.message.contains("grok login")
        },
        AcpAuth.select(automatic, offered(method("xai.api_key", Some("browser")))) ==
          Left(AcpAuth.Error.NoKnownMethod(List("xai.api_key"))),
      )
    },
    test("an explicit override selects an offered headless method regardless of automatic preferences") {
      val selected = AcpAuthStrategy.from("vendor.custom-auth").map { strategy =>
        AcpAuth.select(strategy, offered(cached, custom))
      }
      assertTrue(selected == Right(Right(Some("vendor.custom-auth"))))
    },
    test("an explicit override fails for absent and interactive methods") {
      val strategy = AcpAuthStrategy.from("vendor.custom-auth")
      val absent   = strategy.map(AcpAuth.select(_, offered(cached, browser)))
      val terminal = strategy.map(AcpAuth.select(_, offered(method("vendor.custom-auth", Some("terminal")))))
      val unknown  = strategy.map(AcpAuth.select(_, offered(method("vendor.custom-auth", Some("other")))))
      assertTrue(
        absent == Right(Left(AcpAuth.Error.MethodNotOffered(List("cached_token", "grok.com")))),
        terminal == Right(Left(AcpAuth.Error.InteractiveMethod(List("vendor.custom-auth")))),
        unknown == Right(Left(AcpAuth.Error.InteractiveMethod(List("vendor.custom-auth")))),
        AcpAuthStrategy.from("grok.com") == Left(AcpAuthStrategy.Error.BrowserLogin),
      )
    },
    test("missing or empty authMethods skips authentication even with an explicit override") {
      val skipped = List(Json.Obj(), offered())
      val forced  = AcpAuthStrategy.from("xai.api_key")
      assertTrue(
        skipped.forall(AcpAuth.select(automatic, _) == Right(None)),
        skipped.forall(result => forced.map(AcpAuth.select(_, result)) == Right(Right(None))),
      )
    },
    test("malformed advertisements fail even when a valid preferred method is also present") {
      val malformed = List(
        Json.Null,
        Json.Obj("authMethods" -> Json.Null),
        Json.Obj("authMethods" -> Json.Obj()),
        Json.Obj("authMethods" -> Json.Str("cached_token")),
        offered(Json.Str("cached_token")),
        offered(cached, Json.Obj()),
        offered(cached, Json.Obj("id" -> Json.Num(1))),
        offered(cached, method(" ")),
        offered(cached, Json.Obj("id" -> Json.Str("api-key"), "type" -> Json.Null)),
        offered(cached, method("api-key", Some(""))),
        offered(cached, method("cached_token", Some("terminal"))),
      )
      assertTrue(malformed.forall(AcpAuth.select(automatic, _) == Left(AcpAuth.Error.MalformedMethods)))
    },
  )

  private def method(id: String, kind: Option[String] = None): Json.Obj =
    kind match
      case None        => Json.Obj("id" -> Json.Str(id))
      case Some(value) => Json.Obj("id" -> Json.Str(id), "type" -> Json.Str(value))

  private def offered(methods: Json*): Json.Obj = Json.Obj("authMethods" -> Json.Arr(methods*))
end AcpAuthSpec
