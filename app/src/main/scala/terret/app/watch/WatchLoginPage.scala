package terret.app.watch

import ascent.ast.{Attr, UI}
import ascent.domtypes.AttrValue
import ascent.html.Html
import heddle.http.Response
import zio.UIO

private[watch] object WatchLoginPage:
  final case class Choices(
      passkey: Boolean,
      github: Boolean,
      access: Boolean,
      bootstrap: Boolean,
      enroll: Option[String],
  )

  def login(token: String, choices: Choices): UIO[Response] =
    document(
      "Sign in to Terret Watch",
      if choices.passkey then el("button", "type" -> "button", "data-watch-login" -> token)(t("Sign in with a passkey"))
      else empty,
      if choices.github then form("/watch/github/start", token)(el("button")(t("Sign in with GitHub"))) else empty,
      if choices.access then el("p")(el("a", "href" -> "/watch")(t("Continue through Cloudflare Access"))) else empty,
      if choices.bootstrap then
        form("/watch/bootstrap", token)(
          el("label")(
            t("One-time enrollment code"),
            el("input", "name" -> "code", "type" -> "password", "required" -> "required", "autocomplete" -> "off")(),
          ),
          el("button")(t("Unlock first passkey enrollment")),
        )
      else empty,
      choices.enroll.fold(empty)(csrf =>
        el("div", "data-watch-bootstrap" -> "")(WatchPage.passkeys(EnrollmentState.Empty, csrf))
      ),
      el("p", "role" -> "status", "data-watch-login-status" -> "")(),
    )

  def signedIn: UIO[Response] =
    document("Signed in to Terret Watch", el("p")(el("a", "href" -> "/watch")(t("Open watch"))))

  private def document(title: String, controls: UI[Any]*): UIO[Response] =
    val body = el("main", "data-state" -> "notice")(
      el("h1")(t(title)),
      UI.Fragment[Any](controls.toVector),
    )
    Html.render(body).map { markup =>
      Response.html(
        s"""<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1"><title>$title</title><link rel="stylesheet" href="/watch.css"></head><body>$markup<script src="/watch.js" defer></script></body></html>"""
      )
    }

  private def form(path: String, csrf: String)(controls: UI[Any]*): UI[Any] =
    el("form", "method" -> "post", "action" -> path, "data-watch-auth-form" -> "")(
      el("input", "type" -> "hidden", "name" -> "csrf", "value" -> csrf)(),
      UI.Fragment[Any](controls.toVector),
    )

  private def empty: UI[Any]                                                         = UI.Fragment[Any](Vector.empty)
  private def t(value: String): UI[Any]                                              = UI.Text(value)
  private def el(tag: String, attrs: (String, String)*)(children: UI[Any]*): UI[Any] =
    UI.Element[Any](
      tag,
      attrs.toVector.map((name, value) => Attr.StaticAttr(name, AttrValue.Str(value))),
      children.toVector,
    )
end WatchLoginPage
