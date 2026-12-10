package terret.app.watch

import ascent.*
import ascent.dsl.*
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
      if choices.passkey then
        E.button(A.`type`("button"), data("data-watch-login", token), "Sign in with a passkey")
      else empty,
      if choices.github then form("/watch/github/start", token)(E.button("Sign in with GitHub")) else empty,
      if choices.access then E.p(E.a(A.href("/watch"), "Continue through Cloudflare Access")) else empty,
      if choices.bootstrap then
        form("/watch/bootstrap", token)(
          E.label(
            "One-time enrollment code",
            E.input(
              A.name("code"),
              A.`type`("password"),
              A.required(true),
              A.autocomplete("off"),
            ),
          ),
          E.button("Unlock first passkey enrollment"),
        )
      else empty,
      choices.enroll.fold(empty)(csrf =>
        E.div(data("data-watch-bootstrap", ""), WatchPage.passkeys(EnrollmentState.Empty, csrf))
      ),
      E.p(Aria.role("status"), data("data-watch-login-status", "")),
    )

  def signedIn: UIO[Response] =
    document("Signed in to Terret Watch", E.p(E.a(A.href("/watch"), "Open watch")))

  private def document(title: String, controls: UI[Any]*): UIO[Response] =
    val body = E.main(
      data("data-state", "notice"),
      E.h1(title),
      controls.foldRight(UI.Empty: UI[Any])((kid, rest) => fragment(kid, rest)),
    )
    Html.render(body).map { markup =>
      Response.html(
        s"""<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1"><title>$title</title><link rel="stylesheet" href="/watch.css"></head><body>$markup<script src="/watch.js" defer></script></body></html>"""
      )
    }

  private def form(path: String, csrf: String)(controls: UI[Any]*): UI[Any] =
    E.form(
      A.method("post"),
      A.action(path),
      data("data-watch-auth-form", ""),
      E.input(A.`type`("hidden"), A.name("csrf"), A.value(csrf)),
      controls.foldRight(UI.Empty: UI[Any])((kid, rest) => fragment(kid, rest)),
    )

  private def empty: UI[Any] = fragment()

  private def data(name: String, value: String): Attr[Any] =
    Attr.StaticAttr(name, AttrValue.Str(value))
end WatchLoginPage
