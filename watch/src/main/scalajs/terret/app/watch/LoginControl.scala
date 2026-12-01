package terret.app.watch

import ascent.dom.*

private[watch] final case class LoginControl(button: HTMLButtonElement, csrf: String, status: Element):
  def show(message: String): Unit = status.textContent = Some(message)

private[watch] object LoginControl:
  def find(): Option[LoginControl] =
    for
      button <- document.querySelector("[data-watch-login]").collect { case node: HTMLButtonElement => node }
      csrf   <- button.getAttribute("data-watch-login").filter(_.nonEmpty)
      status <- document.querySelector("[data-watch-login-status]")
    yield LoginControl(button, csrf, status)
