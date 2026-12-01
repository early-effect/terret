package terret.app.watch

import ascent.dom.*

private[watch] final case class EnrollmentControl(
    button: HTMLButtonElement,
    csrf: String,
    state: Element,
    feedback: Element,
    bootstrap: Boolean,
):
  def waiting(): Unit =
    button.disabled = true
    show("Create a passkey on your device.")

  def ready(): Unit =
    button.disabled = false

  def show(message: String): Unit =
    feedback.textContent = Some(message)

  def enrolled(): Unit =
    state.textContent = Some("Passkeys are enrolled. Approve additional enrollment with an existing passkey.")
    show("Passkey enrolled.")
end EnrollmentControl

private[watch] object EnrollmentControl:
  def find(): Option[EnrollmentControl] =
    for
      container <- document.querySelector("[data-watch-passkeys]")
      button    <- container.querySelector("[data-enroll-passkey]").collect { case node: HTMLButtonElement => node }
      csrf      <- container.getAttribute("data-csrf").filter(_.nonEmpty)
      state     <- container.querySelector("[data-passkey-state]")
      feedback  <- container.querySelector("[data-passkey-feedback]")
    yield EnrollmentControl(button, csrf, state, feedback, document.querySelector("[data-watch-bootstrap]").nonEmpty)
