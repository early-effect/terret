package terret.app.watch

import ascent.dom.*
import zio.{Chunk, IO, Scope, ZIO, ZIOAppDefault}

import scala.annotation.{tailrec, unused}
import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal

/** Feed controls and scoped passkey approval for watch mutations. */
object Client extends ZIOAppDefault:
  val PinSlack = 48.0
  val Step     = 48.0

  /** `./histos run` links this under Node, where `document` may be absent. The page always has one. */
  def run =
    ZIO.suspendSucceed {
      if js.typeOf(js.Dynamic.global.document) == "undefined" then ZIO.unit
      else
        val page = for
          _ <- restoreOnReturn(BrowserPorts.live)
          _ <- ZIO.scoped(start(BrowserPorts.live).flatMap(_.awaitClosed))
          _ <- ZIO.never
        yield ()
        ZIO.scoped(page)
    }

  // A cached document has closed its scoped workers. Reloading installs a fresh page scope.
  private[watch] def restoreOnReturn(browser: BrowserPorts): ZIO[Scope, ApprovalError, Unit] =
    val attach = ZIO
      .attempt {
        val listener: js.Function1[Event, Unit] =
          case event: BrowserPageEvent if event.persisted => browser.reload()
          case _                                          => ()
        window.addEventListener("pageshow", listener)
        listener
      }
      .mapError(_ => ApprovalError.Unsupported)
    ZIO.acquireRelease(attach)(listener => ZIO.succeed(window.removeEventListener("pageshow", listener))).unit

  private[watch] def start(
      browser: BrowserPorts,
      creation: CreationBrowser = CreationBrowser.live,
  ): ZIO[Scope, ApprovalError, Installed] =
    for
      page <- ZIO.acquireRelease(install())(p => ZIO.succeed(p.close()))
      approval   = new Approval(browser)
      enrollment = new EnrollPasskey(creation, approval)
      open       = () => page.isOpen
      worker     = page.nextAction.flatMap { action =>
        val run = action match
          case WatchAction.Submit(request) =>
            approval.submit(request, open).catchAll(error => ZIO.succeed(page.showError(request.form, error)))
          case WatchAction.Enroll(control) =>
            val confirm = ZIO.succeed { if open() then control.show("Approve with an existing passkey.") }
            enrollment
              .enroll(control.csrf, open, confirm)
              .foldZIO(
                error => ZIO.succeed { if open() then control.show(error.message) },
                _ =>
                  if !open() then ZIO.unit
                  else if control.bootstrap then ZIO.attempt(browser.navigate("/watch/login")).ignore
                  else ZIO.succeed(control.enrolled()),
              )
              .ensuring(ZIO.succeed { if open() then control.ready() })
          case WatchAction.SignIn(control) =>
            approval
              .signIn(control.csrf, open)
              .catchAll(error => ZIO.succeed { if open() then control.show(error.message) })
              .ensuring(ZIO.succeed { if open() then control.button.disabled = false })
        run.ensuring(ZIO.succeed(page.finishSubmission()))
      }.forever
      _ <- worker.raceFirst(page.awaitClosed).ensuring(ZIO.succeed(page.finishSubmission())).forkScoped
    yield page

  /** Within `PinSlack` of the bottom. The scroll listener and the jump control use this. */
  def atBottom(scrollHeight: Int, scrollTop: Double, clientHeight: Int): Boolean =
    scrollHeight.toDouble - scrollTop - clientHeight.toDouble < PinSlack

  /** The picker may only send the browser to a watch path. Anything else is ignored. */
  def pickerHref(raw: String): Option[String] =
    Option.when(raw.startsWith("/watch"))(raw).filter(Approval.destination(_, "https://watch.invalid/").nonEmpty)

  /** `current` with `q` set, or removed when `raw` is empty. The path is unchanged. */
  def searchHref(current: String, raw: String): Option[String] =
    Option.when(URL.canParse(current)) {
      val url = new URL(current)
      if raw.nonEmpty then url.searchParams.set("q", raw) else url.searchParams.delete("q")
      url.href
    }

  /** One `datastar-patch-elements` frame. `mode` defaults to `outer`. Unknown fields are ignored. */
  def readPatch(data: String): PatchFrame =
    val (elements, selector, mode) =
      data.split('\n').foldLeft((Chunk.empty[String], "", "outer")) { case ((elements, selector, mode), line) =>
        if line.isEmpty then (elements, selector, mode)
        else
          val space = line.indexOf(' ')
          val field = if space < 0 then line else line.substring(0, space)
          val value = if space < 0 then "" else line.substring(space + 1)
          field match
            case "elements" => (elements :+ value, selector, mode)
            case "selector" => (elements, value.trim, mode)
            case "mode"     => (elements, selector, value.trim)
            case _          => (elements, selector, mode)
      }
    PatchFrame(elements.mkString("\n"), selector, mode)

  /** The `href` of `[data-selected='true']`, when that node has one. */
  def selectedHref(): Option[String] =
    document.querySelector("[data-selected='true']").flatMap(_.getAttribute("href")).filter(_.nonEmpty)

  /** Wire the page. `close` removes listeners and closes its approval inbox. */
  private[watch] def install(): IO[ApprovalError, Installed] = ZIO.suspendSucceed {
    var pinned        = true
    var pending       = 0
    var busy          = false
    var idleListeners = List.empty[IO[ApprovalError, Unit] => Unit]
    val idle          = ZIO.asyncInterrupt[Any, ApprovalError, Unit] { complete =>
      if !busy then Right(ZIO.unit)
      else
        idleListeners = complete :: idleListeners
        Left(ZIO.succeed { idleListeners = idleListeners.filterNot(_ == complete) })
    }
    def finish(): Unit =
      busy = false
      val listeners = idleListeners
      idleListeners = Nil
      listeners.foreach(_(ZIO.unit))
    val inbox = SubmissionInbox.make()
    val stops = List.newBuilder[() => Unit]

    def showError(form: HTMLFormElement, error: ApprovalError): Unit =
      if inbox.isOpen then
        val queueAlert = Option
          .when(form.getAttribute("data-watch-mcp-form").nonEmpty)(
            document.querySelector("[data-watch-mcp-error]")
          )
          .flatten
        val message = queueAlert.orElse(form.querySelector("[data-watch-approval]")).getOrElse {
          val node = document.createElement(HtmlTag.p)
          node.setAttribute("data-watch-approval", "error")
          node.setAttribute("role", "alert")
          val _ = form.appendChild(node)
          node
        }
        message.textContent = Some(error.message)

    def listen(target: EventTarget, kind: String)(handler: Event => Unit): Unit =
      val listener: js.Function1[Event, Unit] = event => handler(event)
      stops += (() => target.removeEventListener(kind, listener))
      target.addEventListener(kind, listener)

    def mark(): Unit =
      document.querySelector("[data-follow]").foreach { node =>
        node.setAttribute("data-follow", if pinned then "live" else "paused")
      }

    def setPending(next: Int): Unit =
      pending = next
      each(document.querySelectorAll("[data-pending]")) { node =>
        node.setAttribute("data-pending", next.toString)
        node.textContent = Some(if next == 0 then "" else s"$next new")
      }

    def applyPatch(data: String, expected: Option[String] = None): Unit =
      val frame    = readPatch(data)
      val selector = if frame.selector.isEmpty then "#feed" else frame.selector
      if frame.elements.nonEmpty && expected.forall(_ == selector) then
        document.querySelector(selector).foreach { target =>
          val parsed = new DOMParser().parseFromString(frame.elements, "text/html")
          parsed.body.flatMap(body => body.children.item(0)).foreach { fresh =>
            val before = target.querySelectorAll("[data-row]").length
            if frame.mode == "inner" then
              clear(target)
              parsed.body.foreach(body => drain(body, target))
            else target.replaceWith(fresh)
            if selector == "#feed" then
              val host  = document.querySelector(selector).getOrElse(fresh)
              val after = host.querySelectorAll("[data-row]").length
              if !pinned then setPending(pending + math.max(0, after - before))
              else host.scrollTop = host.scrollHeight.toDouble
          }
        }

    def connect(source: String, selector: String): Unit =
      val stream = new EventSource(source)
      stops += (() => stream.close())
      listen(stream, "datastar-patch-elements") {
        case message: MessageEvent if inbox.isOpen && js.typeOf(message.data) == "string" =>
          applyPatch(message.data.toString, Some(selector))
        case _ => ()
      }

    val setup = ZIO.attempt {
      listen(document, "submit") { event =>
        event.target match
          case Some(form: HTMLFormElement) if form.getAttribute("data-watch-auth-form").isEmpty =>
            val submitter =
              if js.typeOf(js.Dynamic.global.SubmitEvent) == "function" then
                event match
                  case submitted: BrowserSubmitEvent => Option(submitted.submitterOrNull)
                  case _                             => None
              else None
            val method = submitter.flatMap(_.getAttribute("formmethod")).getOrElse(form.method)
            if form.method.equalsIgnoreCase("post") || method.equalsIgnoreCase("post") then
              event.preventDefault()
              if !busy && inbox.isOpen then
                val snapshot = scala.util
                  .Try(Approval.snapshot(form, submitter, window.location.href))
                  .toEither
                  .left
                  .map(_ => ApprovalError.Malformed)
                  .flatten
                snapshot match
                  case Left(error)    => showError(form, error)
                  case Right(request) =>
                    busy = true
                    if request.action != SubmissionAction.Steer then
                      document.querySelector("[data-watch-mcp-error]").foreach(_.textContent = None)
                    inbox.offer(WatchAction.Submit(request))
          case _ => ()
      }
      LoginControl.find().foreach { control =>
        listen(control.button, "click") { _ =>
          if !busy && inbox.isOpen then
            busy = true
            control.button.disabled = true
            control.show("Use an enrolled passkey to sign in.")
            inbox.offer(WatchAction.SignIn(control))
        }
        stops += (() => control.button.disabled = true)
      }
      EnrollmentControl.find().foreach { control =>
        listen(control.button, "click") { _ =>
          if !busy && inbox.isOpen then
            busy = true
            control.waiting()
            inbox.offer(WatchAction.Enroll(control))
        }
        stops += (() => control.button.disabled = true)
        control.ready()
      }
      def unload(): Unit =
        inbox.close()
        stops.result().foreach(stop => stop())
      listen(window, "pagehide")(_ => unload())
      listen(window, "beforeunload")(_ => unload())

      document.querySelector("[data-approval-stream]").flatMap(_.getAttribute("data-approval-stream")).foreach {
        source =>
          connect(source, "#mcp-approvals")
      }
      val feed     = document.getElementById("feed")
      val scroller = feed.orElse(document.body)
      scroller.foreach { node =>
        feed.foreach { box =>
          listen(box, "scroll") { _ =>
            pinned = atBottom(box.scrollHeight, box.scrollTop, box.clientHeight)
            mark()
            if pinned then setPending(0)
          }
          box.getAttribute("data-stream").filter(_.nonEmpty).foreach(connect(_, "#feed"))
        }
        each(document.querySelectorAll("[data-jump='latest']")) { jump =>
          listen(jump, "click") { _ =>
            node.scrollTop = node.scrollHeight.toDouble
            pinned = true
            mark()
            setPending(0)
          }
        }
        document.querySelector("[data-chrome-part='picker']").foreach { picker =>
          listen(picker, "change")(_ => pickerHref(controlValue(picker)).foreach(go))
        }
        document.querySelector("[data-search='q']").foreach { search =>
          listen(search, "change")(_ => searchHref(window.location.href, controlValue(search)).foreach(go))
        }
        listen(document, "keydown") {
          case key: KeyboardEvent => onKey(key, node)
          case _                  => ()
        }
      }
      new Installed(stops.result(), data => applyPatch(data), inbox, () => finish(), idle, showError)
    }
    setup.mapError(_ => ApprovalError.Unsupported).onError { _ =>
      ZIO.succeed(inbox.close()) *>
        ZIO.foreachDiscard(stops.result())(stop => ZIO.attempt(stop()).ignore)
    }
  }

  private def onKey(ev: KeyboardEvent, scroller: Element): Unit =
    val focus = ev.target match
      case Some(el: Element) if field(el.tagName) => KeyFocus.Field
      case _                                      => KeyFocus.Page
    pageKeys match
      case Some(mode) =>
        WatchKeys.decide(mode, focus, ev.key, ev.ctrlKey, ev.metaKey, ev.altKey).foreach(perform(_, scroller))
      case None =>
        if focus == KeyFocus.Field && ev.key == "Escape" && !ev.ctrlKey && !ev.metaKey && !ev.altKey then blur()

  private def pageKeys: Option[Keys] =
    val raw =
      document.documentElement.flatMap(_.getAttribute("data-keys")).filter(_.nonEmpty).getOrElse(Keys.Vim.wire)
    raw match
      case "vim"   => Some(Keys.Vim)
      case "plain" => Some(Keys.Plain)
      case _       => None

  private def field(tag: String): Boolean =
    tag == "INPUT" || tag == "TEXTAREA" || tag == "SELECT" || tag == "BUTTON"

  private def perform(action: KeyAction, scroller: Element): Unit =
    action match
      case KeyAction.ScrollDown => scroller.scrollTop = scroller.scrollTop + Step
      case KeyAction.ScrollUp   => scroller.scrollTop = scroller.scrollTop - Step
      case KeyAction.Open       => selectedHref().foreach(go)
      case KeyAction.Search     => focus("[data-search='q']")
      case KeyAction.Insert     => focus("[data-composer] textarea")
      case KeyAction.Blur       => blur()

  private def go(url: String): Unit =
    Approval.destination(url, window.location.href).foreach(window.location.assign)

  private def focus(selector: String): Unit =
    document.querySelector(selector) match
      case Some(field: HTMLElement) => field.focus()
      case _                        => ()

  private def blur(): Unit =
    document.activeElement match
      case Some(field: HTMLElement) => field.blur()
      case _                        => ()

  private def controlValue(node: Element): String =
    node match
      case select: HTMLSelectElement => select.value
      case input: HTMLInputElement   => input.value
      case area: HTMLTextAreaElement => area.value
      case _                         => ""

  private def each(nodes: NodeList)(use: Element => Unit): Unit =
    @tailrec
    def go(index: Int): Unit =
      if index < nodes.length then
        nodes.item(index) match
          case Some(el: Element) => use(el)
          case _                 => ()
        go(index + 1)
    go(0)

  private def clear(node: Node): Unit =
    @tailrec
    def go(): Unit =
      node.firstChild match
        case Some(child) =>
          val _ = node.removeChild(child)
          go()
        case None => ()
    go()

  private def drain(from: Node, to: Node): Unit =
    @tailrec
    def go(): Unit =
      from.firstChild match
        case Some(child) =>
          val _ = to.appendChild(child)
          go()
        case None => ()
    go()
end Client

private[watch] trait BrowserPageEventInit extends EventInit:
  var persisted: js.UndefOr[Boolean] = js.undefined

@js.native
@JSGlobal("PageTransitionEvent")
private[watch] class BrowserPageEvent extends Event:
  def this(@unused kind: String, @unused options: BrowserPageEventInit) = this()
  def persisted: Boolean = js.native

/** Listeners installed on one page. */
final class Installed private[watch] (
    stops: List[() => Unit],
    patch: String => Unit,
    inbox: SubmissionInbox,
    finish: () => Unit,
    private[watch] val awaitIdle: IO[ApprovalError, Unit],
    report: (HTMLFormElement, ApprovalError) => Unit,
):
  def applyPatch(data: String): Unit = if isOpen then patch(data)

  private[watch] def isOpen: Boolean                                              = inbox.isOpen
  private[watch] def nextAction: IO[ApprovalError, WatchAction]                   = inbox.next
  private[watch] def awaitClosed: IO[ApprovalError, Unit]                         = inbox.awaitClosed
  private[watch] def finishSubmission(): Unit                                     = finish()
  private[watch] def showError(form: HTMLFormElement, error: ApprovalError): Unit = report(form, error)

  def close(): Unit =
    inbox.close()
    stops.foreach(stop => stop())
end Installed

private[watch] enum WatchAction:
  case Submit(request: Submission)
  case Enroll(control: EnrollmentControl)
  case SignIn(control: LoginControl)

private[watch] final class SubmissionInbox private (
    val next: IO[ApprovalError, WatchAction],
    val awaitClosed: IO[ApprovalError, Unit],
    val offer: WatchAction => Unit,
    val close: () => Unit,
    opened: () => Boolean,
):
  def isOpen: Boolean = opened()

private[watch] object SubmissionInbox:
  def make(): SubmissionInbox =
    var open    = true
    var queued  = Option.empty[WatchAction]
    var waiting = Option.empty[IO[ApprovalError, WatchAction] => Unit]
    var closing = List.empty[IO[ApprovalError, Unit] => Unit]
    val next    = ZIO.asyncInterrupt[Any, ApprovalError, WatchAction] { complete =>
      if !open then Right(ZIO.interrupt)
      else
        queued match
          case Some(request) =>
            queued = None
            Right(ZIO.succeed(request))
          case None =>
            waiting = Some(complete)
            Left(ZIO.succeed { waiting = None })
    }
    val closed = ZIO.asyncInterrupt[Any, ApprovalError, Unit] { complete =>
      if !open then Right(ZIO.unit)
      else
        closing = complete :: closing
        Left(ZIO.succeed { closing = closing.filterNot(_ == complete) })
    }
    def offer(request: WatchAction): Unit =
      if open then
        waiting match
          case Some(complete) =>
            waiting = None
            complete(ZIO.succeed(request))
          case None => queued = Some(request)
    def close(): Unit =
      if open then
        open = false
        queued = None
        waiting.foreach(_(ZIO.interrupt))
        waiting = None
        val listeners = closing
        closing = Nil
        listeners.foreach(_(ZIO.unit))
    new SubmissionInbox(next, closed, offer, () => close(), () => open)

/** A parsed `datastar-patch-elements` payload. */
final case class PatchFrame(elements: String, selector: String, mode: String)
