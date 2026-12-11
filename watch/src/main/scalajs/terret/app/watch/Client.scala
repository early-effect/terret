package terret.app.watch

import ascent.dom.*
import ascent.dsl.*
import ascent.js.AscentApp
import ascent.{sq, UI, Aria, E, Events, Source, Squawk}
import zio.{Chunk, IO, Scope, Unsafe, UIO, ZIO, ZIOAppDefault}

import scala.annotation.{tailrec, unused}
import scala.util.Try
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
            approval.submit(request, open).catchAll(error => page.showError(request.form, error))
          case WatchAction.Enroll(control) =>
            val confirm = ZIO.succeed {
              if open() then
                control.show("Approve with an existing passkey.")
                page.noteEnroll("Approve with an existing passkey.")
            }
            enrollment
              .enroll(control.csrf, open, confirm)
              .foldZIO(
                error =>
                  ZIO.succeed {
                    if open() then
                      control.show(error.message)
                      page.noteEnroll(error.message)
                  },
                _ =>
                  if !open() then ZIO.unit
                  else if control.bootstrap then ZIO.attempt(browser.navigate("/watch/login")).ignore
                  else
                    ZIO.succeed {
                      control.enrolled()
                      page.noteEnroll("Passkey enrolled.")
                    },
              )
              .ensuring(ZIO.succeed { if open() then control.ready() })
          case WatchAction.SignIn(control) =>
            approval
              .signIn(control.csrf, open)
              .catchAll(error =>
                ZIO.succeed {
                  if open() then
                    control.show(error.message)
                    page.noteLogin(error.message)
                }
              )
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

  /** A suggestion stays visible when it contains what was typed. An empty field shows the whole list. */
  def keepSuggestion(typed: String, suggestion: String): Boolean =
    val needle = typed.trim.toLowerCase
    needle.isEmpty || suggestion.toLowerCase.contains(needle)

  /** Anthropic Messages ids stay in the list. The catalog cannot store that route, so Save is not offered. */
  def aliasable(id: String): Boolean =
    val text = id.trim
    text.nonEmpty && !text.startsWith("us.anthropic.") && !text.startsWith("anthropic.") &&
    !text.startsWith("eu.anthropic.") && !text.startsWith("global.anthropic.")

  /** `current` with one query key set, or removed when `raw` is empty. The path is unchanged. */
  def queryHref(current: String, key: String, raw: String): Option[String] =
    Option.when(URL.canParse(current)) {
      val url   = new URL(current)
      val value = raw.trim
      if value.nonEmpty then url.searchParams.set(key, value) else url.searchParams.delete(key)
      url.href
    }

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

  /** Mount the chrome this client owns, then keep the server feed and approval list in its slot. */
  private[watch] def install(): IO[ApprovalError, Installed] =
    ZIO.runtime[Any].flatMap { runtime =>
      def now(effect: UIO[Unit]): Unit =
        Unsafe.unsafe { implicit unsafe =>
          val _ = runtime.unsafe.runOrFork(effect)
        }
      var pinnedNow     = true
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
      val inbox  = SubmissionInbox.make()
      val stops  = List.newBuilder[() => Unit]
      val opened =
        for
          pinned  <- sq(followed)
          pending <- sq(counted)
          alert   <- sq("")
          login   <- sq("")
          enroll  <- sq("")
          body    <- ZIO.fromOption(document.body).orElseFail(ApprovalError.Unsupported)
          host = document.createElement(HtmlTag.div)
          _ <- ZIO.succeed(body.appendChild(host)).ignore
          showError = (form: HTMLFormElement, error: ApprovalError) =>
            if inbox.isOpen then
              ZIO.succeed {
                if form.getAttribute("data-watch-mcp-form").nonEmpty then
                  document.querySelector("[data-watch-mcp-error]").foreach(_.textContent = Some(error.message))
              } *> alert.set(error.message)
            else ZIO.unit
          subs <- AscentApp.mount(
            chrome(
              pinned,
              pending,
              alert,
              login,
              enroll,
              inbox,
              () => busy,
              value => busy = value,
              showError,
            ),
            host,
          )
          _ <- ZIO.succeed(moveIntoSlot(body, host))
          _ <- pinned
            .observe { live =>
              ZIO.succeed {
                pinnedNow = live
                val value = if live then "live" else "paused"
                document.getElementById("feed").foreach(_.setAttribute("data-follow", value))
              }
            }
            .flatMap(subs.add)
          _ <- pending
            .observe { count =>
              ZIO.succeed {
                val text = if count == 0 then "" else s"$count new"
                each(document.querySelectorAll("[data-jump='latest']")) { node =>
                  node.setAttribute("data-pending", count.toString)
                  node.textContent = Some(text)
                }
              }
            }
            .flatMap(subs.add)
          _    <- login.observe(message => ZIO.succeed(write("[data-watch-login-status]", message))).flatMap(subs.add)
          _    <- enroll.observe(message => ZIO.succeed(write("[data-passkey-feedback]", message))).flatMap(subs.add)
          page <- ZIO
            .attempt {
              def listen(target: EventTarget, kind: String)(handler: Event => Unit): Unit =
                val listener: js.Function1[Event, Unit] = event => handler(event)
                stops += (() => target.removeEventListener(kind, listener))
                target.addEventListener(kind, listener)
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
                        if !pinnedNow then now(pending.update(count => count + math.max(0, after - before)))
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
              LoginControl.find().foreach(control => stops += (() => control.button.disabled = true))
              EnrollmentControl.find().foreach { control =>
                stops += (() => control.button.disabled = true)
                control.ready()
              }
              def unload(): Unit =
                inbox.close()
                stops.result().foreach(stop => stop())
              listen(window, "pagehide")(_ => unload())
              listen(window, "beforeunload")(_ => unload())
              document.querySelector("[data-approval-stream]").flatMap(_.getAttribute("data-approval-stream")).foreach {
                source => connect(source, "#mcp-approvals")
              }
              // Scroll does not bubble, and #feed stays the node the patch replaces.
              listen(document, "focusin") { event =>
                event.target match
                  case Some(input: HTMLInputElement) if input.getAttribute("data-combo-input").nonEmpty =>
                    filterCombo(input)
                  case _ => ()
              }
              listen(document, "focusout") { event =>
                event.target match
                  case Some(input: HTMLInputElement) if input.getAttribute("data-combo-input").nonEmpty =>
                    val inside = comboOf(input).exists(combo => focusInside(event, combo))
                    if !inside then comboOf(input).foreach(closeCombo)
                  case _ => ()
              }
              listen(document, "mousedown") { event =>
                event.target match
                  case Some(node: Node) if optionOf(node).nonEmpty => event.preventDefault()
                  case _                                           => ()
              }
              listen(document, "input") { event =>
                event.target match
                  case Some(input: HTMLInputElement) if input.getAttribute("data-combo-input").nonEmpty =>
                    filterCombo(input)
                    if input.getAttribute("data-combo-input").contains("upstream") then
                      val name = input.value.trim
                      document.querySelector("[data-control='save-alias']").foreach { button =>
                        button.textContent = Some(if name.isEmpty then "Save alias" else s"Save $name")
                        if aliasable(name) || name.isEmpty then button.removeAttribute("hidden")
                        else button.setAttribute("hidden", "")
                      }
                  case _ => ()
              }
              document.getElementById("feed").foreach { box =>
                listen(box, "scroll") { _ =>
                  val next = atBottom(box.scrollHeight, box.scrollTop, box.clientHeight)
                  now(pinned.set(next) *> (if next then pending.set(0) else ZIO.unit))
                }
                box.getAttribute("data-stream").filter(_.nonEmpty).foreach(connect(_, "#feed"))
              }
              now(loadModels)
              new Installed(
                stops.result(),
                data => applyPatch(data),
                inbox,
                () => finish(),
                idle,
                showError,
                message => now(login.set(message)),
                message => now(enroll.set(message)),
              )
            }
            .mapError(_ => ApprovalError.Unsupported)
        yield page
      opened.onError { _ =>
        ZIO.succeed(inbox.close()) *>
          ZIO.foreachDiscard(stops.result())(stop => ZIO.attempt(stop()).ignore)
      }
    }

  /** A Bedrock catalog or availability body. Missing fields are empty, so a partial document cannot throw. */
  private[watch] final case class ModelBody(
      models: Chunk[String],
      regions: Chunk[String],
      role: String,
      session: String,
      note: String,
      unavailable: String,
      checking: Boolean,
  )

  private[watch] def readModelBody(raw: String): Option[ModelBody] =
    Try {
      val value                      = js.JSON.parse(raw)
      def text(name: String): String =
        val field = value.selectDynamic(name)
        if js.typeOf(field) == "string" then field.toString else ""
      def flag(name: String): Boolean =
        val field = value.selectDynamic(name)
        js.typeOf(field) == "boolean" && field.toString == "true"
      def items(name: String): Chunk[String] =
        val field = value.selectDynamic(name)
        if !js.Array.isArray(field) then Chunk.empty
        else
          val size = field.selectDynamic("length").toString.toInt
          Chunk.fromIterable((0 until size).flatMap { index =>
            val item = field.selectDynamic(index.toString)
            Option.when(js.typeOf(item) == "string")(item.toString)
          })
      ModelBody(
        items("models"),
        items("regions"),
        text("role"),
        text("session"),
        text("note"),
        text("unavailable"),
        flag("checking"),
      )
    }.toOption

  private[watch] def showModels(body: ModelBody): Unit =
    fillCombo("region", body.regions)
    fillCombo("upstream", body.models)
    document.querySelector("[data-role]").foreach { node =>
      node.setAttribute("data-role", body.role)
      node.textContent = Some(body.role)
    }
    val signed = body.session == "SignedIn"
    document.querySelector("[data-sso]").foreach { node =>
      node.setAttribute("data-sso", if signed then "SignedIn" else "SignedOut")
      node.textContent = Some(if signed then "Refresh session" else "Sign in")
    }
    document.querySelector("[data-models='access']").foreach(_.textContent = Some(body.note))
    document.querySelector("[data-models='unavailable']").foreach(_.textContent = Some(body.unavailable))
    document.querySelector("[data-combo-input='upstream']").foreach {
      case input: HTMLInputElement => filterCombo(input)
      case _                       => ()
    }

  private def loadModels: UIO[Unit] =
    document.querySelector("[data-catalog]").flatMap(_.getAttribute("data-catalog")) match
      case None      => ZIO.unit
      case Some(url) =>
        val access = document.querySelector("[data-access]").flatMap(_.getAttribute("data-access"))
        fetchJson(url).flatMap {
          case None       => ZIO.succeed(note("Availability for each model could not be read."))
          case Some(body) =>
            ZIO.succeed(showModels(body)) *> (
              if !body.checking then ZIO.unit
              else
                access match
                  case None       => ZIO.unit
                  case Some(next) =>
                    fetchJson(next).flatMap {
                      case None           => ZIO.succeed(note("Availability for each model could not be read."))
                      case Some(filtered) => ZIO.succeed(showModels(filtered))
                    }
            )
        }

  private def note(words: String): Unit =
    document.querySelector("[data-models='access']").foreach(_.textContent = Some(words))

  private def fetchJson(url: String): UIO[Option[ModelBody]] =
    val options = new RequestInit:
      method = "GET"
      headers =
        val fields = new Headers()
        fields.set("Accept", "application/json")
        fields
      mode = "same-origin"
      credentials = "same-origin"
      cache = "no-store"
      redirect = "error"
    Approval
      .promise(window.fetch(url, options), ApprovalError.Network)
      .flatMap { response =>
        if response.status != 200 then ZIO.fail(ApprovalError.Network)
        else Approval.promise(response.text(), ApprovalError.Network)
      }
      .flatMap(text => ZIO.succeed(readModelBody(text)))
      .orElseSucceed(None)

  private def fillCombo(name: String, items: Chunk[String]): Unit =
    document.querySelector(s"[data-combo-list='$name']").foreach { list =>
      clear(list)
      items.foreach { item =>
        val button = document.createElement(HtmlTag.button)
        button.setAttribute("type", "button")
        button.setAttribute("data-combo-option", item)
        button.textContent = Some(item)
        val _ = list.appendChild(button)
      }
    }

  /** Client-owned chrome. The feed and the approval list move into the slot after mount. */
  private def chrome(
      pinned: Source[Boolean],
      pending: Source[Int],
      alert: Source[String],
      login: Source[String],
      enroll: Source[String],
      inbox: SubmissionInbox,
      busy: () => Boolean,
      setBusy: Boolean => Unit,
      report: (HTMLFormElement, ApprovalError) => UIO[Unit],
  ): UI[Any] =
    val follow = pinned.map(live => if live then "live" else "paused")
    val count  = pending.map(value => if value == 0 then "" else s"$value new")
    E.div(
      live("data-follow", follow),
      mark("data-watch-chrome", ""),
      Events.onSubmit(submitted(inbox, busy, setBusy, report)),
      Events.onKeyDown.sync(onKey),
      Events.onClick(clicked(pinned, pending, login, enroll, inbox, busy, setBusy)),
      Events.onChange.sync(changed),
      E.p(Aria.role("alert"), mark("data-watch-approval", "error"), alert),
      E.span(live("data-pending", pending.map(_.toString)), count),
      E.p(Aria.role("status"), login),
      E.p(Aria.role("status"), enroll),
      E.div(mark("data-watch-slot", "")),
    )

  private def submitted(
      inbox: SubmissionInbox,
      busy: () => Boolean,
      setBusy: Boolean => Unit,
      report: (HTMLFormElement, ApprovalError) => UIO[Unit],
  )(ev: ascent.ast.AscentEvent): UIO[Unit] =
    ev.raw match
      case event: Event =>
        event.target match
          case Some(form: HTMLFormElement) if form.getAttribute("data-watch-auth-form").isEmpty =>
            val submitter =
              if js.typeOf(js.Dynamic.global.SubmitEvent) == "function" then
                event match
                  case submitted: BrowserSubmitEvent => Option(submitted.submitterOrNull)
                  case _                             => None
              else None
            val method = submitter.flatMap(_.getAttribute("formmethod")).getOrElse(form.method)
            if inbox.isOpen && (form.method.equalsIgnoreCase("post") || method.equalsIgnoreCase("post")) then
              ev.preventDefaultNow()
              if !busy() then
                val snapshot = scala.util
                  .Try(Approval.snapshot(form, submitter, window.location.href))
                  .toEither
                  .left
                  .map(_ => ApprovalError.Malformed)
                  .flatten
                snapshot match
                  case Left(error)    => report(form, error)
                  case Right(request) =>
                    ZIO.succeed {
                      setBusy(true)
                      if request.action != SubmissionAction.Steer then
                        document.querySelector("[data-watch-mcp-error]").foreach(_.textContent = None)
                      inbox.offer(WatchAction.Submit(request))
                    }
              else ZIO.unit
            else ZIO.unit
          case _ => ZIO.unit
      case _ => ZIO.unit

  private def clicked(
      pinned: Source[Boolean],
      pending: Source[Int],
      login: Source[String],
      enroll: Source[String],
      inbox: SubmissionInbox,
      busy: () => Boolean,
      setBusy: Boolean => Unit,
  )(ev: ascent.ast.AscentEvent): UIO[Unit] =
    if marked(ev, "data-combo-option").nonEmpty then
      marked(ev, "data-combo-option").foreach { option =>
        val value =
          option.getAttribute("data-combo-option").filter(_.nonEmpty).getOrElse(option.textContent.getOrElse("").trim)
        comboOf(option).foreach { combo =>
          combo.querySelector("[data-combo-input]").foreach {
            case input: HTMLInputElement =>
              input.value = value
              input.dispatchEvent(
                new Event(
                  "input",
                  new EventInit:
                    bubbles = true,
                )
              )
              closeCombo(combo)
            case _ => ()
          }
          combo.getAttribute("data-combo-commit").filter(_.nonEmpty).foreach { key =>
            queryHref(window.location.href, key, value).foreach(go)
          }
        }
      }
      ZIO.unit
    else if marked(ev, "data-jump").nonEmpty then
      document.getElementById("feed").orElse(document.body).foreach { node =>
        node.scrollTop = node.scrollHeight.toDouble
      }
      pinned.set(true) *> pending.set(0)
    else if marked(ev, "data-watch-login").nonEmpty && !busy() && inbox.isOpen then
      LoginControl.find() match
        case Some(control) =>
          val message = "Use an enrolled passkey to sign in."
          setBusy(true)
          control.button.disabled = true
          control.show(message)
          inbox.offer(WatchAction.SignIn(control))
          login.set(message)
        case None => ZIO.unit
    else if marked(ev, "data-enroll-passkey").nonEmpty && !busy() && inbox.isOpen then
      EnrollmentControl.find() match
        case Some(control) =>
          setBusy(true)
          control.waiting()
          inbox.offer(WatchAction.Enroll(control))
          enroll.set("Create a passkey on your device.")
        case None => ZIO.unit
    else ZIO.unit

  private def changed(ev: ascent.ast.AscentEvent): Unit =
    ev.raw match
      case event: Event =>
        event.target match
          case Some(node: Element) if node.getAttribute("data-chrome-part").contains("picker") =>
            pickerHref(ev.targetValue.getOrElse(controlValue(node))).foreach(go)
          case Some(node: Element) if node.getAttribute("data-search").contains("q") =>
            searchHref(window.location.href, ev.targetValue.getOrElse(controlValue(node))).foreach(go)
          case _ => ()
      case _ => ()

  private def onKey(ev: ascent.ast.AscentEvent): Unit =
    if !dismissCombo(ev) && !commitCombo(ev) then
      val focus             = if ev.targetTag.exists(field) then KeyFocus.Field else KeyFocus.Page
      val (ctrl, meta, alt) = ev.raw match
        case key: KeyboardEvent => (key.ctrlKey, key.metaKey, key.altKey)
        case _                  => (false, false, false)
      val scroller = document.getElementById("feed").orElse(document.body)
      scroller.foreach { node =>
        pageKeys match
          case Some(mode) =>
            WatchKeys.decide(mode, focus, ev.key.getOrElse(""), ctrl, meta, alt).foreach(perform(_, node))
          case None =>
            if focus == KeyFocus.Field && ev.key.contains("Escape") && !ctrl && !meta && !alt then blur()
      }

  private def pageKeys: Option[Keys] =
    val raw =
      document.documentElement.flatMap(_.getAttribute("data-keys")).filter(_.nonEmpty).getOrElse(Keys.Vim.wire)
    raw match
      case "vim"   => Some(Keys.Vim)
      case "plain" => Some(Keys.Plain)
      case _       => None

  private def field(tag: String): Boolean =
    val name = tag.toLowerCase
    name == "input" || name == "textarea" || name == "select" || name == "button"

  private def followed: Boolean =
    document.querySelector("[data-follow]").flatMap(_.getAttribute("data-follow")).forall(_ != "paused")

  private def counted: Int =
    document
      .querySelector("[data-pending]")
      .flatMap(_.getAttribute("data-pending"))
      .flatMap(_.toIntOption)
      .getOrElse(0)

  private def write(selector: String, message: String): Unit =
    each(document.querySelectorAll(selector)) { node =>
      if !chromeNode(node) then node.textContent = Some(message)
    }

  private def chromeNode(node: Node): Boolean =
    def walk(current: Option[Node]): Boolean =
      current match
        case Some(el: Element) if el.getAttribute("data-watch-chrome").nonEmpty => true
        case Some(el: Element)                                                  => walk(el.parentNode)
        case _                                                                  => false
    walk(Some(node))

  private def moveIntoSlot(body: Element, host: Element): Unit =
    val saved = snapshot(body).filterNot(_ == host)
    saved.foreach { node =>
      val _ = body.removeChild(node)
    }
    host.querySelector("[data-watch-slot]") match
      case Some(slot) =>
        saved.foreach { node =>
          val _ = slot.appendChild(node)
        }
      case None =>
        saved.foreach { node =>
          val _ = body.appendChild(node)
        }

  private def snapshot(parent: Node): List[Node] =
    val found                             = List.newBuilder[Node]
    def walk(current: Option[Node]): Unit =
      current match
        case Some(node) =>
          found += node
          walk(node.nextSibling)
        case None => ()
    walk(parent.firstChild)
    found.result()

  private def mark(name: String, value: String): ascent.ast.Attr[Any] =
    ascent.ast.Attr.StaticAttr(name, ascent.domtypes.AttrValue.Str(value))

  /** A `data-*` squawk. Those names are not in the attribute catalog. */
  private def live(name: String, value: Squawk[String]): ascent.ast.Attr[Any] =
    ascent.ast.Attr.ReactiveAttr(name, value.map(ascent.domtypes.AttrValue.Str(_)))

  private def marked(ev: ascent.ast.AscentEvent, name: String): Option[Element] =
    def walk(current: Option[Node]): Option[Element] =
      current match
        case Some(el: Element) if el.getAttribute(name).nonEmpty => Some(el)
        case Some(node)                                          => walk(node.parentNode)
        case None                                                => None
    ev.raw match
      case event: Event =>
        event.target match
          case Some(node: Node) => walk(Some(node))
          case _                => None
      case _ => None

  private def perform(action: KeyAction, scroller: Element): Unit =
    action match
      case KeyAction.ScrollDown => scroller.scrollTop = scroller.scrollTop + Step
      case KeyAction.ScrollUp   => scroller.scrollTop = scroller.scrollTop - Step
      case KeyAction.Open       => selectedHref().foreach(go)
      case KeyAction.Search     => focus("[data-search='q']")
      case KeyAction.Insert     => focus("[data-composer] textarea")
      case KeyAction.Blur       => blur()

  /** Escape closes an open list and leaves the cursor in the field. A closed list still blurs. */
  private def dismissCombo(ev: ascent.ast.AscentEvent): Boolean =
    ev.raw match
      case key: KeyboardEvent if key.key == "Escape" && !key.ctrlKey && !key.metaKey && !key.altKey =>
        key.target match
          case Some(input: HTMLInputElement) if input.getAttribute("data-combo-input").nonEmpty =>
            comboOf(input) match
              case Some(combo) if comboOpen(combo) =>
                closeCombo(combo)
                key.preventDefault()
                true
              case _ => false
          case _ => false
      case _ => false

  private def commitCombo(ev: ascent.ast.AscentEvent): Boolean =
    ev.raw match
      case key: KeyboardEvent if key.key == "Enter" =>
        key.target match
          case Some(input: HTMLInputElement) =>
            val commit = input.closest("[data-combo]").flatMap(_.getAttribute("data-combo-commit")).filter(_.nonEmpty)
            commit match
              case Some(name) =>
                queryHref(window.location.href, name, input.value).foreach(go)
                key.preventDefault()
                true
              case None => false
          case _ => false
      case _ => false

  private def filterCombo(input: HTMLInputElement): Unit =
    comboOf(input).foreach { combo =>
      val options = combo.querySelectorAll("[data-combo-option]")
      @tailrec
      def mark(index: Int, shown: Boolean): Boolean =
        if index >= options.length then shown
        else
          val keep = options.item(index) match
            case Some(option: Element) =>
              val label   = option.textContent.getOrElse("")
              val stored  = option.getAttribute("data-combo-option").getOrElse("")
              val matches = keepSuggestion(input.value, label) || keepSuggestion(input.value, stored)
              if matches then option.removeAttribute("hidden") else option.setAttribute("hidden", "")
              matches
            case _ => false
          mark(index + 1, shown || keep)
      val shown = mark(0, false)
      combo.querySelector("[data-combo-list]").foreach { list =>
        if shown then list.removeAttribute("hidden") else list.setAttribute("hidden", "")
      }
    }

  private def focusInside(event: Event, combo: Element): Boolean =
    if js.typeOf(js.Dynamic.global.FocusEvent) != "function" then false
    else
      event match
        case moved: FocusEvent =>
          moved.relatedTarget match
            case Some(node: Node) => combo.contains(node)
            case _                => false
        case _ => false

  private def closeCombo(combo: Element): Unit =
    combo.querySelector("[data-combo-list]").foreach(_.setAttribute("hidden", ""))

  private def comboOpen(combo: Element): Boolean =
    combo.querySelector("[data-combo-list]").exists(list => !list.hasAttribute("hidden"))

  private def optionOf(node: Node): Option[Element] =
    def walk(current: Option[Node]): Option[Element] =
      current match
        case Some(el: Element) if el.getAttribute("data-combo-option").nonEmpty => Some(el)
        case Some(next)                                                         => walk(next.parentNode)
        case None                                                               => None
    walk(Some(node))

  private def comboOf(node: Node): Option[Element] =
    node match
      case el: Element => el.closest("[data-combo]")
      case _           => None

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
    report: (HTMLFormElement, ApprovalError) => UIO[Unit],
    noteLoginMessage: String => Unit,
    noteEnrollMessage: String => Unit,
):
  def applyPatch(data: String): Unit = if isOpen then patch(data)

  private[watch] def isOpen: Boolean                                                   = inbox.isOpen
  private[watch] def nextAction: IO[ApprovalError, WatchAction]                        = inbox.next
  private[watch] def awaitClosed: IO[ApprovalError, Unit]                              = inbox.awaitClosed
  private[watch] def finishSubmission(): Unit                                          = finish()
  private[watch] def showError(form: HTMLFormElement, error: ApprovalError): UIO[Unit] = report(form, error)
  private[watch] def noteLogin(message: String): Unit                                  = noteLoginMessage(message)
  private[watch] def noteEnroll(message: String): Unit                                 = noteEnrollMessage(message)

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
