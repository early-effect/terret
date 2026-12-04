package terret.card

import ascent.dom.*
import heddle.mcp.apps.ui.{HostContext, Theme}
import zio.Chunk

import scala.scalajs.js

/** The card's markup and theme. All view code is Scala.js; the browser only receives linker output. */
private[card] object CardView:
  val StyleId   = "terret-card-style"
  val CardId    = "session"
  val StateId   = "session-state"
  val LiveId    = "liveness"
  val CopyId    = "copy-session"
  val SessionId = "session-id"
  val OutcomeId = "session-outcome"
  val NowId     = "now"
  val ElapsedId = "elapsed"

  def installStyle(): Unit =
    if document.getElementById(StyleId).isEmpty then
      val style = document.createElement(HtmlTag.style)
      style.id = StyleId
      style.textContent = Some(css)
      document.head.foreach { head =>
        val _ = head.appendChild(style)
      }

  /** Host style variables win; the stylesheet's fallbacks cover a host that sends none. */
  def applyTheme(card: HTMLElement, context: HostContext): Unit =
    context.styles.foreach { styles =>
      styles.variables.foreach { (name, value) =>
        val _ = card.style.setProperty(name.wire, value)
      }
      styles.fonts.foreach(installFonts)
    }
    val dark =
      context.theme.contains(Theme.Dark) ||
        (context.theme.isEmpty && prefersDark)
    val _ = card.setAttribute("data-theme", if dark then "dark" else "light")

  def append(parent: Element, children: Element*): Unit =
    children.foreach { child =>
      val _ = parent.appendChild(child)
    }

  def chip(label: String, warning: Boolean): HTMLElement =
    val node = document.createElement(HtmlTag.span)
    val _    = node.setAttribute("class", if warning then "tc-chip tc-chip-warn" else "tc-chip")
    node.textContent = Some(label)
    node

  def render(
      card: HTMLElement,
      model: Option[CardModel],
      problem: Option[String],
      copy: String => Unit,
  ): Unit =
    card.textContent = None
    val _ = card.setAttribute("id", CardId)
    val _ = card.setAttribute("class", "terret-card")
    problem match
      case Some(detail) =>
        append(
          card,
          header(CardModel.label(SessionPhase.Failed), "failed", Liveness.Offline),
          message("The session card could not read this result.", Some(detail)),
        )
      case None =>
        model match
          case None =>
            append(card, header("Opening", "opening", Liveness.Connecting), message("Waiting for the session…", None))
          case Some(value) =>
            val _ = card.setAttribute("data-phase", value.phase.toString.toLowerCase)
            append(
              card,
              header(value),
              outcomeLine(value),
              fields(value),
              footer(value.session, copy),
            )

  private def header(label: String, styleName: String, liveness: Liveness): HTMLElement =
    renderHeader(label, styleName, liveness, None)

  private def header(model: CardModel): HTMLElement =
    renderHeader(
      CardModel.label(model.phase),
      style(model.phase),
      model.liveness,
      CardModel.endedLabel(model.phase),
    )

  private def renderHeader(
      label: String,
      styleName: String,
      liveness: Liveness,
      ended: Option[String],
  ): HTMLElement =
    val bar    = div("tc-header")
    val pill   = document.createElement(HtmlTag.span)
    val _      = pill.setAttribute("id", StateId)
    val _      = pill.setAttribute("class", s"tc-pill tc-$styleName")
    val _      = pill.setAttribute("role", "status")
    val _      = pill.setAttribute("aria-live", "polite")
    val marker = dot()
    val text   = document.createElement(HtmlTag.span)
    text.textContent = Some(label)
    append(pill, marker, text)
    val live     = document.createElement(HtmlTag.span)
    val _        = live.setAttribute("id", LiveId)
    val _        = live.setAttribute("class", "tc-live")
    val _        = live.setAttribute("data-live", ended.fold(liveness.toString.toLowerCase)(_ => "ended"))
    val liveText = document.createElement(HtmlTag.span)
    liveText.textContent = Some(ended.getOrElse(CardModel.livenessLabel(liveness)))
    append(live, dot(), liveText)
    append(bar, pill, live)
    bar

  /** The outcome line sits under the pill. A failure keeps the full reason in the title. */
  private def outcomeLine(model: CardModel): HTMLElement =
    val row = div("tc-outcome")
    val _   = row.setAttribute("id", OutcomeId)
    CardModel.outcome(model.phase, model.reason).foreach { text =>
      val _ = row.setAttribute("title", text)
      row.textContent = Some(text)
    }
    row

  private def fields(model: CardModel): HTMLElement =
    val body = div("tc-body")
    append(
      body,
      field("Workspace", path(model)),
      field("Model", value(model.model, "tc-value", Some("model"))),
    )
    if model.phase == SessionPhase.Running then
      val _ = body.appendChild(now(model))
    append(body, grants("Grants", model.effective, warning = false))
    if model.dropped.nonEmpty then
      val _ = body.appendChild(grants("Dropped", model.dropped, warning = true))
    body

  private def path(model: CardModel): HTMLElement =
    val node = value(CardModel.displayPath(model.workspace, model.home), "tc-value tc-path", Some("workspace"))
    val _    = node.setAttribute("title", model.workspace)
    node

  private def now(model: CardModel): HTMLElement =
    val row     = div("tc-now")
    val _       = row.setAttribute("id", NowId)
    val caption = div("tc-label")
    caption.textContent = Some("Now")
    val summary = div("tc-now-text")
    val text    = model.progress.flatMap(_.summary)
    text.foreach(summary.title = _)
    summary.textContent = Some(text.getOrElse("Waiting for progress…"))
    append(row, caption, summary)
    model.progress.foreach { progress =>
      val elapsed = document.createElement(HtmlTag.span)
      elapsed.id = ElapsedId
      val _ = elapsed.setAttribute("class", "tc-elapsed")
      val _ = elapsed.setAttribute("data-started", progress.startedAt.toString)
      elapsed.textContent = Some(CardModel.elapsed(progress.startedAt, System.currentTimeMillis()))
      append(row, elapsed)
    }
    row

  /** True once the painted phase is terminal. */
  def terminal(card: HTMLElement): Boolean =
    card.getAttribute("data-phase").exists(p => p == "completed" || p == "cancelled" || p == "failed")

  /** Updates the elapsed label in place. Terminal cards do not tick. */
  def refreshElapsed(card: HTMLElement, now: Long): Unit =
    if !terminal(card) then
      val _ = card
        .querySelector(s"#$ElapsedId")
        .flatMap(node => node.getAttribute("data-started").flatMap(_.toLongOption).map(node -> _))
        .map { (node, started) =>
          node.textContent = Some(CardModel.elapsed(started, now))
        }

  private def field(label: String, body: HTMLElement): HTMLElement =
    val row     = div("tc-field")
    val caption = div("tc-label")
    caption.textContent = Some(label)
    append(row, caption, body)
    row

  private def value(text: String, className: String, id: Option[String]): HTMLElement =
    val node = div(className)
    id.foreach(node.id = _)
    node.textContent = Some(text)
    node

  private def grants(label: String, permissions: Chunk[CardPermission], warning: Boolean): HTMLElement =
    val row     = div(if warning then "tc-field tc-dropped" else "tc-field")
    val caption = div(if warning then "tc-label tc-warn-label" else "tc-label")
    caption.textContent = Some(label)
    val chips = div("tc-chips")
    val _     = chips.setAttribute("id", if warning then "dropped" else "effective")
    if permissions.isEmpty then
      val none = document.createElement(HtmlTag.span)
      val _    = none.setAttribute("class", "tc-muted")
      none.textContent = Some("None")
      val _ = chips.appendChild(none)
    else
      permissions.foreach { permission =>
        val _ = chips.appendChild(chip(CardModel.permissionLabel(permission), warning))
      }
    append(row, caption, chips)
    row

  private def footer(session: String, copy: String => Unit): HTMLElement =
    val foot = div("tc-footer")
    val id   = document.createElement(HtmlTag.code)
    val _    = id.setAttribute("id", SessionId)
    val _    = id.setAttribute("class", "tc-session")
    val _    = id.setAttribute("title", session)
    id.textContent = Some(CardModel.shortSession(session))
    val button = document.createElement(HtmlTag.button)
    val _      = button.setAttribute("id", CopyId)
    val _      = button.setAttribute("class", "tc-copy")
    val _      = button.setAttribute("type", "button")
    button.textContent = Some("Copy")
    button.addEventListener(
      "click",
      _ =>
        copy(session)
        button.textContent = Some("Copied")
        val _ = ascent.dom.window.setTimeout(
          ((_: scala.scalajs.js.Any) => button.textContent = Some("Copy")),
          1400,
          scala.scalajs.js.undefined,
        ),
    )
    append(foot, id, button)
    foot

  private def message(text: String, detail: Option[String]): HTMLElement =
    val body = div("tc-message")
    val line = div("tc-value")
    line.textContent = Some(text)
    val _ = body.appendChild(line)
    detail.filter(_.nonEmpty).foreach { raw =>
      val pre = document.createElement(HtmlTag.pre)
      val _   = pre.setAttribute("class", "tc-detail")
      pre.textContent = Some(raw)
      val _ = body.appendChild(pre)
    }
    body

  private def div(className: String): HTMLElement =
    val node = document.createElement(HtmlTag.div)
    val _    = node.setAttribute("class", className)
    node

  private def dot(): HTMLElement =
    val node = document.createElement(HtmlTag.span)
    val _    = node.setAttribute("class", "tc-dot")
    val _    = node.setAttribute("aria-hidden", "true")
    node

  private def style(phase: SessionPhase): String = phase match
    case SessionPhase.Open      => "open"
    case SessionPhase.Running   => "running"
    case SessionPhase.Completed => "completed"
    case SessionPhase.Cancelled => "cancelled"
    case SessionPhase.Failed    => "failed"

  private def prefersDark: Boolean =
    scala.util.Try(ascent.dom.window.matchMedia("(prefers-color-scheme: dark)").matches).getOrElse(false)

  private def installFonts(css: String): Unit =
    val id = "terret-card-fonts"
    if document.getElementById(id).isEmpty then
      val style = document.createElement(HtmlTag.style)
      style.id = id
      style.textContent = Some(css)
      document.head.foreach { head =>
        val _ = head.appendChild(style)
      }

  private val css = """
    |html, body { margin: 0; padding: 0; background: transparent; }
    |body { overflow: hidden; }
    |.terret-card {
    |  --tc-bg: #ffffff;
    |  --tc-text: #18202b;
    |  --tc-muted: #5d6876;
    |  --tc-border: #dfe3e8;
    |  --tc-subtle: #f4f6f8;
    |  --tc-info-bg: #e7f0fe;
    |  --tc-info-text: #1b4f9c;
    |  --tc-success-bg: #e4f5ec;
    |  --tc-success-text: #176b3a;
    |  --tc-warning-bg: #fff3d6;
    |  --tc-warning-text: #8a5a00;
    |  --tc-danger-bg: #fde8e7;
    |  --tc-danger-text: #a3291f;
    |  box-sizing: border-box;
    |  width: 100%;
    |  max-width: 100%;
    |  font-family: var(--font-sans, -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, Helvetica, Arial, sans-serif);
    |  font-size: var(--font-text-sm-size, 13px);
    |  line-height: var(--font-text-sm-line-height, 1.45);
    |  color: var(--color-text-primary, var(--tc-text));
    |  background: var(--color-background-primary, var(--tc-bg));
    |  border: var(--border-width-regular, 1px) solid var(--color-border-primary, var(--tc-border));
    |  border-radius: var(--border-radius-lg, 12px);
    |  padding: 14px 16px;
    |  box-shadow: var(--shadow-sm, 0 1px 2px rgba(16, 24, 40, 0.06));
    |}
    |.terret-card[data-theme="dark"] {
    |  --tc-bg: #1d2025;
    |  --tc-text: #eef1f5;
    |  --tc-muted: #a3adba;
    |  --tc-border: #343943;
    |  --tc-subtle: #262a31;
    |  --tc-info-bg: #1d3352;
    |  --tc-info-text: #a8ccff;
    |  --tc-success-bg: #173a29;
    |  --tc-success-text: #93e2b6;
    |  --tc-warning-bg: #423514;
    |  --tc-warning-text: #f5cf73;
    |  --tc-danger-bg: #482320;
    |  --tc-danger-text: #ffb4ad;
    |  box-shadow: var(--shadow-sm, 0 1px 2px rgba(0, 0, 0, 0.35));
    |}
    |.terret-card *, .terret-card *::before, .terret-card *::after { box-sizing: inherit; }
    |.tc-header { display: flex; align-items: center; justify-content: space-between; gap: 8px; flex-wrap: wrap; }
    |.tc-pill {
    |  display: inline-flex; align-items: center; gap: 6px;
    |  border-radius: var(--border-radius-full, 999px);
    |  padding: 3px 10px;
    |  font-size: var(--font-text-xs-size, 12px);
    |  font-weight: var(--font-weight-semibold, 600);
    |  line-height: var(--font-text-xs-line-height, 1.35);
    |  border: 1px solid transparent;
    |  white-space: nowrap;
    |}
    |.tc-dot { width: 7px; height: 7px; border-radius: 999px; background: currentColor; flex: none; }
    |.tc-open { color: var(--color-text-info, var(--tc-info-text)); background: var(--color-background-info, var(--tc-info-bg)); }
    |.tc-running,
    |.tc-completed { color: var(--color-text-success, var(--tc-success-text)); background: var(--color-background-success, var(--tc-success-bg)); }
    |.tc-cancelled { color: var(--color-text-warning, var(--tc-warning-text)); background: var(--color-background-warning, var(--tc-warning-bg)); }
    |.tc-failed { color: var(--color-text-danger, var(--tc-danger-text)); background: var(--color-background-danger, var(--tc-danger-bg)); }
    |.tc-opening { color: var(--color-text-secondary, var(--tc-muted)); background: var(--color-background-secondary, var(--tc-subtle)); }
    |.tc-live {
    |  display: inline-flex; align-items: center; gap: 6px;
    |  color: var(--color-text-secondary, var(--tc-muted));
    |  font-size: var(--font-text-xs-size, 12px);
    |  white-space: nowrap;
    |}
    |.tc-live[data-live="live"] { color: var(--color-text-success, var(--tc-success-text)); }
    |.tc-live[data-live="live"] .tc-dot { animation: tc-pulse 2s ease-in-out infinite; }
    |.tc-live[data-live="connecting"] { color: var(--color-text-warning, var(--tc-warning-text)); }
    |.tc-live[data-live="ended"] { color: var(--color-text-tertiary, var(--tc-muted)); }
    |.tc-outcome {
    |  margin-top: 8px;
    |  color: var(--color-text-secondary, var(--tc-muted));
    |  font-size: var(--font-text-sm-size, 13px);
    |  line-height: var(--font-text-sm-line-height, 1.4);
    |  display: -webkit-box;
    |  -webkit-line-clamp: 2;
    |  -webkit-box-orient: vertical;
    |  overflow: hidden;
    |  overflow-wrap: anywhere;
    |}
    |.tc-outcome:empty { display: none; }
    |.terret-card[data-phase="failed"] .tc-outcome {
    |  color: var(--color-text-danger, var(--tc-danger-text));
    |}
    |.tc-body { display: grid; gap: 10px; margin-top: 12px; }
    |.tc-field { display: grid; gap: 3px; min-width: 0; }
    |.tc-label {
    |  color: var(--color-text-tertiary, var(--tc-muted));
    |  font-size: var(--font-text-xs-size, 11px);
    |  font-weight: var(--font-weight-medium, 500);
    |  letter-spacing: 0.04em;
    |  text-transform: uppercase;
    |}
    |.tc-value { font-weight: var(--font-weight-medium, 500); overflow-wrap: anywhere; min-width: 0; }
    |.tc-path { font-family: var(--font-mono, ui-monospace, SFMono-Regular, Menlo, Consolas, monospace); font-size: var(--font-text-xs-size, 12px); }
    |.tc-now {
    |  display: flex; align-items: baseline; gap: 8px; min-width: 0;
    |  padding: 6px 8px;
    |  border-radius: var(--border-radius-sm, 6px);
    |  background: var(--color-background-secondary, var(--tc-subtle));
    |}
    |.tc-now-text {
    |  flex: 1; min-width: 0;
    |  white-space: nowrap; overflow: hidden; text-overflow: ellipsis;
    |  color: var(--color-text-secondary, var(--tc-text));
    |}
    |.tc-elapsed {
    |  flex: none;
    |  color: var(--color-text-tertiary, var(--tc-muted));
    |  font-family: var(--font-mono, ui-monospace, SFMono-Regular, Menlo, Consolas, monospace);
    |  font-size: var(--font-text-xs-size, 11px);
    |  font-variant-numeric: tabular-nums;
    |}
    |.tc-chips { display: flex; flex-wrap: wrap; gap: 6px; min-width: 0; }
    |.tc-chip {
    |  display: inline-flex; align-items: center;
    |  max-width: 100%;
    |  padding: 2px 8px;
    |  border-radius: var(--border-radius-full, 999px);
    |  border: 1px solid var(--color-border-secondary, var(--tc-border));
    |  background: var(--color-background-secondary, var(--tc-subtle));
    |  color: var(--color-text-secondary, var(--tc-text));
    |  font-size: var(--font-text-xs-size, 12px);
    |  line-height: var(--font-text-xs-line-height, 1.4);
    |  overflow-wrap: anywhere;
    |}
    |.tc-chip-warn {
    |  color: var(--color-text-warning, var(--tc-warning-text));
    |  background: var(--color-background-warning, var(--tc-warning-bg));
    |  border-color: var(--color-border-warning, var(--tc-warning-text));
    |}
    |.tc-warn-label { color: var(--color-text-warning, var(--tc-warning-text)); }
    |.tc-muted { color: var(--color-text-tertiary, var(--tc-muted)); }
    |.tc-footer {
    |  display: flex; align-items: center; justify-content: space-between; gap: 8px;
    |  margin-top: 12px; padding-top: 10px;
    |  border-top: 1px solid var(--color-border-tertiary, var(--tc-border));
    |}
    |.tc-session {
    |  min-width: 0;
    |  color: var(--color-text-tertiary, var(--tc-muted));
    |  font-family: var(--font-mono, ui-monospace, SFMono-Regular, Menlo, Consolas, monospace);
    |  font-size: var(--font-text-xs-size, 11px);
    |  overflow: hidden; text-overflow: ellipsis; white-space: nowrap;
    |}
    |.tc-copy {
    |  flex: none;
    |  appearance: none;
    |  border: 1px solid var(--color-border-secondary, var(--tc-border));
    |  border-radius: var(--border-radius-sm, 6px);
    |  background: var(--color-background-secondary, var(--tc-subtle));
    |  color: var(--color-text-secondary, var(--tc-text));
    |  font: inherit;
    |  font-size: var(--font-text-xs-size, 11px);
    |  line-height: 1.4;
    |  padding: 2px 8px;
    |  cursor: pointer;
    |}
    |.tc-copy:hover { border-color: var(--color-border-primary, var(--tc-muted)); }
    |.tc-copy:focus-visible { outline: 2px solid var(--color-ring-primary, #4c8dff); outline-offset: 1px; }
    |.tc-message { margin-top: 12px; color: var(--color-text-secondary, var(--tc-muted)); }
    |.tc-detail {
    |  margin: 8px 0 0; padding: 8px;
    |  max-height: 140px; overflow: auto;
    |  white-space: pre-wrap; overflow-wrap: anywhere;
    |  border-radius: var(--border-radius-sm, 6px);
    |  background: var(--color-background-secondary, var(--tc-subtle));
    |  color: var(--color-text-secondary, var(--tc-muted));
    |  font-family: var(--font-mono, ui-monospace, SFMono-Regular, Menlo, Consolas, monospace);
    |  font-size: var(--font-text-xs-size, 11px);
    |}
    |@keyframes tc-pulse { 0%, 100% { opacity: 1; } 50% { opacity: 0.35; } }
    |@media (max-width: 340px) {
    |  .terret-card { padding: 12px; }
    |  .tc-footer { align-items: flex-start; }
    |}
    |@media (prefers-reduced-motion: reduce) {
    |  .tc-live[data-live="live"] .tc-dot { animation: none; }
    |}
  """.stripMargin
end CardView
