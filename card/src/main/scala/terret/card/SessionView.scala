package terret.card

import ascent.dom.*
import ascent.css.StyleSink
import ascent.{CssClass, S, px}
import heddle.Endpoint
import heddle.mcp.apps.ui.*
import heddle.mcp.apps.{Grant, Shed, UiUri, Visibility}
import heddle.mcp.client.{McpCallFailure, McpError, ToolResults}
import heddle.mcp.protocol.{Implementation, Message, Notifications, ResourceContents}
import scala.scalajs.js
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.stream.ZStream

/** The view follows its launch session, and Cancel stops that turn. The host keeps Cancel from the model. */
object SessionView extends ZIOAppDefault:
  val NotLive = "not live"

  private val open =
    Endpoint.post("sessions").in[CardLaunch].out[CardOpened].name("open").mcp("open")

  private val cancel =
    Endpoint.post("cancel").in[CardStop].out[CardStopped].name("cancel").mcp("cancel")

  val shed =
    Shed(UiUri("ui://terret/session"), "Session", Grant(open, Visibility.Model))((cancel = Grant.app(cancel)))

  def run =
    ZIO
      .attempt(document.getElementById("app"))
      .foldZIO(
        // The linker also runs this main under Node, without a document.
        _ => ZIO.unit,
        {
          case Some(root) => ZIO.scoped(mount(PostMessageBridge.toParent, root) *> ZIO.never)
          case None       => ZIO.unit
        },
      )

  /** Connects to the host and keeps the card mounted for the caller's scope. */
  def mount(port: ViewPort, root: Element): ZIO[Scope, McpError, Unit] =
    var notify: String => Unit = _ => ()
    val onCancel               = (id: String) => notify(id)
    val clear                  = ZIO.succeed(root.textContent = None)
    for
      stopped <- Promise.make[Nothing, Unit]
      offline <- Promise.make[Nothing, Unit]
      opened  <- Promise.make[Nothing, CardOpened]
      updates <- ZIO.acquireRelease(Queue.sliding[Unit](1))(_.shutdown)
      known   <- Ref.make[LaunchRead](LaunchRead.Unseen)
      _       <- ZIO.addFinalizer(clear)
      // Buffer invalidations before subscribing, including any arriving during the first read.
      inbound = port.receive
        .tap {
          case Message.Notification(method, params) =>
            val followed =
              if method == Notifications.ResourceUpdated && params.get("uri").contains(Json.Str(SessionStates.uri)) then
                updates.offer(()).unit
              else ZIO.unit
            val recorded = HostNotification.decode(method, params) match
              case Right(HostNotification.ToolResult(result)) =>
                ToolResults
                  .decode(open, result)
                  .fold(failure => LaunchRead.Failed(callReason(failure)), LaunchRead.Opened(_))
                  .flatMap {
                    case LaunchRead.Opened(card) => known.set(LaunchRead.Opened(card)) *> opened.succeed(card).unit
                    case failed @ LaunchRead.Failed(_) => known.set(failed)
                    case LaunchRead.Unseen             => ZIO.unit
                  }
              case Right(_) | Left(_) => ZIO.unit
            followed *> recorded
          case _ => ZIO.unit
        }
        .ensuring(offline.succeed(()) *> stopped.succeed(()) *> clear)
      bridge <- AppBridge.connect(
        shed,
        ViewPort.from(port.send, inbound),
        AppBridge.Settings(
          Implementation("terret-session", "0"),
          requestTimeout = 5.seconds,
          onTeardown = stopped.succeed(()) *> clear,
        ),
      )
      liveness <- ZIO.succeed {
        val node = document.createElement(HtmlTag.p)
        node.setAttribute("id", "liveness")
        node.textContent = Option.unless(bridge.offersResourceSubscribe)(NotLive)
        node
      }
      _ <- ZIO.foreachDiscard(Face.all)(_.installInto(sheet))
      _ <- ZStream
        .asyncScoped[Any, Nothing, String] { emit =>
          ZIO.acquireRelease(
            ZIO.succeed { notify = (id: String) => emit(ZIO.succeed(Chunk(id))) }
          )(_ => ZIO.succeed { notify = _ => () })
        }
        .mapZIO(id => bridge.call(_.cancel)(CardStop(id)).either)
        .runDrain
        .forkScoped
      _ <- ZIO.succeed {
        val _ = root.appendChild(liveness)
        applyHost(root, bridge.host.hostContext)
      }
      _ <- bridge.context.foreach(context => ZIO.succeed(applyHost(root, context))).forkScoped
      _ <- bridge.run
        .interruptWhen(stopped)
        .foreach { run =>
          known.get.flatMap { read =>
            ZIO.succeed(paint(root, liveness, bodyOf(run, read), onCancel)).flatMap { result =>
              ZIO.foreachDiscard(result)(opened.succeed(_))
            }
          }
        }
        .forkScoped
      _ <- ZIO.when(bridge.offersResourceSubscribe) {
        val follow = opened.await.flatMap { launched =>
          ZIO
            .scoped {
              ZIO.acquireReleaseInterruptible(bridge.subscribeResource(SessionStates.uri))(
                bridge.unsubscribeResource(SessionStates.uri).ignore.unlessZIO(offline.isDone).unit
              ) *> {
                val refresh = bridge.readResource(SessionStates.uri).flatMap(decode).flatMap { snapshot =>
                  ZIO.succeed {
                    val found = snapshot.sessions.find(_.session == launched.session)
                    val _     = paint(root, liveness, (afterRead(launched, found), None), onCancel)
                    liveness.textContent = Some("live")
                  }
                }
                refresh *> (updates.take *> refresh).forever
              }
            }
            .catchAll(_ => ZIO.succeed(liveness.textContent = Some(NotLive)))
        }
        follow.raceFirst(stopped.await).forkScoped
      }
    yield ()

  private def decode(contents: Chunk[ResourceContents]): IO[McpError, SessionStates] =
    val body = contents.collectFirst {
      case ResourceContents.Text(SessionStates.uri, Some(SessionStates.mimeType), text, _) => text
    }
    ZIO
      .fromEither(body.toRight("session states content missing").flatMap(_.fromJson[SessionStates]))
      .mapError(McpError.Protocol(_))

  private enum CardBody:
    case Connecting
    case CallFailed(pill: String, reason: String)
    case Shown(
        opened: CardOpened,
        face: SessionFace,
        reason: Option[String],
        runningSince: Option[Long],
        workspace: Option[String],
        activity: Option[String],
    )

  /** What the tool result itself said. `Unseen` means no result has arrived, so the run still decides. */
  private enum LaunchRead:
    case Unseen
    case Opened(card: CardOpened)
    case Failed(reason: String)

  private def bodyOf(run: Run[CardLaunch, Nothing, CardOpened], read: LaunchRead): (CardBody, Option[CardOpened]) =
    run match
      case Run.Returned(_, launched) => (shown(launched), Some(launched))
      case Run.Failed(_, failure)    => (CardBody.CallFailed("Failed", callReason(failure)), None)
      case Run.Cancelled(reason)     =>
        (CardBody.CallFailed("Cancelled", reason.getOrElse("The open was cancelled.")), None)
      case Run.Pending(_) | Run.Called(_) =>
        fromResult(read).getOrElse((CardBody.Connecting, None))
      case Run.Unreadable(detail) =>
        fromResult(read).getOrElse((CardBody.CallFailed("Failed", detail), None))

  /** A decoded result stands on its own. The host's missing tool input is not a failure and not a wait. */
  private def fromResult(read: LaunchRead): Option[(CardBody, Option[CardOpened])] =
    read match
      case LaunchRead.Opened(card)   => Some((shown(card), Some(card)))
      case LaunchRead.Failed(reason) => Some((CardBody.CallFailed("Failed", reason), None))
      case LaunchRead.Unseen         => None

  private def shown(launched: CardOpened): CardBody =
    CardBody.Shown(launched, SessionFace.read(phase(launched.state), None), None, None, launched.workspace, None)

  /** A completed read that omits the launch session is absence. It is not the launch result again. */
  private def afterRead(launched: CardOpened, status: Option[SessionStatus]): CardBody =
    status match
      case None =>
        CardBody.Shown(launched, SessionFace.absent, None, None, launched.workspace, None)
      case Some(found) =>
        CardBody.Shown(
          launched,
          SessionFace.of(found),
          found.reason,
          found.runningSince,
          found.workspace.orElse(launched.workspace),
          found.activity,
        )

  private def paint(
      root: Element,
      liveness: Element,
      painted: (CardBody, Option[CardOpened]),
      onCancel: String => Unit,
  ): Option[CardOpened] =
    val (body, launched) = painted
    root.querySelector("#session").foreach { node =>
      node.parentNode.foreach { parent =>
        val _ = parent.removeChild(node)
      }
    }
    val card = document.createElement(HtmlTag.article)
    card.setAttribute("id", "session")
    wear(card, Face.Card)
    body match
      case CardBody.Connecting =>
        card.setAttribute("data-state", "connecting")
        pill(card, "connecting", "Connecting")
      case CardBody.CallFailed(name, reason) =>
        card.setAttribute("data-state", name.toLowerCase)
        pill(card, name.toLowerCase, name)
        line(card, "session-reason", reason)
      case CardBody.Shown(launchedCard, face, reason, since, workspace, activity) =>
        val words = SessionFace.label(face)
        card.setAttribute("data-state", words.key)
        pill(card, words.key, words.pill)
        words.note.foreach(text => line(card, "session-note", text))
        reason.foreach(text => line(card, "session-reason", text))
        facts(card, launchedCard, workspace)
        chips(card, "grants", launchedCard.effective)
        chips(card, "dropped", launchedCard.dropped)
        if face == SessionFace.Running then
          val row = document.createElement(HtmlTag.p)
          row.setAttribute("id", "now")
          val current = activity.filter(_.nonEmpty).getOrElse(since.fold("Running")(at => s"Running ${elapsed(at)}"))
          row.textContent = Some(current)
          val _ = card.appendChild(row)
        if !words.ended then
          val button = document.createElement(HtmlTag.button)
          button.setAttribute("id", "cancel")
          button.setAttribute("type", "button")
          button.setAttribute("data-session", launchedCard.session)
          button.textContent = Some("Cancel")
          wear(button, Face.Cancel)
          val listener: js.Function1[Event, Unit] = _ => onCancel(launchedCard.session)
          button.addEventListener("click", listener)
          val _ = card.appendChild(button)
    val _ = root.appendChild(card)
    if liveness.parentNode.isEmpty then
      val _ = root.appendChild(liveness)
    launched

  private def phase(state: CardState): SessionPhase = state match
    case CardState.Open                           => SessionPhase.Open
    case CardState.Running                        => SessionPhase.Running
    case CardState.Settled(CardOutcome.Completed) => SessionPhase.Completed
    case CardState.Settled(CardOutcome.Cancelled) => SessionPhase.Cancelled
    case CardState.Settled(CardOutcome.Failed(_)) => SessionPhase.Failed

  private def callReason(failure: McpCallFailure[Nothing]): String =
    failure match
      case McpCallFailure.Domain(error)       => error
      case McpCallFailure.Failed(message)     => message
      case McpCallFailure.Session(error)      => error.message
      case McpCallFailure.Undecodable(_)      => "The open result could not be read."
      case McpCallFailure.NoStructuredContent => "The open result had no structured content."
      case McpCallFailure.BadToolName(_)      => "The open tool name is not valid."
      case McpCallFailure.NoArguments(_)      => "The open call had no arguments."

  private def elapsed(since: Long): String =
    val whole   = math.max(0L, js.Date.now().toLong - since) / 1000L
    val hours   = whole / 3600L
    val minutes = (whole % 3600L) / 60L
    val seconds = whole  % 60L
    if hours > 0L then s"${hours}h ${minutes}m ${seconds}s"
    else if minutes > 0L then s"${minutes}m ${seconds}s"
    else s"${seconds}s"

  private def applyHost(root: Element, context: HostContext): Unit =
    context.theme.foreach(theme => root.setAttribute("data-theme", theme.wire))
    val css = context.styles.fold("") { styles =>
      styles.variables.map { (variable, value) => s"${variable.wire}:$value" }.mkString(";")
    }
    if css.nonEmpty then root.setAttribute("style", css)

  private def pill(card: Element, key: String, text: String): Unit =
    val node = document.createElement(HtmlTag.p)
    node.setAttribute("id", "session-state")
    node.setAttribute("data-pill", key)
    wear(node, Face.Pill)
    node.textContent = Some(text)
    val _ = card.appendChild(node)

  private def line(card: Element, id: String, text: String): Unit =
    val node = document.createElement(HtmlTag.p)
    node.setAttribute("id", id)
    node.textContent = Some(text)
    val _ = card.appendChild(node)

  private def facts(card: Element, opened: CardOpened, workspace: Option[String]): Unit =
    val list = document.createElement(HtmlTag.dl)
    wear(list, Face.Facts)
    field(list, "session", opened.session)
    field(list, "model", opened.model.getOrElse(""))
    field(list, "workspace", workspace.getOrElse(""))
    val _ = card.appendChild(list)

  private def field(list: Element, name: String, value: String): Unit =
    val term = document.createElement(HtmlTag.dt)
    val data = document.createElement(HtmlTag.dd)
    term.textContent = Some(name)
    data.textContent = Some(value)
    data.setAttribute("data-field", name)
    val _ = list.appendChild(term)
    val _ = list.appendChild(data)

  private def chips(card: Element, name: String, values: Chunk[CardPermission]): Unit =
    val row = document.createElement(HtmlTag.ul)
    row.setAttribute("data-chip-row", name)
    wear(row, Face.ChipRow)
    values.foreach { permission =>
      val chip = document.createElement(HtmlTag.li)
      chip.setAttribute("data-chip", name)
      wear(chip, Face.Chip)
      if name == "dropped" then wear(chip, Face.Dropped)
      chip.textContent = Some(permission.toString)
      val _ = row.appendChild(chip)
    }
    val _ = card.appendChild(row)

  private def wear(node: Element, cls: CssClass): Unit =
    node.classList.add(cls.className)

  /** The card is painted by hand, so the classes install through a sink instead of an ascent mount. */
  private val sheet: StyleSink = new StyleSink:
    def append(key: String, css: String): UIO[Unit] =
      ZIO.succeed {
        val found = document.head.flatMap(_.querySelector(s"""style[data-ascent-class="$key"]"""))
        found match
          case Some(style) => style.textContent = Some(css)
          case None        =>
            document.head.foreach { head =>
              val style = document.createElement(HtmlTag.style)
              style.setAttribute("data-ascent-class", key)
              style.textContent = Some(css)
              val _ = head.appendChild(style)
            }
      }

  /** Host theme variables stay in the values. The class names are derived. */
  private object Face:
    object Card
        extends CssClass(
          S.display.grid,
          S.gap.px(8),
          S.padding.px(16),
          S.color("var(--color-text-primary, inherit)"),
          S.backgroundColor("var(--color-background-primary, transparent)"),
          S.fontFamily("var(--font-sans, sans-serif)"),
        )
    object Pill extends CssClass(S.fontWeight(600))
    object Facts
        extends CssClass(
          S.display.grid,
          S.gridTemplateColumns("8rem 1fr"),
          S.margin.zero,
        )
    object ChipRow
        extends CssClass(
          S.display.flex,
          S.gap.px(6),
          S.flexWrap.wrap,
          S.listStyle.none,
          S.margin.zero,
          S.padding.zero,
        )
    object Chip
        extends CssClass(
          S.border("1px solid var(--color-border-primary, currentColor)"),
          S.borderRadius.px(999),
          S.padding(px(2), px(8)),
        )
    object Dropped extends CssClass(S.color("var(--color-text-warning, inherit)"))
    object Cancel  extends CssClass(S.justifySelf.start)

    val all: Chunk[CssClass] = Chunk(Card, Pill, Facts, ChipRow, Chip, Dropped, Cancel)
  end Face
end SessionView
