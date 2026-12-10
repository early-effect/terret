package terret.card

import ascent.*
import ascent.dom.{Element, document}
import ascent.dsl.*
import ascent.js.AscentApp
import heddle.Endpoint
import heddle.mcp.apps.ui.*
import heddle.mcp.apps.{Grant, Shed, UiUri, Visibility}
import heddle.mcp.client.{McpCallFailure, McpError, ToolResults}
import heddle.mcp.protocol.{Implementation, Message, Notifications, ResourceContents}
import scala.scalajs.js
import zio.*
import zio.json.*
import zio.json.ast.Json

/** The view follows its launch session, and Cancel stops that turn. The host keeps Cancel from the model.
  *
  * A tool result that arrives before its input is a successful open, and the host theme is copied onto the mount root.
  * Neither of those is `Run`, so this view keeps its own bridge and mounts the tree with `AscentApp`.
  */
object SessionView extends ZIOAppDefault:
  val NotLive = "not live"

  /** How often a host that did not advertise subscribe is read. A notification still refreshes immediately. */
  private[card] val pollInterval: Duration = 1.second

  case object MissingRoot

  private val open =
    Endpoint.post("sessions").in[CardLaunch].out[CardOpened].name("open").mcp("open")

  private val cancel =
    Endpoint.post("cancel").in[CardStop].out[CardStopped].name("cancel").mcp("cancel")

  val shed =
    Shed(UiUri("ui://terret/session"), "Session", Grant(open, Visibility.Model))((cancel = Grant.app(cancel)))

  def run =
    ZIO.scoped:
      ZIO
        .attempt(document.getElementById("app"))
        .flatMap:
          case Some(root) => mount(PostMessageBridge.toParent, root)
          case None       => ZIO.fail(MissingRoot)
      *> ZIO.never

  /** Connects to the host and keeps the card mounted for the caller's scope. */
  def mount(port: ViewPort, root: Element): ZIO[Scope, McpError, Unit] =
    val clear = ZIO.succeed(root.textContent = None)
    for
      stopped <- Promise.make[Nothing, Unit]
      offline <- Promise.make[Nothing, Unit]
      opened  <- Promise.make[Nothing, CardOpened]
      updates <- ZIO.acquireRelease(Queue.sliding[Unit](1))(_.shutdown)
      known   <- Ref.make[LaunchRead](LaunchRead.Unseen)
      shown   <- sq[CardBody](CardBody.Connecting)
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
      liveness <- sq(if bridge.offersResourceSubscribe then "" else NotLive)
      _        <- AscentApp.mount(view(shown, liveness, id => bridge.call(_.cancel)(CardStop(id)).ignore), root)
      _        <- ZIO.succeed(applyHost(root, bridge.host.hostContext))
      _        <- bridge.context.foreach(context => ZIO.succeed(applyHost(root, context))).forkScoped
      _        <- bridge.run
        .interruptWhen(stopped)
        .foreach { run =>
          known.get.flatMap { read =>
            val (next, launched) = bodyOf(run, read)
            shown.set(next) *> ZIO.foreachDiscard(launched)(opened.succeed(_))
          }
        }
        .forkScoped
      _ <-
        val follow = opened.await.flatMap { launched =>
          val refresh = bridge.readResource(SessionStates.uri).flatMap(decode).flatMap { snapshot =>
            val found = snapshot.sessions.find(_.session == launched.session)
            shown.set(afterRead(launched, found)) *> liveness.set("live")
          }
          val loop =
            if bridge.offersResourceSubscribe then
              ZIO.scoped {
                ZIO.acquireReleaseInterruptible(bridge.subscribeResource(SessionStates.uri))(
                  bridge.unsubscribeResource(SessionStates.uri).ignore.unlessZIO(offline.isDone).unit
                ) *> (refresh *> (updates.take *> refresh).forever)
              }
            else refresh *> (updates.take.raceFirst(ZIO.sleep(pollInterval)) *> refresh).forever
          loop.catchAll(_ => liveness.set(NotLive))
        }
        follow.raceFirst(stopped.await).forkScoped
    yield ()

  private def view(shown: Squawk[CardBody], liveness: Squawk[String], onCancel: String => UIO[Unit]): UI[Any] =
    fragment(E.p(A.id("liveness"), liveness), shown.map(card(_, onCancel)))

  private def card(body: CardBody, onCancel: String => UIO[Unit]): UI[Any] =
    body match
      case CardBody.Connecting =>
        E.article(Face.Card, A.id("session"), data("data-state", "connecting"), pill("connecting", "Connecting"))
      case CardBody.CallFailed(name, reason) =>
        E.article(
          Face.Card,
          A.id("session"),
          data("data-state", name.toLowerCase),
          pill(name.toLowerCase, name),
          E.p(A.id("session-reason"), reason),
        )
      case CardBody.Shown(launched, face, reason, since, workspace, activity) =>
        val words = SessionFace.label(face)
        E.article(
          Face.Card,
          A.id("session"),
          data("data-state", words.key),
          pill(words.key, words.pill),
          words.note.fold(UI.Empty)(text => E.p(A.id("session-note"), text)),
          reason.fold(UI.Empty)(text => E.p(A.id("session-reason"), text)),
          facts(launched, workspace),
          chips("grants", launched.effective, dropped = false),
          chips("dropped", launched.dropped, dropped = true),
          if face == SessionFace.Running then
            val current = activity.filter(_.nonEmpty).getOrElse(since.fold("Running")(at => s"Running ${elapsed(at)}"))
            E.p(A.id("now"), current)
          else UI.Empty,
          if !words.ended then
            E.button(
              Face.Cancel,
              A.id("cancel"),
              A.`type`("button"),
              data("data-session", launched.session),
              "Cancel",
              Ev.onClick(_ => onCancel(launched.session)),
            )
          else UI.Empty,
        )

  private def pill(key: String, text: String): UI[Any] =
    E.p(Face.Pill, A.id("session-state"), data("data-pill", key), text)

  private def facts(opened: CardOpened, workspace: Option[String]): UI[Any] =
    E.dl(
      Face.Facts,
      fact("session", opened.session),
      fact("model", opened.model.getOrElse("")),
      fact("workspace", workspace.getOrElse("")),
    )

  private def fact(name: String, value: String): UI[Any] =
    fragment(E.dt(name), E.dd(data("data-field", name), value))

  private def chips(name: String, values: Chunk[CardPermission], dropped: Boolean): UI[Any] =
    E.ul(
      Face.ChipRow,
      data("data-chip-row", name),
      fragment(values.map { permission =>
        val mark = E.li(Face.Chip, data("data-chip", name), permission.toString)
        if dropped then E.li(Face.Chip, Face.Dropped, data("data-chip", name), permission.toString) else mark
      }*),
    )

  private def data(name: String, value: String): Attr[Any] =
    Attr.StaticAttr(name, AttrValue.Str(value))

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
end SessionView
