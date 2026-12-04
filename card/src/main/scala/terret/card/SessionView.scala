package terret.card

import ascent.dom.*
import heddle.Endpoint
import heddle.Schema
import heddle.mcp.apps.ui.*
import heddle.mcp.apps.{Grant, Shed, UiUri, Visibility}
import heddle.mcp.client.McpError
import heddle.mcp.protocol.{Implementation, Message, Notifications, ResourceContents}
import heddle.route.PathDsl./
import zio.*
import zio.json.*
import zio.json.ast.Json

import scala.NamedTuple.NamedTuple
import scala.annotation.unused
import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal
import scala.util.Try

/** The browser API the card needs to report its own content size to the host. */
@js.native @JSGlobal("ResizeObserver")
private class ResizeObserver(@unused callback: js.Function1[js.Array[js.Any], Unit]) extends js.Object:
  def observe(target: js.Any): Unit = js.native
  def disconnect(): Unit            = js.native

/** The read-only view follows its launch session when the host supports resource subscriptions. */
object SessionView extends ZIOAppDefault:
  val NotLive = "Not live"

  private val open =
    Endpoint.post("sessions").in[CardLaunch].out[CardOpened].name("open").mcp("open")

  private val statusEndpoint =
    Endpoint.post("sessions" / "status").in[CardStatusRequest].out[CardStatusView].name("status").mcp("status")

  private val statusGrant = Grant(statusEndpoint, Visibility.App)

  val shed =
    Shed(
      UiUri("ui://terret/session"),
      "Session",
      Grant(open, Visibility.Model),
    )((status = statusGrant))

  private type Tools  = "status" *: EmptyTuple
  private type Grants = Grant[CardStatusRequest, Nothing, CardStatusView] *: EmptyTuple
  private type Bridge = AppBridge[CardLaunch, Nothing, CardOpened, Tools, Grants]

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
    val clear = ZIO.succeed(root.textContent = None)
    for
      stopped <- Promise.make[Nothing, Unit]
      offline <- Promise.make[Nothing, Unit]
      opened  <- Promise.make[Nothing, CardModel]
      updates <- ZIO.acquireRelease(Queue.sliding[Unit](1))(_.shutdown)
      card    <- ZIO.succeed(mountCard(root))
      _       <- ZIO.addFinalizer(clear)
      // Buffer invalidations before subscribing, including any arriving during the first read.
      inbound = port.receive
        .tap {
          case Message.Notification(Notifications.ResourceUpdated, body)
              if body.get("uri").contains(Json.Str(SessionStates.uri)) =>
            updates.offer(()).unit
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
      publish = (model: CardModel) => ZIO.succeed(paint(card, model)) *> resize(bridge, card)
      _ <- ZIO.succeed {
        CardView.installStyle()
        CardView.applyTheme(card, bridge.host.hostContext)
        paint(card, None)
      } *> resize(bridge, card)
      runtime <- ZIO.runtime[Any]
      _       <- ZIO.acquireRelease(observeSize(bridge, card, runtime))(release => ZIO.succeed(release()))
      _       <- bridge.context.foreach(context => ZIO.succeed(CardView.applyTheme(card, context))).forkScoped
      _       <- bridge.run
        .interruptWhen(stopped)
        .foreach { run =>
          val next = runModel(run)
          ZIO.succeed(paint(card, next)) *> resize(bridge, card) *>
            ZIO.foreachDiscard(next)(model => opened.succeed(model))
        }
        .forkScoped
      _ <- follow(bridge, opened, updates, stopped, offline, publish).forkScoped
      _ <- tickElapsed(card, stopped).forkScoped
    yield ()

  /** The elapsed label is derived from the turn start, so it keeps moving without new server traffic. */
  private def tickElapsed(
      card: HTMLElement,
      stopped: Promise[Nothing, Unit],
  ): UIO[Unit] =
    val tick = ZIO.sleep(1.second) *> Clock.currentTime(java.util.concurrent.TimeUnit.MILLISECONDS).flatMap { now =>
      ZIO.succeed(CardView.refreshElapsed(card, now))
    }
    tick.repeatUntil(_ => CardView.terminal(card)).unit.raceFirst(stopped.await).unit

  /** Resource subscription is the push path. Hosts that do not offer it get a bounded status poll. */
  private def follow(
      bridge: Bridge,
      opened: Promise[Nothing, CardModel],
      updates: Queue[Unit],
      stopped: Promise[Nothing, Unit],
      offline: Promise[Nothing, Unit],
      publish: CardModel => UIO[Unit],
  ): ZIO[Scope, Nothing, Unit] =
    def active(model: CardModel): Boolean = !CardModel.isTerminal(model.phase)

    def poll(model: CardModel): UIO[Unit] =
      def read(current: CardModel): UIO[CardModel] =
        bridge
          .call(_.status)(CardStatusRequest(current.session))
          .foldZIO(
            _ => publish(current.copy(liveness = Liveness.Connecting)).as(current),
            result =>
              val next = fromStatus(current, result)
              publish(next).as(next),
          )
      read(model).flatMap(first => ZIO.iterate(first)(active)(current => ZIO.sleep(2.seconds) *> read(current))).unit

    def live(model: CardModel): UIO[Unit] =
      def read(current: CardModel) =
        bridge.readResource(SessionStates.uri).flatMap(decode).flatMap { snapshot =>
          val next = snapshot.sessions
            .find(_.session == current.session)
            .fold(current.copy(liveness = Liveness.Offline))(fromResource(current, _))
          publish(next).as(next)
        }
      ZIO
        .scoped {
          ZIO.acquireReleaseInterruptible(bridge.subscribeResource(SessionStates.uri))(
            bridge.unsubscribeResource(SessionStates.uri).ignore.unlessZIO(offline.isDone).unit
          ) *> read(model).flatMap(first => ZIO.iterate(first)(active)(current => updates.take *> read(current))).unit
        }
        .catchAll(_ => publish(model.copy(liveness = Liveness.Offline)))

    val start = opened.await.flatMap { model =>
      if !active(model) then ZIO.unit
      else if bridge.offersResourceSubscribe then live(model)
      else poll(model)
    }
    start.raceFirst(stopped.await).unit
  end follow

  private def fromResource(model: CardModel, status: SessionStatus): CardModel =
    model.copy(
      phase = status.phase,
      liveness = Liveness.Live,
      reason = status.reason,
      workspace = status.workspace.filter(_.nonEmpty).getOrElse(model.workspace),
      home = status.home.filter(_.nonEmpty).orElse(model.home),
      progress = status.activity,
    )

  private def fromStatus(model: CardModel, status: CardStatusView): CardModel =
    model.copy(
      phase = CardModel.phase(status.state),
      liveness = Liveness.Live,
      reason = status.reason.orElse(CardModel.outcomeReason(status.state)),
      progress = status.activity,
    )

  private def mountCard(root: Element): HTMLElement =
    root.textContent = None
    val card = document.createElement(HtmlTag.div)
    val _    = root.appendChild(card)
    card

  private def paint(card: HTMLElement, model: Option[CardModel]): Unit =
    CardView.render(card, model, None, copy)

  private def paint(card: HTMLElement, model: CardModel): Unit =
    CardView.render(card, Some(model), None, copy)

  private def runModel(run: Run[CardLaunch, Nothing, CardOpened]): Option[CardModel] = run match
    case Run.Returned(_, opened) => Some(CardModel.from(opened))
    case Run.Failed(_, _)        => None
    case Run.Unreadable(_)       => None
    case Run.Cancelled(_)        => None
    case Run.Pending(_)          => None
    case Run.Called(_)           => None

  private def copy(text: String): Unit =
    val fallback = () => legacyCopy(text)
    Try(ascent.dom.window.navigator.clipboard.writeText(text)).toOption match
      case Some(promise) =>
        promise.`then`(
          _ => (),
          _ =>
            fallback()
            (),
        )
      case None => fallback()

  private def legacyCopy(text: String): Unit =
    val area = document.createElement(HtmlTag.textarea)
    area.value = text
    area.setAttribute("readonly", "")
    area.setAttribute("style", "position:fixed;opacity:0;pointer-events:none")
    document.body.foreach { body =>
      val _ = body.appendChild(area)
      area.select()
      Try(document.execCommand("copy"))
      val _ = body.removeChild(area)
    }

  /** A browser ResizeObserver keeps the iframe height honest after fonts, wrapping, or chip changes. */
  private def observeSize(
      bridge: Bridge,
      card: HTMLElement,
      runtime: Runtime[Any],
  ): UIO[() => Unit] =
    ZIO
      .attempt {
        val observer = ResizeObserver(_ =>
          Unsafe.unsafe { implicit unsafe =>
            val _ = runtime.unsafe.run(
              bridge.sizeChanged(Some(card.clientWidth.toDouble), Some(card.scrollHeight.toDouble)).ignore
            )
          }
        )
        observer.observe(card)
        () => observer.disconnect()
      }
      .catchAll(_ => ZIO.succeed(() => ()))

  /** The host sizes the iframe from this notification; report the card's actual content box. */
  private def resize(
      bridge: Bridge,
      card: HTMLElement,
  ): UIO[Unit] =
    ZIO
      .attempt {
        val height = math.max(card.scrollHeight.toDouble, card.clientHeight.toDouble)
        // Track the host viewport. A card that fills it cannot shrink if its own width is reported.
        val width = ascent.dom.window.innerWidth.toDouble
        (width, height)
      }
      .flatMap { (width, height) =>
        if height <= 0 then ZIO.unit
        else bridge.sizeChanged(Some(width), Some(height)).ignore
      }
      .ignore

  private def decode(contents: Chunk[ResourceContents]): IO[McpError, SessionStates] =
    val body = contents.collectFirst {
      case ResourceContents.Text(SessionStates.uri, Some(SessionStates.mimeType), text, _) => text
    }
    ZIO
      .fromEither(body.toRight("session states content missing").flatMap(_.fromJson[SessionStates]))
      .mapError(McpError.Protocol(_))
end SessionView

final case class CardStatusRequest(session: String) derives Schema, JsonCodec

final case class CardStatusView(
    session: String,
    state: CardState,
    activity: Option[CardActivity] = None,
    reason: Option[String] = None,
) derives Schema,
      JsonCodec
