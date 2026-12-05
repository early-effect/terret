package terret.card

import ascent.dom.*
import heddle.Endpoint
import heddle.mcp.apps.ui.*
import heddle.mcp.apps.{Grant, Shed, UiUri, Visibility}
import heddle.mcp.client.McpError
import heddle.mcp.protocol.{Implementation, Message, Notifications, ResourceContents}
import zio.*
import zio.json.*
import zio.json.ast.Json

/** The read-only view follows its launch session when the host supports resource subscriptions. */
object SessionView extends ZIOAppDefault:
  val NotLive = "not live"

  private val open =
    Endpoint.post("sessions").in[CardLaunch].out[CardOpened].name("open").mcp("open")

  val shed: Shed[Grant[CardLaunch, Nothing, CardOpened], EmptyTuple, EmptyTuple] =
    Shed.only(UiUri("ui://terret/session"), "Session", Grant(open, Visibility.Model))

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
      opened  <- Promise.make[Nothing, (String, Element)]
      updates <- ZIO.acquireRelease(Queue.sliding[Unit](1))(_.shutdown)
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
      liveness <- ZIO.succeed {
        val node = document.createElement(HtmlTag.p)
        node.setAttribute("id", "liveness")
        node.textContent = Option.unless(bridge.offersResourceSubscribe)(NotLive)
        val _ = root.appendChild(node)
        node
      }
      _ <- bridge.run
        .interruptWhen(stopped)
        .foreach { run =>
          ZIO.succeed(paint(root, liveness, run)).flatMap(result => ZIO.foreachDiscard(result)(opened.succeed(_)))
        }
        .forkScoped
      _ <- ZIO.when(bridge.offersResourceSubscribe) {
        val follow = opened.await.flatMap { (session, state) =>
          ZIO
            .scoped {
              ZIO.acquireReleaseInterruptible(bridge.subscribeResource(SessionStates.uri))(
                bridge.unsubscribeResource(SessionStates.uri).ignore.unlessZIO(offline.isDone).unit
              ) *> {
                val refresh = bridge.readResource(SessionStates.uri).flatMap(decode).flatMap { snapshot =>
                  ZIO.succeed {
                    state.textContent =
                      Some(snapshot.sessions.find(_.session == session).fold("unavailable")(_.phase.toString))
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

  private def paint(
      root: Element,
      liveness: Element,
      run: Run[CardLaunch, Nothing, CardOpened],
  ): Option[(String, Element)] =
    val card = document.createElement(HtmlTag.dl)
    card.setAttribute("id", "session")
    val result = run match
      case Run.Returned(_, opened) =>
        row(card, "session", opened.session)
        val state = row(card, "state", phase(opened.state).toString)
        state.setAttribute("id", "session-state")
        row(card, "model", opened.model.getOrElse(""))
        row(card, "workspace", opened.workspace.getOrElse(""))
        row(card, "effective", names(opened.effective))
        row(card, "dropped", names(opened.dropped))
        Some(opened.session -> state)
      case Run.Failed(_, failure) =>
        row(card, "result", failure.toString)
        None
      case Run.Unreadable(detail) =>
        row(card, "result", detail)
        None
      case Run.Cancelled(reason) =>
        row(card, "result", reason.getOrElse("cancelled"))
        None
      case Run.Pending(_) | Run.Called(_) => None
    if card.childNodes.length > 0 then
      root.textContent = None
      val _ = root.appendChild(card)
      val _ = root.appendChild(liveness)
    result

  private def phase(state: CardState): SessionPhase = state match
    case CardState.Open                           => SessionPhase.Open
    case CardState.Running                        => SessionPhase.Running
    case CardState.Settled(CardOutcome.Completed) => SessionPhase.Completed
    case CardState.Settled(CardOutcome.Cancelled) => SessionPhase.Cancelled
    case CardState.Settled(CardOutcome.Failed(_)) => SessionPhase.Failed

  private def names(values: Chunk[CardPermission]): String =
    values.map(_.toString).mkString(", ")

  private def row(card: Element, label: String, value: String): Element =
    val term = document.createElement(HtmlTag.dt)
    val data = document.createElement(HtmlTag.dd)
    term.textContent = Some(label)
    data.textContent = Some(value)
    val _ = card.appendChild(term)
    val _ = card.appendChild(data)
    data
end SessionView
