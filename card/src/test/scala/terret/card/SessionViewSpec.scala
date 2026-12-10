package terret.card

import ascent.dom.*
import heddle.mcp.apps.ui.*
import heddle.mcp.protocol.{
  CallToolResult,
  ContentBlock,
  Implementation,
  Message,
  Methods,
  Notifications,
  ReadResourceResult,
  RequestId,
  ResourceContents,
  RpcError,
}
import terret.test.NodeDom
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

object SessionViewSpec extends ZIOSpecDefault:
  private val opened = CardOpened(
    session = "s-1",
    effective = Chunk(CardPermission.ReadWorkspace, CardPermission.SpawnSubagents),
    dropped = Chunk(CardPermission.Network),
    state = CardState.Open,
    model = Some("grok"),
    workspace = Some("/work"),
  )

  def spec =
    val tests = cases
    tests @@ TestAspect.sequential @@ NodeDom.aspect @@ TestAspect.timeout(30.seconds)

  private def cases = suite("session view")(
    test("a host without subscribe reads the session on an interval and on a forwarded update") {
      framed(Offer.Unsupported) { (root, peer) =>
        ZIO.scoped {
          for
            _       <- SessionView.mount(peer.view, root)
            _       <- launch(peer.host)
            _       <- painted(root, "session-state", "Open")
            initial <- ZIO.succeed(text(root, "liveness"))
            first   <- peer.reads.take
            _       <- reply(peer.host, first, SessionPhase.Running)
            _       <- painted(root, "session-state", "Running")
            _       <- painted(root, "liveness", "live")
            _       <- TestClock.adjust(SessionView.pollInterval)
            next    <- peer.reads.take
            _       <- reply(peer.host, next, SessionPhase.Completed)
            _       <- painted(root, "session-state", "Completed")
            _       <- peer.host.send(updated(SessionStates.uri))
            pushed  <- peer.reads.take
            _       <- reply(peer.host, pushed, SessionPhase.Running)
            _       <- painted(root, "session-state", "Running")
            methods <- peer.methods.get
            card    <- ZIO.succeed(text(root, "session"))
          yield assertTrue(
            initial.contains(SessionView.NotLive),
            card.exists(_.contains("SpawnSubagents")),
            card.exists(_.contains("/work")),
            methods.contains(Methods.ReadResource),
            !methods.contains(Methods.SubscribeResource),
          )
        }
      }
    },
    test("a refused subscription leaves the initial card visibly offline") {
      framed(Offer.Refused) { (root, peer) =>
        ZIO.scoped {
          for
            _       <- SessionView.mount(peer.view, root)
            _       <- launch(peer.host)
            _       <- painted(root, "liveness", SessionView.NotLive)
            methods <- peer.methods.get
            state   <- ZIO.succeed(text(root, "session-state"))
          yield assertTrue(
            methods.contains(Methods.SubscribeResource),
            !methods.contains(Methods.ReadResource),
            state.contains("Open"),
          )
        }
      }
    },
    test("buffers an update during the first read, paints only its launch session, and unsubscribes on close") {
      framed(Offer.Live) { (root, peer) =>
        for
          reads <- ZIO.scoped {
            for
              _     <- SessionView.mount(peer.view, root)
              _     <- launch(peer.host)
              first <- peer.reads.take
              _     <- peer.host.send(updated(SessionStates.uri))
              _     <- reply(peer.host, first, SessionPhase.Running)
              next  <- peer.reads.take
              _     <- reply(peer.host, next, SessionPhase.Completed)
              _     <- painted(root, "session-state", "Completed")
              label <- ZIO.succeed(text(root, "liveness"))
            yield label
          }
          methods <- peer.methods.get
        yield assertTrue(
          reads.contains("live"),
          methods == Chunk(
            "ui/initialize",
            Methods.SubscribeResource,
            Methods.ReadResource,
            Methods.ReadResource,
            Methods.UnsubscribeResource,
          ),
          root.textContent.forall(_.isEmpty),
        )
      }
    },
    test("connecting holds until the first decisive result") {
      framed(Offer.Unsupported) { (root, peer) =>
        ZIO.scoped {
          for
            _    <- SessionView.mount(peer.view, root)
            _    <- painted(root, "session-state", "Connecting")
            args <- obj(CardLaunch("/work", Chunk(CardPermission.ReadWorkspace), Some("grok")))
            _    <- peer.host.send(HostNotification.ToolInput(args).message)
            _    <- painted(root, "session-state", "Connecting")
            card <- ZIO.succeed(text(root, "session"))
          yield assertTrue(!card.exists(_.contains("/work")))
        }
      }
    },
    test("a tool result with no input paints Open and follows the session") {
      framed(Offer.Live) { (root, peer) =>
        ZIO.scoped {
          for
            _     <- SessionView.mount(peer.view, root)
            _     <- resultOnly(peer.host)
            first <- peer.reads.take
            _     <- replyStatus(peer.host, first, SessionStatus(opened.session, SessionPhase.Open))
            _     <- painted(root, "liveness", "live")
            state <- ZIO.succeed(text(root, "session-state"))
            label <- ZIO.succeed(text(root, "liveness"))
          yield assertTrue(state.contains("Open"), label.contains("live"))
        }
      }
    },
    test("an unreadable tool result shows the failed card") {
      framed(Offer.Unsupported) { (root, peer) =>
        ZIO.scoped {
          for
            _ <- SessionView.mount(peer.view, root)
            result = CallToolResult(Chunk.empty, Some(Json.Obj("nope" -> Json.Str("x"))))
            _     <- peer.host.send(HostNotification.ToolResult(result).message)
            _     <- painted(root, "session-reason", "The open result could not be read.")
            state <- ZIO.succeed(text(root, "session-state"))
          yield assertTrue(state.contains("Failed"))
        }
      }
    },
    test("a delivered open failure shows the failed card and the reason") {
      framed(Offer.Unsupported) { (root, peer) =>
        ZIO.scoped {
          for
            _      <- SessionView.mount(peer.view, root)
            _      <- failOpen(peer.host, "upstream 502")
            _      <- painted(root, "session-reason", "upstream 502")
            state  <- ZIO.succeed(text(root, "session-state"))
            reason <- ZIO.succeed(text(root, "session-reason"))
          yield assertTrue(state.contains("Failed"), reason.contains("upstream 502"))
        }
      }
    },
    test("a cancelled open shows the reason") {
      framed(Offer.Unsupported) { (root, peer) =>
        ZIO.scoped {
          for
            _     <- SessionView.mount(peer.view, root)
            args  <- obj(CardLaunch("/work", Chunk(CardPermission.ReadWorkspace)))
            _     <- peer.host.send(HostNotification.ToolInput(args).message)
            _     <- peer.host.send(HostNotification.ToolCancelled(Some("stopped")).message)
            _     <- painted(root, "session-reason", "stopped")
            state <- ZIO.succeed(text(root, "session-state"))
          yield assertTrue(state.contains("Cancelled"))
        }
      }
    },
    test("a snapshot opening pill is Opening") {
      framed(Offer.Live) { (root, peer) =>
        ZIO.scoped {
          for
            _     <- SessionView.mount(peer.view, root)
            _     <- launch(peer.host)
            first <- peer.reads.take
            _     <- replyStatus(peer.host, first, SessionStatus(opened.session, SessionPhase.Opening))
            _     <- painted(root, "session-state", "Opening")
          yield assertTrue(true)
        }
      }
    },
    test("a running snapshot paints the workspace and the activity line") {
      framed(Offer.Live) { (root, peer) =>
        ZIO.scoped {
          for
            _     <- SessionView.mount(peer.view, root)
            _     <- launch(peer.host)
            first <- peer.reads.take
            _     <- replyStatus(
              peer.host,
              first,
              SessionStatus(
                opened.session,
                SessionPhase.Running,
                runningSince = Some(1L),
                workspace = Some("/checkout"),
                activity = Some("writing the plan"),
              ),
            )
            _         <- shown(root, "now", "writing the plan")
            now       <- ZIO.succeed(text(root, "now"))
            workspace <- ZIO.succeed(field(root, "workspace"))
          yield assertTrue(now.contains("writing the plan"), workspace.contains("/checkout"))
        }
      }
    },
    test("a running snapshot shows Running and the elapsed time") {
      framed(Offer.Live) { (root, peer) =>
        ZIO.scoped {
          for
            _     <- SessionView.mount(peer.view, root)
            _     <- launch(peer.host)
            first <- peer.reads.take
            _     <- replyStatus(
              peer.host,
              first,
              SessionStatus(opened.session, SessionPhase.Running, runningSince = Some(1L)),
            )
            _   <- shown(root, "now", "Running ")
            now <- ZIO.succeed(text(root, "now"))
          yield assertTrue(now.exists(_.matches("Running (\\d+h )?(\\d+m )?\\d+s")))
        }
      }
    },
    test("a settled turn keeps its outcome and says another run is accepted") {
      framed(Offer.Live) { (root, peer) =>
        ZIO.scoped {
          for
            _     <- SessionView.mount(peer.view, root)
            _     <- launch(peer.host)
            first <- peer.reads.take
            _     <- replyStatus(peer.host, first, SessionStatus(opened.session, SessionPhase.Completed))
            _     <- painted(root, "session-note", SessionFace.again)
            state <- ZIO.succeed(text(root, "session-state"))
          yield assertTrue(state.contains("Completed"))
        }
      }
    },
    test("a read that omits the session is ended, not found") {
      framed(Offer.Live) { (root, peer) =>
        ZIO.scoped {
          for
            _     <- SessionView.mount(peer.view, root)
            _     <- launch(peer.host)
            first <- peer.reads.take
            _     <- replyStatus(peer.host, first, SessionStatus("other", SessionPhase.Open))
            _     <- painted(root, "session-state", "Ended")
            note  <- ZIO.succeed(text(root, "session-note"))
          yield assertTrue(note.contains("This process does not have this session."))
        }
      }
    },
    test("a closed session is ended") {
      framed(Offer.Live) { (root, peer) =>
        ZIO.scoped {
          for
            _     <- SessionView.mount(peer.view, root)
            _     <- launch(peer.host)
            first <- peer.reads.take
            _     <- replyStatus(
              peer.host,
              first,
              SessionStatus(opened.session, SessionPhase.Completed, closure = Some(CardClosure.Shutdown)),
            )
            _    <- painted(root, "session-note", "Closed.")
            pill <- ZIO.succeed(text(root, "session-state"))
          yield assertTrue(pill.contains("Ended"))
        }
      }
    },
    test("a retired session is ended") {
      framed(Offer.Live) { (root, peer) =>
        ZIO.scoped {
          for
            _     <- SessionView.mount(peer.view, root)
            _     <- launch(peer.host)
            first <- peer.reads.take
            _     <- replyStatus(
              peer.host,
              first,
              SessionStatus(opened.session, SessionPhase.Open, closure = Some(CardClosure.Retired)),
            )
            _ <- painted(root, "session-note", "Retired.")
          yield assertTrue(true)
        }
      }
    },
    test("a shown session offers Cancel and the click names that session") {
      framed(Offer.Unsupported) { (root, peer) =>
        ZIO.scoped {
          for
            _      <- SessionView.mount(peer.view, root)
            _      <- launch(peer.host)
            _      <- painted(root, "cancel", "Cancel")
            _      <- ZIO.succeed(press(root, "cancel"))
            _      <- (ZIO.yieldNow *> peer.methods.get).repeatUntil(_.contains(Methods.CallTool))
            calls  <- peer.calls.get
            button <- ZIO.succeed(root.querySelector("#cancel").flatMap(_.getAttribute("data-session")))
          yield
            val sent = calls.collect { case (Methods.CallTool, params) => params }
            assertTrue(
              button.contains("s-1"),
              sent.exists { params =>
                params.get("name").contains(Json.Str("cancel")) &&
                params.get("arguments").exists {
                  case body: Json.Obj => body.get("session").contains(Json.Str("s-1"))
                  case _              => false
                }
              },
            )
        }
      }
    },
    test("an ended session hides Cancel") {
      framed(Offer.Live) { (root, peer) =>
        ZIO.scoped {
          for
            _     <- SessionView.mount(peer.view, root)
            _     <- launch(peer.host)
            first <- peer.reads.take
            _     <- replyStatus(
              peer.host,
              first,
              SessionStatus(opened.session, SessionPhase.Completed, closure = Some(CardClosure.Shutdown)),
            )
            _      <- painted(root, "session-note", "Closed.")
            button <- ZIO.succeed(root.querySelector("#cancel"))
          yield assertTrue(button.isEmpty)
        }
      }
    },
    test("the host theme is copied onto the card root") {
      val context = HostContext(
        theme = Some(Theme.Dark),
        styles = Some(HostStyles(Map(HostVar.ColorBackgroundPrimary -> "#111111"))),
      )
      framed(Offer.Unsupported, context) { (root, peer) =>
        ZIO.scoped {
          for
            _ <- SessionView.mount(peer.view, root)
            _ <- painted(root, "session-state", "Connecting")
          yield assertTrue(
            root.getAttribute("data-theme").contains("dark"),
            root.getAttribute("style").exists(_.contains("--color-background-primary:#111111")),
          )
        }
      }
    },
  )

  private enum Offer:
    case Unsupported, Refused, Live

  private final case class Peer(
      view: ViewPort,
      host: ViewPort,
      methods: Ref[Chunk[String]],
      calls: Ref[Chunk[(String, Json.Obj)]],
      reads: Queue[RequestId],
  )

  private def framed[E](
      offer: Offer,
      context: HostContext = HostContext.empty,
  )(use: (Element, Peer) => ZIO[Scope, E, TestResult]): ZIO[Any, E, TestResult] =
    ZIO.scoped {
      for
        root <- parent
        ends <- ViewPort.pair
        (view, host) = ends
        methods <- Ref.make(Chunk.empty[String])
        calls   <- Ref.make(Chunk.empty[(String, Json.Obj)])
        reads   <- Queue.unbounded[RequestId]
        peer = Peer(view, host, methods, calls, reads)
        _      <- answer(peer, offer, context).forkScoped
        result <- use(root, peer)
      yield result
    }

  private def resultOnly(host: ViewPort) =
    obj(opened).flatMap { structured =>
      host.send(HostNotification.ToolResult(CallToolResult(Chunk.empty, Some(structured))).message)
    }

  private def launch(host: ViewPort) =
    for
      args       <- obj(CardLaunch("/work", Chunk(CardPermission.ReadWorkspace), Some("grok")))
      structured <- obj(opened)
      _          <- host.send(HostNotification.ToolInput(args).message)
      _          <- host.send(HostNotification.ToolResult(CallToolResult(Chunk.empty, Some(structured))).message)
    yield ()

  private def failOpen(host: ViewPort, message: String) =
    for
      args <- obj(CardLaunch("/work", Chunk(CardPermission.ReadWorkspace), Some("grok")))
      _    <- host.send(HostNotification.ToolInput(args).message)
      failed = CallToolResult(Chunk(ContentBlock.Text(message)), isError = Some(true))
      _ <- host.send(HostNotification.ToolResult(failed).message)
    yield ()

  private def answer(peer: Peer, offer: Offer, context: HostContext) =
    peer.host.receive.foreach {
      case Message.Request(id, method, params) =>
        val response = method match
          case "ui/initialize" => initBody(offer, context).flatMap(body => peer.host.send(Message.Result(id, body)))
          case Methods.SubscribeResource if offer == Offer.Refused =>
            peer.host.send(Message.Error(Some(id), RpcError.methodNotFound(method)))
          case Methods.SubscribeResource | Methods.UnsubscribeResource
              if params.get("uri").contains(Json.Str(SessionStates.uri)) =>
            peer.host.send(Message.Result(id, Json.Obj()))
          case Methods.ReadResource if params.get("uri").contains(Json.Str(SessionStates.uri)) =>
            peer.reads.offer(id).unit
          case _ => peer.host.send(Message.Error(Some(id), RpcError.methodNotFound(method)))
        peer.calls.update(_ :+ (method -> params)) *> peer.methods.update(_ :+ method) *> response
      case _ => ZIO.unit
    }

  private def reply(host: ViewPort, id: RequestId, phase: SessionPhase) =
    replyStatus(host, id, SessionStatus(opened.session, phase), SessionStatus("other", SessionPhase.Failed))

  private def replyStatus(host: ViewPort, id: RequestId, rows: SessionStatus*) =
    val body     = SessionStates(Chunk.from(rows))
    val resource = ResourceContents.Text(SessionStates.uri, Some(SessionStates.mimeType), body.toJson, None)
    obj(ReadResourceResult(Chunk(resource))).flatMap(json => host.send(Message.Result(id, json)))

  private def updated(uri: String): Message =
    Message.Notification(Notifications.ResourceUpdated, Json.Obj("uri" -> Json.Str(uri)))

  private def painted(root: Element, id: String, expected: String): UIO[Unit] =
    (ZIO.yieldNow *> ZIO.succeed(text(root, id))).repeatUntil(_.contains(expected)).unit

  private def shown(root: Element, id: String, prefix: String): UIO[Unit] =
    (ZIO.yieldNow *> ZIO.succeed(text(root, id))).repeatUntil(_.exists(_.startsWith(prefix))).unit

  private def press(root: Element, id: String): Unit =
    root.querySelector(s"#$id").foreach {
      case button: HTMLButtonElement => button.click()
      case target                    =>
        val _ = target.dispatchEvent(new Event("click"))
    }

  private def parent: ZIO[Scope, Nothing, Element] =
    ZIO.acquireRelease(ZIO.succeed {
      val div = document.createElement(HtmlTag.div)
      document.documentElement.foreach { node =>
        val _ = node.appendChild(div)
      }
      div
    })(div =>
      ZIO.succeed(div.parentNode.foreach { node =>
        val _ = node.removeChild(div)
      })
    )

  private def text(root: Element, id: String): Option[String] =
    root.querySelector(s"#$id").flatMap(_.textContent)

  private def field(root: Element, name: String): Option[String] =
    root.querySelector(s"[data-field='$name']").flatMap(_.textContent)

  private def obj[A: JsonEncoder](value: A): IO[JsonError, Json.Obj] =
    ZIO.fromEither(value.toJsonAST).mapError(JsonError.Message(_)).flatMap {
      case body: Json.Obj => ZIO.succeed(body)
      case _              => ZIO.fail(JsonError.Message("expected a JSON object"))
    }

  private def initBody(offer: Offer, context: HostContext): IO[JsonError, Json.Obj] =
    val experimental = Option.unless(offer == Offer.Unsupported)(
      Json.Obj("serverResources" -> Json.Obj("subscribe" -> Json.Bool(true)))
    )
    obj(
      InitializeResult(
        UiProtocol.Version,
        Implementation("host", "1"),
        HostCapabilities(experimental = experimental),
        context,
      )
    )
end SessionViewSpec
