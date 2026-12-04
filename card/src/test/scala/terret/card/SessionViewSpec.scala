package terret.card

import ascent.dom.*
import heddle.mcp.apps.ui.*
import heddle.mcp.protocol.{
  CallToolResult,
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
    test("a host without resource subscriptions still paints the launch result") {
      framed(Offer.Unsupported) { (root, peer) =>
        ZIO.scoped {
          for
            _       <- SessionView.mount(peer.view, root)
            _       <- launch(peer.host)
            _       <- peer.calls.get.repeatUntil(_.nonEmpty)
            _       <- painted(root, "liveness", "Live")
            methods <- peer.methods.get
            label   <- ZIO.succeed(text(root, "liveness"))
            card    <- ZIO.succeed(text(root, "session"))
            model   <- ZIO.succeed(text(root, "model"))
            work    <- ZIO.succeed(text(root, "workspace"))
            calls   <- peer.calls.get
          yield assertTrue(
            label.contains("Live"),
            card.exists(_.contains("Subagents")),
            model.contains("grok"),
            work.contains("/work"),
            methods == Chunk("ui/initialize", Methods.CallTool),
            calls == Chunk("status"),
          )
        }
      }
    },
    test("a host without resource subscription polls status for the session") {
      framed(Offer.Unsupported) { (root, peer) =>
        ZIO.scoped {
          for
            _     <- SessionView.mount(peer.view, root)
            _     <- launch(peer.host)
            _     <- peer.calls.get.repeatUntil(_.nonEmpty)
            _     <- TestClock.adjust(5.seconds)
            _     <- ZIO.yieldNow
            _     <- painted(root, "liveness", "Live")
            calls <- peer.calls.get
            label <- ZIO.succeed(text(root, "liveness"))
          yield assertTrue(calls.contains("status"), label.contains("Live"))
        }
      }
    },
    test("a host whose server rejects status calls stays connecting without losing the card") {
      framed(Offer.Unavailable) { (root, peer) =>
        ZIO.scoped {
          for
            _     <- SessionView.mount(peer.view, root)
            _     <- launch(peer.host)
            _     <- peer.calls.get.repeatUntil(_.nonEmpty)
            _     <- TestClock.adjust(5.seconds)
            _     <- ZIO.yieldNow
            state <- ZIO.succeed(text(root, "session-state"))
            label <- ZIO.succeed(text(root, "liveness"))
          yield assertTrue(state.contains("Open"), label.contains("Connecting"))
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
    test("terminal state stops polling and reads as ended") {
      framed(Offer.Unsupported) { (root, peer) =>
        ZIO.scoped {
          for
            _      <- SessionView.mount(peer.view, root)
            _      <- launch(peer.host)
            _      <- peer.calls.get.repeatUntil(_.nonEmpty)
            _      <- peer.state.set(CardState.Ended(CardOutcome.Failed(CardFailure.BadResume)))
            _      <- TestClock.adjust(3.seconds)
            _      <- ZIO.yieldNow
            _      <- painted(root, "session-state", "Failed")
            calls  <- peer.calls.get
            _      <- TestClock.adjust(10.seconds)
            _      <- ZIO.yieldNow
            after  <- peer.calls.get
            label  <- ZIO.succeed(text(root, "liveness"))
            reason <- ZIO.succeed(text(root, "session-outcome"))
          yield assertTrue(
            calls.nonEmpty,
            after == calls,
            label.contains("Ended"),
            reason.contains("The session could not be resumed"),
          )
        }
      }
    },
    test("buffers an update during the first read and unsubscribes when its launch session ends") {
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
              _     <- peer.methods.get.repeatUntil(_.contains(Methods.UnsubscribeResource))
              _     <- peer.host.send(updated(SessionStates.uri))
              label <- ZIO.succeed(text(root, "liveness"))
            yield label
          }
          methods <- peer.methods.get
        yield assertTrue(
          reads.contains("Ended"),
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
  )

  private enum Offer:
    case Unsupported, Unavailable, Refused, Live

  private final case class Peer(
      view: ViewPort,
      host: ViewPort,
      methods: Ref[Chunk[String]],
      reads: Queue[RequestId],
      calls: Ref[Chunk[String]],
      state: Ref[CardState],
  )

  private def framed[E](offer: Offer)(use: (Element, Peer) => ZIO[Scope, E, TestResult]): ZIO[Any, E, TestResult] =
    ZIO.scoped {
      for
        root <- parent
        ends <- ViewPort.pair
        (view, host) = ends
        methods <- Ref.make(Chunk.empty[String])
        reads   <- Queue.unbounded[RequestId]
        calls   <- Ref.make(Chunk.empty[String])
        state   <- Ref.make[CardState](CardState.Running)
        peer = Peer(view, host, methods, reads, calls, state)
        _      <- answer(peer, offer).forkScoped
        result <- use(root, peer)
      yield result
    }

  private def launch(host: ViewPort) =
    for
      args       <- obj(CardLaunch("/work", Chunk(CardPermission.ReadWorkspace), Some("grok")))
      structured <- obj(opened)
      _          <- host.send(HostNotification.ToolInput(args).message)
      _          <- host.send(HostNotification.ToolResult(CallToolResult(Chunk.empty, Some(structured))).message)
    yield ()

  private def answer(peer: Peer, offer: Offer) =
    peer.host.receive.foreach {
      case Message.Request(id, method, params) =>
        val response = method match
          case "ui/initialize" => initBody(offer).flatMap(body => peer.host.send(Message.Result(id, body)))
          case Methods.SubscribeResource if offer == Offer.Refused =>
            peer.host.send(Message.Error(Some(id), RpcError.methodNotFound(method)))
          case Methods.SubscribeResource | Methods.UnsubscribeResource
              if params.get("uri").contains(Json.Str(SessionStates.uri)) =>
            peer.host.send(Message.Result(id, Json.Obj()))
          case Methods.ReadResource if params.get("uri").contains(Json.Str(SessionStates.uri)) =>
            peer.reads.offer(id).unit
          case Methods.CallTool if offer == Offer.Unavailable =>
            peer.calls.update(_ :+ "status") *> peer.host.send(
              Message.Error(Some(id), RpcError.methodNotFound("status"))
            )
          case Methods.CallTool =>
            val name = params.get("name").collect { case Json.Str(value) => value }.getOrElse("")
            peer.state.get.flatMap { state =>
              peer.calls.update(_ :+ name) *>
                obj(CardStatusView(opened.session, state)).flatMap { body =>
                  obj(CallToolResult(Chunk.empty, Some(body))).flatMap(result =>
                    peer.host.send(Message.Result(id, result))
                  )
                }
            }
          case _ => peer.host.send(Message.Error(Some(id), RpcError.methodNotFound(method)))
        peer.methods.update(_ :+ method) *> response
      case _ => ZIO.unit
    }

  private def reply(host: ViewPort, id: RequestId, phase: SessionPhase) =
    val body = SessionStates(Chunk(SessionStatus("other", SessionPhase.Failed), SessionStatus(opened.session, phase)))
    val resource = ResourceContents.Text(SessionStates.uri, Some(SessionStates.mimeType), body.toJson, None)
    obj(ReadResourceResult(Chunk(resource))).flatMap(json => host.send(Message.Result(id, json)))

  private def updated(uri: String): Message =
    Message.Notification(Notifications.ResourceUpdated, Json.Obj("uri" -> Json.Str(uri)))

  private def painted(root: Element, id: String, expected: String): UIO[Unit] =
    (ZIO.yieldNow *> ZIO.succeed(text(root, id))).repeatUntil(_.contains(expected)).unit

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

  private def obj[A: JsonEncoder](value: A): IO[JsonError, Json.Obj] =
    ZIO.fromEither(value.toJsonAST).mapError(JsonError.Message(_)).flatMap {
      case body: Json.Obj => ZIO.succeed(body)
      case _              => ZIO.fail(JsonError.Message("expected a JSON object"))
    }

  private def initBody(offer: Offer): IO[JsonError, Json.Obj] =
    val experimental = Option.when(offer == Offer.Refused || offer == Offer.Live)(
      Json.Obj("serverResources" -> Json.Obj("subscribe" -> Json.Bool(true)))
    )
    obj(
      InitializeResult(
        UiProtocol.Version,
        Implementation("host", "1"),
        HostCapabilities(experimental = experimental),
        HostContext.empty,
      )
    )
end SessionViewSpec
