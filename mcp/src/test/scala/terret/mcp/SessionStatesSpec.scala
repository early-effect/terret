package terret.mcp

import heddle.{Body, LinePipe, Request, Response, Status}
import heddle.mcp.approval.{ChallengeStore, WebAuthnVerifier}
import heddle.mcp.client.McpClient
import heddle.mcp.events.WebhookTransport
import heddle.mcp.protocol.*
import heddle.mcp.transport.Http
import heddle.sse.SseCodec
import terret.Terret
import terret.card.{SessionPhase, SessionStates}
import terret.config.TerretConfig
import terret.event.{CallId, Event, PlanStep, ToolCall, ToolName, TurnOutcome}
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.milestone.{MilestoneGate, Milestones}
import terret.prompt.Prompt
import terret.workspace.Workspace
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.stream.ZStream
import zio.test.*

object SessionStatesSpec extends ZIOSpecDefault:
  private val secret    = "session-states-test-key"
  private val subscribe = ClientRequest.SubscribeResource(SessionStates.uri)
  private val read      = ClientRequest.ReadResource(SessionStates.uri)

  def spec =
    val cases = suite("live session states")(
      test("an unkeyed MCP surface denies session state reads") {
        ZIO.scoped {
          for
            memory <- InMemory.make(Script.echo)
            terret <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
            served <- ZIO.fromEither(TerretMcp.served(terret, "test"))
            result <- served.mcp
              .handle(Message.stateless(RequestId.Num(1), read).json)
              .provide(
                served.mcp.eventsLayer,
                WebhookTransport.unavailable,
                Milestones.live,
                ChallengeStore.memory,
                WebAuthnVerifier.notConfigured,
              )
          yield assertTrue(result.flatMap(json => Message.decode(json).toOption).exists {
            case Message.Error(_, _: RpcError.Forbidden) => true
            case _                                       => false
          })
        }
      },
      test("the configured owner gets live updates and a disconnected listener loses membership") {
        ZIO.scoped {
          for
            finish <- Promise.make[Nothing, Unit]
            script = Script((_, _) => ZStream.fromZIO(finish.await.as(Event.TurnFinished(TurnOutcome.Completed))))
            memory <- InMemory.make(script)
            terret <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
            key    <- ZIO.fromOption(EventsKey.from(secret))
            served <- ZIO.fromEither(TerretMcp.served(terret, "test", key = Some(key)))
            result <- exercise(terret, served, finish).provideSome[Scope](
              served.mcp.eventsLayer,
              WebhookTransport.unavailable,
              Milestones.live,
              ChallengeStore.memory,
              WebAuthnVerifier.notConfigured,
            )
          yield result
        }
      },
      test("a journal note updates the activity line and sends a resource update") {
        ZIO.scoped {
          for
            plan   <- Promise.make[Nothing, Unit]
            output <- Promise.make[Nothing, Unit]
            tool   <- Promise.make[Nothing, Unit]
            finish <- Promise.make[Nothing, Unit]
            script = Script((_, _) =>
              ZStream.execute(plan.await) ++
                ZStream(Event.Plan(Chunk(PlanStep("writing the plan\nsecond")))) ++
                ZStream.execute(output.await) ++
                ZStream(
                  Event.ToolUpdated(
                    ToolCall(CallId("c1"), ToolName("bash"), Json.Obj("stdout" -> Json.Str("tests passed: 1\n")))
                  )
                ) ++
                ZStream.execute(tool.await) ++
                ZStream(Event.ToolStarted(ToolCall(CallId("c2"), ToolName("read_file"), Json.Obj()))) ++
                ZStream.execute(finish.await) ++
                ZStream(Event.TurnFinished(TurnOutcome.Completed))
            )
            gate   <- MilestoneGate.make
            memory <- InMemory.make(script)
            terret <- Terret.make(memory, TerretConfig.closed, Hooks.identity, gate)
            key    <- ZIO.fromOption(EventsKey.from(secret))
            served <- ZIO.fromEither(TerretMcp.served(terret, "test", key = Some(key)))
            result <- activity(terret, served, gate, plan, output, tool, finish).provideSome[Scope](
              served.mcp.eventsLayer,
              WebhookTransport.unavailable,
              Milestones.live,
              ChallengeStore.memory,
              WebAuthnVerifier.notConfigured,
            )
          yield result
        }
      },
      test("a trusted stdio client receives updates and a new connection starts without membership") {
        ZIO.scoped {
          for
            memory <- InMemory.make(Script.echo)
            terret <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
            served <- ZIO.fromEither(
              TerretMcp.served(terret, "test", removalAccess = TerretMcp.RemovalAccess.TrustedStdio)
            )
            observed <- stdioConnections(served).provideSome[Scope](
              served.mcp.eventsLayer,
              WebhookTransport.unavailable,
              Milestones.live,
              ChallengeStore.memory,
              WebAuthnVerifier.notConfigured,
            )
          yield observed
        }
      },
    )
    cases @@ TestAspect.timeout(30.seconds)

  private def stdioConnections(served: Served) =
    def connect =
      for
        pair <- LinePipe.connected
        (local, remote) = pair
        _      <- served.mcp.stdio(remote).forkScoped
        client <- McpClient.pipe(
          local,
          McpClient.Settings(Implementation("host", "1"), handshake = McpClient.Handshake.Session),
        )
      yield client
    val change     = served.mcp.resourceUpdated(SessionCard.stdioOwner, SessionStates.uri)
    val subscribed = ZIO.scoped {
      for
        client <- connect
        notes  <- client.openNotifications
        _      <- client.request(subscribe)
        _      <- change
        note   <- notes.runHead
      yield note.map(_.method)
    }
    for
      first  <- subscribed
      fresh  <- connect
      notes  <- fresh.openNotifications
      _      <- change *> served.mcp.toolsChanged
      second <- notes.runHead
    yield assertTrue(
      first.contains(Notifications.ResourceUpdated),
      second.exists(_.method == Notifications.ToolsListChanged),
    )

  private def activity(
      terret: Terret,
      served: Served,
      gate: MilestoneGate,
      plan: Promise[Nothing, Unit],
      output: Promise[Nothing, Unit],
      tool: Promise[Nothing, Unit],
      finish: Promise[Nothing, Unit],
  ) =
    val initialize = ClientRequest.Initialize(ProtocolVersion.Legacy, Json.Obj(), Some(Implementation("host", "1")))
    def route(req: Request)                      = served.routes(req).merge
    def row(snapshot: SessionStates, id: String) = snapshot.sessions.find(_.session == id)
    def until(inbox: Queue[String], sid: String)(ready: SessionStates => Boolean) =
      def pull(note: String) =
        route(post(read, Some(secret), Some(sid))).flatMap(states).map(snapshot => (note, snapshot))
      inbox.take.flatMap { note =>
        pull(note).flatMap { current =>
          ZIO.iterate(current)((_, snapshot) => !ready(snapshot)) { _ =>
            inbox.take.flatMap(pull)
          }
        }
      }
    for
      response  <- route(post(initialize, Some(secret)))
      sid       <- ZIO.fromOption(response.header(Http.SessionHeader))
      _         <- route(post(subscribe, Some(secret), Some(sid))).flatMap(result)
      first     <- route(listen(sid))
      inbox     <- Queue.unbounded[String]
      reader    <- notifications(first, inbox).forkScoped
      _         <- ZIO.yieldNow *> served.mcp.listeners(sid).repeatUntil(_ == 1)
      publisher <- MilestoneEvents.attach(gate, (id, line) => terret.rememberActivity(id, line))
      _         <- served.publishCards.forkScoped
      workspace <- ZIO.fromEither(Workspace.from("/work"))
      session   <- terret.open(workspace)
      path = session.workspace.path.toString
      _ <- terret.start(session.id, Prompt("go"))
      _ <- until(inbox, sid) { snapshot =>
        row(snapshot, session.id.value).exists { found =>
          found.phase == SessionPhase.Running && found.workspace.contains(path) && found.activity.isEmpty
        }
      }
      _     <- plan.succeed(())
      noted <- until(inbox, sid)(snapshot =>
        row(snapshot, session.id.value).exists(_.activity.contains("writing the plan"))
      )
      _ <- output.succeed(())
      _ <- terret
        .page(session.id, None)
        .repeatUntil(_.events.exists(_.event match
          case _: Event.ToolUpdated => true
          case _                    => false))
      _       <- publisher.settled
      held    <- route(post(read, Some(secret), Some(sid))).flatMap(states)
      _       <- tool.succeed(())
      started <- until(inbox, sid)(snapshot => row(snapshot, session.id.value).exists(_.activity.contains("read_file")))
      _       <- finish.succeed(())
      _       <- reader.interrupt
    yield assertTrue(
      noted._1 == Notifications.ResourceUpdated,
      row(noted._2, session.id.value).exists(found =>
        found.workspace.contains(path) && found.activity.contains("writing the plan")
      ),
      row(held, session.id.value).exists(_.activity.contains("writing the plan")),
      started._1 == Notifications.ResourceUpdated,
      row(started._2, session.id.value).exists(found =>
        found.workspace.contains(path) && found.activity.contains("read_file")
      ),
    )

  private def exercise(terret: Terret, served: Served, finish: Promise[Nothing, Unit]) =
    val initialize = ClientRequest.Initialize(ProtocolVersion.Legacy, Json.Obj(), Some(Implementation("host", "1")))
    def route(req: Request) = served.routes(req).merge
    for
      response  <- route(post(initialize, Some(secret)))
      sid       <- ZIO.fromOption(response.header(Http.SessionHeader))
      noKey     <- route(post(subscribe, None, Some(sid)))
      wrongKey  <- route(post(read, Some("wrong"), Some(sid)))
      refused   <- route(listen(sid).withHeader(EventsKey.Header, "wrong"))
      member    <- route(post(subscribe, Some(secret), Some(sid))).flatMap(result)
      first     <- route(listen(sid))
      inbox     <- Queue.unbounded[String]
      reader    <- notifications(first, inbox).forkScoped
      _         <- ZIO.yieldNow *> served.mcp.listeners(sid).repeatUntil(_ == 1)
      _         <- served.publishCards.forkScoped
      initial   <- inbox.take
      workspace <- ZIO.fromEither(Workspace.from("/work"))
      session   <- terret.open(workspace)
      _         <- inbox.take
      _         <- terret.start(session.id, Prompt("complete"))
      running   <- inbox.take
      active    <- route(post(read, Some(secret), Some(sid))).flatMap(states)
      _         <- finish.succeed(())
      ended     <- inbox.take
      complete  <- route(post(read, Some(secret), Some(sid)))
        .flatMap(states)
        .repeatUntil(_.sessions.exists(_.phase == SessionPhase.Completed))
      _         <- reader.interrupt
      remaining <- served.mcp.listeners(sid)
      second    <- route(listen(sid))
      rejoined  <- Queue.unbounded[String]
      _         <- notifications(second, rejoined).forkScoped
      _         <- ZIO.yieldNow *> served.mcp.listeners(sid).repeatUntil(_ == 1)
      _         <- served.mcp.resourceUpdated(SessionCard.httpOwner, SessionStates.uri) *> served.mcp.toolsChanged
      sentinel  <- rejoined.take
      renewed   <- route(post(subscribe, Some(secret), Some(sid))).flatMap(result)
      _         <- served.mcp.resourceUpdated(SessionCard.httpOwner, SessionStates.uri)
      updated   <- rejoined.take
    yield assertTrue(
      noKey.status == Status.Forbidden,
      wrongKey.status == Status.Forbidden,
      refused.status == Status.Forbidden,
      member.isInstanceOf[Message.Result],
      List(initial, running, ended, updated).forall(_ == Notifications.ResourceUpdated),
      active.sessions.map(row =>
        (row.session, row.phase, row.runningSince.nonEmpty, row.closure, row.workspace, row.activity)
      ) ==
        Chunk((session.id.value, SessionPhase.Running, true, None, Some(session.workspace.path.toString), None)),
      complete.sessions.map(row =>
        (row.session, row.phase, row.runningSince, row.closure, row.reason, row.workspace, row.activity)
      ) ==
        Chunk(
          (session.id.value, SessionPhase.Completed, None, None, None, Some(session.workspace.path.toString), None)
        ),
      remaining == 0,
      sentinel == Notifications.ToolsListChanged,
      renewed.isInstanceOf[Message.Result],
    )

  private def post(req: ClientRequest, key: Option[String], session: Option[String] = None): Request =
    val body       = Message.Request(RequestId.Num(1), req.method, req.params).json.toJson
    val request    = Request.post("/mcp", Body.json(body)).withHeader("Accept", "application/json")
    val identified = key.fold(request)(request.withHeader(EventsKey.Header, _))
    session.fold(identified)(identified.withHeader(Http.SessionHeader, _))

  private def listen(session: String): Request =
    Request
      .get("/mcp")
      .withHeader("Accept", "text/event-stream")
      .withHeader(Http.SessionHeader, session)
      .withHeader(EventsKey.Header, secret)

  private def notifications(response: Response, inbox: Queue[String]) =
    SseCodec
      .stream(response.body.toStream)
      .map(_.data)
      .map(decode)
      .collect { case Right(Message.Notification(method, _)) =>
        method
      }
      .runForeach(inbox.offer(_).unit)

  private enum ReplyError:
    case Io(cause: Throwable)
    case Json(detail: String)
    case Unexpected(message: Message)
    case MissingStates

  private def decode(raw: String): Either[ReplyError, Message] =
    raw.fromJson[Json].left.map(ReplyError.Json(_)).flatMap(Message.decode(_).left.map(ReplyError.Unexpected(_)))

  private def result(response: Response): IO[ReplyError, Message] =
    response.body.utf8.mapError(ReplyError.Io(_)).flatMap(raw => ZIO.fromEither(decode(raw)))

  private def states(response: Response): IO[ReplyError, SessionStates] = result(response).flatMap {
    case Message.Result(_, json) =>
      for
        decoded <- ZIO.fromEither(json.as[ReadResourceResult].left.map(ReplyError.Json(_)))
        body    <- ZIO
          .fromOption(decoded.contents.collectFirst {
            case ResourceContents.Text(SessionStates.uri, Some(SessionStates.mimeType), text, _) => text
          })
          .orElseFail(ReplyError.MissingStates)
        snapshot <- ZIO.fromEither(body.fromJson[SessionStates].left.map(ReplyError.Json(_)))
      yield snapshot
    case other => ZIO.fail(ReplyError.Unexpected(other))
  }
end SessionStatesSpec
