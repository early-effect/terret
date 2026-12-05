package terret.mcp

import heddle.mcp.Mcp
import heddle.mcp.events.{Events, WebhookTransport}
import heddle.mcp.protocol.{ClientRequest, Message, RequestId, ToolName}
import slayer.*
import terret.Terret
import terret.config.TerretConfig
import terret.error.TerretError
import terret.event.{CallId, Event, PlanStep, ToolCall, ToolName as EventTool, TurnOutcome}
import terret.harness.{HarnessFailure, ProtocolFault, RpcRejection}
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.milestone.{Milestones, Notice}
import terret.permission.{Ceiling, Permission}
import terret.prompt.Prompt
import terret.session.SessionId
import terret.workspace.{Workspace, WorkspaceError}
import zio.json.*
import zio.json.ast.Json
import zio.stream.ZStream
import zio.test.*
import zio.{Chunk, Ref, UIO, ZIO, ZLayer}

object ExportCatchUpSpec extends ZIOSpecDefault:
  private type Env = Milestones & Events.Env & heddle.mcp.approval.StepUp.Env

  private val edit =
    ToolCall(CallId("c1"), EventTool("Edit"), Json.Obj("secret" -> Json.Str("no")))

  private val script = Script((_, _) =>
    ZStream(
      Event.Assistant("hello"),
      Event.Thought("hmm"),
      Event.ToolStarted(edit),
      Event.ToolUpdated(edit),
      Event.Plan(Chunk(PlanStep("step"))),
      Event.TurnFinished(TurnOutcome.Completed),
    )
  )

  private val toolEvent = WireEvent.ToolStarted(edit.id.value, edit.name.value, edit.input.toJson)

  private val finished = WireEvent.TurnFinished(WireOutcome.Completed)

  private val ended = WireState.Settled(WireOutcome.Completed)

  def spec = suite("export catch-up")(
    test("milestones and latest keep the tail cursor") {
      served(Milestones.live) { (terret, mcp) =>
        for
          id       <- run(terret)
          whole    <- call(mcp, "export", ExportJob(id), 1)
          marked   <- call(mcp, "export", ExportJob(id, milestones = Some(true)), 2)
          newest   <- call(mcp, "export", ExportJob(id, milestones = Some(true), latest = Some(1)), 3)
          after    <- call(mcp, "export", ExportJob(id, after = Some(2), milestones = Some(true)), 4)
          refused  <- call(mcp, "export", ExportJob(id, latest = Some(0)), 5)
          negative <- call(mcp, "export", ExportJob(id, after = Some(-1)), 6)
        yield assertTrue(
          log(whole) == Right(Log(id, full, Some(5), ended)),
          log(marked) == Right(Log(id, Chunk(finished), Some(5), ended)),
          log(newest) == Right(Log(id, Chunk(finished), Some(5), ended)),
          log(after) == Right(Log(id, Chunk(finished), Some(5), ended)),
          failure(refused) == Right(JobFailure.BadLatest),
          failure(negative) == Right(JobFailure.BadCursor),
        )
      }
    },
    test("latest classifies newest first and stops at the requested matches or the exclusive cursor") {
      val prefix     = Chunk.fromIterable(0 until 3000).map(n => Event.Assistant(s"retained $n"))
      val discarded  = Event.Pushed("main", "older")
      val older      = Event.Pushed("main", "first")
      val newer      = Event.Pushed("main", "second")
      val between    = Event.Thought("between milestones")
      val tail       = Event.Thought("past the last milestone")
      val suffix     = Chunk(older, between, newer, tail)
      val after      = Some((full.length + prefix.length).toLong)
      val cursor     = Some((full.length + prefix.length + suffix.length).toLong)
      val milestones = Chunk(WireEvent.Pushed("main", "first"), WireEvent.Pushed("main", "second"))
      val newest     = Chunk(WireEvent.Pushed("main", "second"), WireEvent.Thought("past the last milestone"))
      for
        seen   <- Ref.make(Chunk.empty[Event])
        result <- served(recording(seen)) { (terret, mcp) =>
          for
            session <- runSession(terret)
            _       <- ZIO.foreachDiscard(prefix ++ Chunk(discarded) ++ suffix)(terret.note(session, _))
            id = session.value
            latest     <- call(mcp, "export", ExportJob(id, milestones = Some(true), latest = Some(2)), 1)
            latestSeen <- seen.getAndSet(Chunk.empty)
            limited    <- call(mcp, "export", ExportJob(id, after, Some(true), Some(3)), 2)
            limitSeen  <- seen.getAndSet(Chunk.empty)
            forward    <- call(mcp, "export", ExportJob(id, after, Some(true)), 3)
            directSeen <- seen.getAndSet(Chunk.empty)
            plain      <- call(mcp, "export", ExportJob(id, latest = Some(2)), 4)
            plainSeen  <- seen.getAndSet(Chunk.empty)
            past       <- call(mcp, "export", ExportJob(id, Some(Long.MaxValue), Some(true), Some(2)), 5)
            pastSeen   <- seen.get
          yield assertTrue(
            log(latest) == Right(Log(id, milestones, cursor, ended)),
            latestSeen == suffix.reverse,
            log(limited) == Right(Log(id, milestones, cursor, ended)),
            limitSeen == suffix.reverse,
            log(forward) == Right(Log(id, milestones, cursor, ended)),
            directSeen == suffix,
            log(plain) == Right(Log(id, newest, cursor, ended)),
            plainSeen.isEmpty,
            log(past) == Right(Log(id, Chunk.empty, cursor, ended)),
            pastSeen.isEmpty,
          )
        }
      yield result
    },
    test("status and milestone export carry the ACP rejection code, message, and JSON data") {
      val data    = Json.Obj("detail" -> Json.Str("model is unavailable"), "retry" -> Json.Bool(false))
      val message = "Cannot run the prompt"
      val reason  = RpcRejection.bounded(-32603, message, Some(data))
      val fault   = HarnessFailure.Protocol(ProtocolFault.Rejected(reason))
      val source  = Script((_, _) => ZStream(Event.TurnFinished(TurnOutcome.Failed(fault))))
      val wire    = WireFailure.Protocol(WireFault.Rejected(-32603, message, Some(data.toJson)))
      val failed  = WireOutcome.Failed(wire)
      val state   = WireState.Settled(failed)
      served(Milestones.live, source) { (terret, mcp) =>
        for
          id       <- run(terret)
          status   <- call(mcp, "status", SessionJob(id), 1)
          exported <- call(mcp, "export", ExportJob(id, milestones = Some(true)), 2)
        yield assertTrue(
          structured(status).flatMap(_.as[StatusView]) == Right(StatusView(id, state)),
          log(exported) == Right(Log(id, Chunk(WireEvent.TurnFinished(failed)), Some(0), state)),
        )
      }
    },
    test("export asks the milestone service, and a miss still reports the tail") {
      served(stubbed[Milestones]) { (terret, mcp) =>
        for
          id     <- run(terret)
          plain  <- call(mcp, "export", ExportJob(id, milestones = Some(false)), 1)
          _      <- stub[Milestones](_.classify(any[Event]))(ZIO.succeed(Chunk.empty[Notice]))
          caught <- call(mcp, "export", ExportJob(id, milestones = Some(true)), 2)
        yield assertTrue(
          log(plain) == Right(Log(id, full, Some(5), ended)),
          log(caught) == Right(Log(id, Chunk.empty, Some(5), ended)),
        )
      }
    },
  )

  private val full = Chunk(
    WireEvent.Assistant("hello"),
    WireEvent.Thought("hmm"),
    toolEvent,
    WireEvent.ToolUpdated(edit.id.value, edit.name.value, edit.input.toJson),
    WireEvent.Plan(Chunk("step")),
    finished,
  )

  private def recording(seen: Ref[Chunk[Event]]): ZLayer[Any, Nothing, Milestones] =
    ZLayer.succeed(new Milestones:
      def classify(event: Event): UIO[Chunk[Notice]]   = seen.update(_ :+ event).as(Milestones.classify(event))
      def turnStarted: UIO[Notice]                     = ZIO.succeed(Milestones.turnStarted)
      def failed(failure: HarnessFailure): UIO[Notice] = ZIO.succeed(Milestones.failed(failure)))

  private def served[R <: Milestones, E](layer: ZLayer[Any, Nothing, R], source: Script = script)(
      use: (Terret, Mcp[Env]) => ZIO[R & Env, E, TestResult]
  ) =
    ZIO.scoped {
      for
        memory <- InMemory.make(source)
        terret <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
        mcp    <- ZIO.fromEither(TerretMcp.mcp(terret, "test")).mapError(_.toString)
        base   <- (mcp.eventsLayer ++ WebhookTransport.unavailable ++ StepUpSupport.present).build
        extra  <- layer.build
        result <- use(terret, mcp).provideEnvironment(base.unionAll(extra))
      yield result
    }

  private def run(terret: Terret): ZIO[Any, WorkspaceError | TerretError, String] =
    runSession(terret).map(_.value)

  private def runSession(terret: Terret): ZIO[Any, WorkspaceError | TerretError, SessionId] =
    for
      root    <- ZIO.fromEither(Workspace.from("/work"))
      session <- terret.open(root, Ceiling(Set(Permission.ReadWorkspace)))
      _       <- terret.run(session.id, Prompt("go")).runDrain
    yield session.id

  private def call[A: JsonEncoder](mcp: Mcp[Env], name: String, args: A, id: Long): ZIO[Env, String, Json.Obj] =
    for
      encoded <- ZIO.fromEither(asObj(args))
      tool    <- ZIO.fromEither(ToolName.from(name)).mapError(_ => name)
      json    <- mcp.handle(Message.stateless(RequestId.Num(id), ClientRequest.CallTool(tool, encoded)).json)
      body    <- ZIO.fromOption(json).orElseFail("no response")
      message <- ZIO.fromEither(Message.decode(body).left.map(_.json.toJson))
      result  <- message match
        case Message.Result(_, found) => ZIO.succeed(found)
        case other                    => ZIO.fail(other.json.toJson)
    yield result

  private def asObj[A: JsonEncoder](value: A): Either[String, Json.Obj] =
    value.toJsonAST.flatMap {
      case obj: Json.Obj => Right(obj)
      case other         => Left(other.toJson)
    }

  private def log(body: Json.Obj): Either[String, Log] =
    structured(body).flatMap(_.as[Log])

  private def failure(body: Json.Obj): Either[String, JobFailure] =
    structured(body).flatMap(_.get("value") match
      case Some(json) => json.as[JobFailure]
      case None       => Left("missing value"))

  private def structured(body: Json.Obj): Either[String, Json.Obj] =
    body.get("structuredContent") match
      case Some(obj: Json.Obj) => Right(obj)
      case _                   => Left(body.toJson)
end ExportCatchUpSpec
