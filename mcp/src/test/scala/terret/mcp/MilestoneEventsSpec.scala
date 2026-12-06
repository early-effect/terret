package terret.mcp

import heddle.mcp.events.{Events, WebhookTransport}
import heddle.mcp.protocol.{ClientRequest, EventName}
import slayer.*
import terret.Terret
import terret.activity.ActivityKind
import terret.config.TerretConfig
import terret.error.TerretError
import terret.event.{CallId, Event, ToolCall, ToolName, TurnOutcome}
import terret.harness.HarnessFailure
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.milestone.{MilestoneGate, MilestoneKind, Milestones, Notice}
import terret.permission.{Ceiling, Permission}
import terret.prompt.Prompt
import terret.session.Session
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.stream.ZStream
import zio.test.*
import zio.{Chunk, Scope, ZIO}

import java.time.Instant

object MilestoneEventsSpec extends ZIOSpecDefault:
  private val when = Instant.parse("2026-11-21T15:04:05Z")

  private val edit = ToolCall(CallId("c1"), ToolName("Edit"), Json.Obj())

  private val sample = MilestoneData("s", MilestoneKind.TurnStarted, "started", None, when.toString)

  def spec = suite("session milestone")(
    test("requestId is optional and stays unset") {
      val json =
        """{"session":"s","kind":"TurnStarted","summary":"started","cursor":null,"at":"2026-11-21T15:04:05Z"}"""
      val decoded = json.fromJson[MilestoneData]
      assertTrue(
        sample.requestId.isEmpty,
        decoded == Right(sample),
        MilestoneData("s", MilestoneKind.TurnStarted, "started", None, when.toString, Some("later")).requestId ==
          Some("later"),
      )
    },
    test("a null session and an empty kind list match every milestone") {
      val decoded = """{"session":null,"kinds":[]}""".fromJson[MilestoneFilter]
      val other   = MilestoneFilter(Some("other"), Chunk(MilestoneKind.Commit))
      assertTrue(
        decoded == Right(MilestoneFilter(None, Chunk.empty)),
        decoded.toOption.exists(filter => MilestoneEvents.accept(filter, sample)),
        !MilestoneEvents.accept(other, sample),
        MilestoneEvents.accept(MilestoneFilter(Some("s"), Chunk.empty), sample),
      )
    },
    test("two turns each publish a start and a finish") {
      val script = Script((_, _) => ZStream(Event.Assistant("hello"), Event.TurnFinished(TurnOutcome.Completed)))
      drive(script, Milestones.live) { (terret, publisher) =>
        for
          _       <- TestClock.setTime(when)
          session <- turn(terret)
          _       <- publisher.settled
          _       <- terret.run(session.id, Prompt("again")).runDrain
          _       <- publisher.settled
          polled  <- poll(MilestoneFilter(None, Chunk.empty), Some("0"))
          found   <- ZIO.fromEither(polled)
        yield assertTrue(
          found.map(row => (row.kind, row.summary)) == Chunk(
            (MilestoneKind.TurnStarted, "started"),
            (MilestoneKind.TurnFinished, "completed"),
            (MilestoneKind.TurnStarted, "started"),
            (MilestoneKind.TurnFinished, "completed"),
          ),
          found.forall(_.session == session.id.value),
        )
      }
    },
    test("the ring carries the test clock and skips streamed updates") {
      val script = Script((_, _) =>
        ZStream(
          Event.Assistant("hello"),
          Event.ToolStarted(edit),
          Event.TurnFinished(TurnOutcome.Completed),
        )
      )
      drive(script, Milestones.live) { (terret, publisher) =>
        for
          _       <- TestClock.setTime(when)
          session <- turn(terret)
          _       <- publisher.settled
          all     <- poll(MilestoneFilter(None, Chunk.empty), Some("0"))
          tools   <- poll(MilestoneFilter(None, Chunk(MilestoneKind.TurnFinished)), Some("0"))
          other   <- poll(MilestoneFilter(Some("missing"), Chunk.empty), Some("0"))
          found   <- ZIO.fromEither(all)
          only    <- ZIO.fromEither(tools)
          missed  <- ZIO.fromEither(other)
        yield assertTrue(
          found.map(row => (row.kind, row.summary, row.cursor, row.at)) == Chunk(
            (MilestoneKind.TurnStarted, "started", None, when.toString),
            (MilestoneKind.TurnFinished, "completed", Some(2), when.toString),
          ),
          found.forall(_.session == session.id.value),
          only.map(_.summary) == Chunk("completed"),
          missed.isEmpty,
        )
      }
    },
    test("the emitter classifies through the milestone service") {
      val script = Script((_, _) => ZStream(Event.Assistant("hello"), Event.TurnFinished(TurnOutcome.Completed)))
      drive(script, stubbed[Milestones]) { (terret, publisher) =>
        for
          _ <- TestClock.setTime(when)
          _ <- stub[Milestones](_.turnStarted)(
            ZIO.succeed(Notice(MilestoneKind.TurnStarted, "started", "turn-started"))
          )
          _ <- stub[Milestones](_.classify(any[Event]))(
            ZIO.succeed(Chunk(Notice(MilestoneKind.Commit, "stubbed", "stub")))
          )
          _ <- stub[Milestones](_.failed(any[HarnessFailure]))((failure: HarnessFailure) =>
            ZIO.succeed(Milestones.failed(failure))
          )
          session <- turn(terret)
          _       <- publisher.settled
          polled  <- poll(MilestoneFilter(None, Chunk.empty), Some("0"))
          found   <- ZIO.fromEither(polled)
        yield assertTrue(
          found.map(row => (row.kind, row.summary)) == Chunk(
            (MilestoneKind.TurnStarted, "started"),
            (MilestoneKind.Commit, "stubbed"),
          ),
          found.forall(_.session == session.id.value),
          found.forall(_.at == when.toString),
        )
      }
    },
    test("finished output publishes a commit, a push, a pull request, and a question") {
      val question = "How should a restart keep webhook subscriptions?"
      val ask      = ToolCall(
        CallId("ask"),
        ToolName("ask_user_question"),
        Json.Obj("questions" -> Json.Arr(Json.Obj("question" -> Json.Str(question)))),
      )
      val commit = ToolCall(
        CallId("commit"),
        ToolName("run_terminal_command"),
        Json.Obj(
          "command"   -> Json.Str("git commit -F target/commit-msg.txt"),
          "exit_code" -> Json.Num(0),
          "output"    -> Json.Str("[histos-0.7.1 7077bce] Pin Histos 0.7.1\n"),
        ),
      )
      val pushed = ToolCall(
        CallId("push"),
        ToolName("run_terminal_command"),
        Json.Obj(
          "command"   -> Json.Str("git push origin main"),
          "exit_code" -> Json.Num(0),
          "output"    -> Json.Str("main -> main\n"),
        ),
      )
      val url = "https://github.com/early-effect/terret/pull/28"
      val pr  = ToolCall(
        CallId("pr"),
        ToolName("run_terminal_command"),
        Json.Obj(
          "command"   -> Json.Str("gh pr merge 28"),
          "exit_code" -> Json.Num(0),
          "output"    -> Json.Str(s"$url\n"),
        ),
      )
      val script = Script((_, _) =>
        ZStream(Event.ToolStarted(ask), Event.ToolUpdated(commit), Event.ToolUpdated(pushed), Event.ToolUpdated(pr))
      )
      drive(script, Milestones.live) { (terret, publisher) =>
        for
          _       <- TestClock.setTime(when)
          session <- turn(terret)
          _       <- publisher.settled
          polled  <- poll(MilestoneFilter(None, Chunk.empty), Some("0"))
          found   <- ZIO.fromEither(polled)
        yield assertTrue(
          found.map(row => (row.kind, row.summary, row.cursor, row.at)) == Chunk(
            (MilestoneKind.TurnStarted, "started", None, when.toString),
            (MilestoneKind.WaitingOnPermission, question, Some(0), when.toString),
            (MilestoneKind.Commit, "[histos-0.7.1 7077bce] Pin Histos 0.7.1", Some(1), when.toString),
            (MilestoneKind.Push, "main -> main", Some(2), when.toString),
            (MilestoneKind.PrState, s"merged $url", Some(3), when.toString),
            (MilestoneKind.TurnFinished, "completed", Some(4), when.toString),
          ),
          found.forall(_.session == session.id.value),
        )
      }
    },
    test("a repeated commit is one milestone, and a token in the output is redacted") {
      val leaked = "ghp_AbcdefghijklmnopQRSTUV123456"
      val line   = s"pin $leaked"
      val commit = ToolCall(
        CallId("commit"),
        ToolName("run_terminal_command"),
        Json.Obj(
          "command"   -> Json.Str("git commit -m pin"),
          "exit_code" -> Json.Num(0),
          "output"    -> Json.Str(s"$line\n"),
        ),
      )
      val script = Script((_, _) => ZStream(Event.ToolUpdated(commit), Event.ToolUpdated(commit)))
      drive(script, Milestones.live) { (terret, publisher) =>
        for
          _        <- TestClock.setTime(when)
          _        <- turn(terret)
          _        <- publisher.settled
          polled   <- poll(MilestoneFilter(None, Chunk.empty), Some("0"))
          activity <- pollActivity(ActivityFilter(None, Chunk.empty), Some("0"))
          found    <- ZIO.fromEither(polled)
          notes    <- ZIO.fromEither(activity)
        yield assertTrue(
          found.map(row => (row.kind, row.summary)) == Chunk(
            (MilestoneKind.TurnStarted, "started"),
            (MilestoneKind.Commit, "pin [redacted]"),
            (MilestoneKind.TurnFinished, "completed"),
          ),
          !found.exists(_.summary.contains("ghp_")),
          notes.collect {
            case note if note.kind == ActivityKind.Output => (note.id, note.parent, note.text, note.at)
          } ==
            Chunk(("0:0", "commit", "pin [redacted]\n", when.toString)),
          !notes.exists(note => note.text.contains("ghp_") || note.name.exists(_.contains("ghp_"))),
        )
      }
    },
  )

  private def drive[R <: Milestones](script: Script, layer: zio.ULayer[R])(
      use: (Terret, MilestoneEvents.Publisher) => ZIO[R & Events.Env, Any, TestResult]
  ) =
    ZIO.scoped {
      for
        gate   <- MilestoneGate.make
        memory <- InMemory.make(script)
        terret <- Terret.make(memory, TerretConfig.closed, Hooks.identity, gate)
        mcp    <- ZIO.fromEither(TerretMcp.mcp(terret, "test")).mapError(identity)
        base   <- (mcp.eventsLayer ++ WebhookTransport.unavailable).build
        extra  <- layer.build
        scope  <- ZIO.environment[Scope]
        result <-
          val body =
            for
              publisher <- MilestoneEvents.attach(gate)
              value     <- use(terret, publisher)
            yield value
          body.provideEnvironment(base.unionAll(extra).unionAll(scope))
      yield result
    }

  private def turn(terret: Terret): ZIO[Any, TerretError, Session] =
    for
      root    <- ZIO.fromEither(Workspace.from("/work")).mapError(TerretError.WorkspaceInvalid(_))
      session <- terret.open(root, Ceiling(Set(Permission.ReadWorkspace)))
      _       <- terret.run(session.id, Prompt("go")).runDrain
      status  <- terret.status(session.id)
    yield status

  private def pollActivity(
      filter: ActivityFilter,
      cursor: Option[String],
  ): ZIO[Events.Env, String, Either[String, Chunk[ActivityData]]] =
    for
      arguments <- ZIO.fromEither(asObj(filter))
      polled    <- ZIO.serviceWithZIO[Events] { events =>
        events.poll(
          None,
          ClientRequest.PollEvents(EventName("session.activity"), arguments, cursor, None, None),
        )
      }
      result <- ZIO.fromEither(polled).mapError(_.toString)
    yield activityOf(result)

  private def poll(
      filter: MilestoneFilter,
      cursor: Option[String],
  ): ZIO[Events.Env, String, Either[String, Chunk[MilestoneData]]] =
    for
      arguments <- ZIO.fromEither(asObj(filter))
      polled    <- ZIO.serviceWithZIO[Events] { events =>
        events.poll(
          None,
          ClientRequest.PollEvents(EventName("session.milestone"), arguments, cursor, None, None),
        )
      }
      result <- ZIO.fromEither(polled).mapError(_.toString)
    yield dataOf(result)

  private def asObj[A: JsonEncoder](value: A): Either[String, Json.Obj] =
    value.toJsonAST.flatMap {
      case obj: Json.Obj => Right(obj)
      case other         => Left(other.toJson)
    }

  private def dataOf(body: Json.Obj): Either[String, Chunk[MilestoneData]] =
    body.get("events") match
      case Some(Json.Arr(rows)) =>
        rows.foldLeft[Either[String, Chunk[MilestoneData]]](Right(Chunk.empty)) { (acc, row) =>
          acc.flatMap { got =>
            row match
              case item: Json.Obj =>
                item.get("data") match
                  case Some(data) => data.as[MilestoneData].map(got :+ _)
                  case None       => Left("missing data")
              case _ => Left("event")
          }
        }
      case _ => Left(body.toJson)

  private def activityOf(body: Json.Obj): Either[String, Chunk[ActivityData]] =
    body.get("events") match
      case Some(Json.Arr(rows)) =>
        rows.foldLeft[Either[String, Chunk[ActivityData]]](Right(Chunk.empty)) { (acc, row) =>
          acc.flatMap { got =>
            row match
              case item: Json.Obj =>
                item.get("data") match
                  case Some(data) => data.as[ActivityData].map(got :+ _)
                  case None       => Left("missing data")
              case _ => Left("event")
          }
        }
      case _ => Left(body.toJson)
end MilestoneEventsSpec
