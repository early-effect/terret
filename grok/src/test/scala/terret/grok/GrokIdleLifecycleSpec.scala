package terret.grok

import terret.event.{Event, TurnOutcome}
import terret.harness.{HarnessFailure, ProtocolFault, RpcRejection, SetupPhase}
import terret.milestone.MilestoneSink
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy, SessionTools}
import terret.prompt.Prompt
import terret.session.{SessionId, SessionRow}
import terret.transcript.Entry
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, Exit, IO, Promise, Queue, Ref, Scope, UIO, ZIO, duration2DurationOps, durationInt}

import java.nio.file.Path

object GrokIdleLifecycleSpec extends ZIOSpecDefault:
  private val idleFor    = 10.seconds
  private val completed  = Event.TurnFinished(TurnOutcome.Completed)
  private val cancelled  = Event.TurnFinished(TurnOutcome.Cancelled)
  private val incomplete = HarnessFailure.Protocol(ProtocolFault.Incomplete)
  private val workspace  = ZIO.fromEither(Workspace.from("/work"))

  lazy val spec = suite("Grok idle lifecycle")(
    test("a silent initialization retires the generation before open fails") {
      ZIO.scoped {
        for
          root    <- workspace
          agent   <- peer(SessionId("silent-init"), initialize = Initialization.Park)
          harness <- makeHarness(List(agent))
          opening <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed).either.forkScoped
          _       <- agent.nextCall("initialize")
          _       <- TestClock.adjust(AcpTurn.setupBudget)
          result  <- opening.join
          closed  <- agent.releases.get
        yield assertTrue(result == Left(timeout(SetupPhase.Handshake)), closed == 1)
      }
    },
    test("silent session creation retires the generation before open fails") {
      ZIO.scoped {
        for
          root    <- workspace
          agent   <- peer(SessionId("silent-new"))
          harness <- makeHarness(List(agent))
          opening <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed).either.forkScoped
          _       <- agent.nextCall("session/new")
          _       <- TestClock.adjust(AcpTurn.setupBudget)
          result  <- opening.join
          closed  <- agent.releases.get
        yield assertTrue(result == Left(timeout(SetupPhase.OpenSession)), closed == 1)
      }
    },
    test("a timed-out load discards its candidate generation and keeps the provider session id") {
      ZIO.scoped {
        for
          root    <- workspace
          first   <- peer(SessionId("silent-load"))
          stalled <- peer(first.session)
          next    <- peer(first.session)
          harness <- makeHarness(List(first, stalled, next))
          id      <- open(harness, root, first)
          _       <- TestClock.adjust(idleFor)
          _       <- first.closed.await
          replay  <- harness.resume(id).runCollect.either.forkScoped
          load    <- stalled.nextRequest("session/load")
          _       <- stalled.text("discard this partial history")
          _       <- TestClock.adjust(AcpTurn.setupBudget)
          failed  <- replay.join
          closed  <- stalled.releases.get
          before  <- harness.page(id, None)
          retry   <- harness.resume(id).runCollect.forkScoped
          again   <- next.nextRequest("session/load")
          _       <- next.text("complete history")
          _       <- next.loaded(again.id)
          events  <- retry.join
        yield assertTrue(
          failed == Left(timeout(SetupPhase.RestoreSession)),
          closed == 1,
          before.events.isEmpty,
          load.params == again.params,
          events == Chunk(Event.Assistant("complete history")),
        )
      }
    },
    test("an untouched stdio generation expires one idle interval after session/new finishes") {
      ZIO.scoped {
        for
          root       <- workspace
          agent      <- peer(SessionId("untouched"))
          harness    <- makeHarness(List(agent))
          opening    <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed).fork
          request    <- agent.nextCall("session/new")
          _          <- TestClock.adjust(idleFor + 1.second)
          handshake  <- agent.releases.get
          _          <- agent.opened(request)
          id         <- opening.join
          history    <- harness.grokHistory(id)
          _          <- TestClock.adjust(9.seconds)
          early      <- agent.releases.get
          _          <- TestClock.adjust(1.second)
          _          <- agent.closed.await
          transcript <- harness.transcript(id)
          retained   <- harness.grokHistory(id)
          _          <- harness.close
          releases   <- agent.releases.get
        yield assertTrue(
          id == agent.session,
          handshake == 0,
          early == 0,
          releases == 1,
          transcript.session == id,
          transcript.events.isEmpty,
          history.nonEmpty,
          retained == history,
        )
      }
    },
    test("an active prompt survives expiry and receives a full new idle interval after journal flush") {
      ZIO.scoped {
        for
          root         <- workspace
          agent        <- peer(SessionId("active"))
          flushing     <- Promise.make[Nothing, Unit]
          flushed      <- Promise.make[Nothing, Unit]
          harness      <- makeHarness(List(agent), holdCompletion(flushing, flushed))
          id           <- open(harness, root, agent)
          _            <- TestClock.adjust(3.seconds)
          turn         <- harness.prompt(id, Prompt("park")).runCollect.fork
          request      <- agent.nextCall("session/prompt")
          _            <- TestClock.adjust(11.seconds)
          whilePrompt  <- agent.releases.get
          _            <- agent.finished(request)
          _            <- flushing.await
          _            <- TestClock.adjust(11.seconds)
          whileJournal <- agent.releases.get
          _            <- flushed.succeed(())
          events       <- turn.join
          _            <- TestClock.adjust(9.seconds)
          early        <- agent.releases.get
          _            <- TestClock.adjust(1.second)
          _            <- agent.closed.await
          transcript   <- harness.transcript(id)
        yield assertTrue(
          whilePrompt == 0,
          whileJournal == 0,
          early == 0,
          events == Chunk(completed),
          transcript.events == events,
        )
      }
    },
    test("a returning prompt waits for expiry cleanup and replay reloads the same id without moving its cursor") {
      ZIO.scoped {
        for
          root      <- workspace
          unloading <- Promise.make[Nothing, Unit]
          allow     <- Promise.make[Nothing, Unit]
          id = SessionId("resumable")
          first   <- peer(id, unloading.succeed(()) *> allow.await)
          second  <- peer(id)
          third   <- peer(id)
          harness <- makeHarness(List(first, second, third))
          _       <- ZIO.addFinalizer(allow.succeed(()))
          _       <- open(harness, root, first)
          _       <- TestClock.adjust(idleFor)
          _       <- unloading.await
          prompt  <- harness.prompt(id, Prompt("after expiry")).runCollect.fork
          _       <- TestClock.adjust(0.seconds)
          waiting <- second.requests.size
          _       <- allow.succeed(())
          load    <- second.nextRequest("session/load")
          _       <- second.loaded(load.id)
          call    <- second.nextCall("session/prompt")
          _       <- second.text("from the turn")
          _       <- second.finished(call)
          events  <- prompt.join
          before  <- harness.page(id, None)
          _       <- TestClock.adjust(idleFor)
          _       <- second.closed.await
          replay  <- harness.resume(id).runCollect.fork
          reload  <- third.nextRequest("session/load")
          _       <- third.text("from the turn")
          _       <- third.loaded(reload.id)
          log     <- replay.join
          after   <- harness.page(id, None)
        yield assertTrue(
          waiting == 0,
          load.id == Json.Num(2),
          call == Json.Num(3),
          load.params == reload.params,
          load.params.toString.contains(id.value),
          log == events,
          log == Chunk(Event.Assistant("from the turn"), completed),
          after == before,
        )
      }
    },
    test("closing the server scope seals admissions while releasing live and in-flight generations") {
      ZIO.scoped {
        for
          root       <- workspace
          closing    <- Promise.make[Nothing, Unit]
          allowClose <- Promise.make[Nothing, Unit]
          left       <- peer(SessionId("first"))
          right      <- peer(SessionId("second"))
          loading    <- peer(SessionId("in-flight"), closing.succeed(()) *> allowClose.await)
          owner      <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
          harness    <- owner.extend(makeHarness(List(left, right, loading)))
          first      <- open(harness, root, left)
          second     <- open(harness, root, right)
          inFlight   <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed).fork
          _          <- loading.nextCall("session/new")
          shut       <- owner.close(Exit.unit).fork
          admissions <- (for
            _        <- closing.await
            waiting  <- shut.poll
            opened   <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed).either
            attached <- harness
              .attach(
                SessionRow(
                  SessionId("too-late"),
                  root,
                  Ceiling.closed,
                  None,
                  SessionTools.Unset,
                  Some(GrokHomeSpec.historyId),
                ),
                PermissionPolicy.Closed,
              )
              .either
            old <- harness.transcript(first).either
          yield assertTrue(
            waiting.isEmpty,
            opened == Left(HarnessFailure.Cancelled),
            attached == Left(HarnessFailure.Cancelled),
            old == Left(HarnessFailure.UnknownSession(first)),
          )).ensuring(allowClose.succeed(()))
          _        <- shut.join
          aborted  <- inFlight.await
          other    <- harness.transcript(second).either
          releases <- ZIO.foreach(List(left, right, loading))(_.releases.get)
        yield admissions && assertTrue(
          aborted.causeOption.exists(cause =>
            cause.isInterruptedOnly || cause.failureOption.contains(HarnessFailure.Cancelled)
          ),
          other == Left(HarnessFailure.UnknownSession(second)),
          releases == List(1, 1, 1),
        )
      }
    },
    test("reattaching during retirement starts with a new journal after the old scope closes") {
      ZIO.scoped {
        for
          root    <- workspace
          closing <- Promise.make[Nothing, Unit]
          release <- Promise.make[Nothing, Unit]
          agent   <- peer(SessionId("retiring"), closing.succeed(()) *> release.await)
          harness <- makeHarness(List(agent))
          id      <- open(harness, root, agent)
          _       <- harness.note(id, Event.Assistant("retired"))
          _       <- ZIO.addFinalizer(release.succeed(()))
          retired <- harness.retire(id).fork
          _       <- closing.await
          row = SessionRow(id, root, Ceiling.closed, None, SessionTools.Unset, Some(GrokHomeSpec.historyId))
          attached <- harness.attach(row, PermissionPolicy.Closed).fork
          _        <- TestClock.adjust(0.seconds)
          waiting  <- attached.poll
          _        <- release.succeed(())
          _        <- retired.join
          _        <- attached.join
          _        <- harness.note(id, Event.Assistant("replacement"))
          page     <- harness.page(id, None)
        yield assertTrue(waiting.isEmpty, page.events.map(_.event) == Chunk(Event.Assistant("replacement")))
      }
    },
    test("a blocked cancellation write is bounded and late updates stay on the discarded generation") {
      ZIO.scoped {
        for
          root         <- workspace
          agent        <- peer(SessionId("cancel-then-prompt"), onCancel = ZIO.never)
          replacement  <- peer(agent.session)
          harness      <- makeHarness(List(agent, replacement))
          id           <- open(harness, root, agent)
          first        <- harness.prompt(id, Prompt("cancel me")).runCollect.fork
          firstCall    <- agent.nextCall("session/prompt")
          _            <- harness.cancel(id)
          notification <- agent.requests.take
          _            <- agent.text("late update")
          _            <- TestClock.adjust(1.second)
          firstEvents  <- first.join
          _            <- agent.closed.await
          second       <- harness.prompt(id, Prompt("keep going")).runCollect.fork
          load         <- replacement.nextCall("session/load")
          _            <- replacement.loaded(load)
          secondCall   <- replacement.nextCall("session/prompt")
          _            <- replacement.finished(secondCall)
          secondEvents <- second.join
          releases     <- agent.releases.get
        yield assertTrue(
          firstCall == Json.Num(3),
          secondCall == Json.Num(3),
          notification == Wire.Note("session/cancel", Json.Obj("sessionId" -> Json.Str(id.value))),
          firstEvents == Chunk(cancelled),
          secondEvents == Chunk(completed),
          releases == 1,
        )
      }
    },
    test("a prompt cancelled while queued behind a replay never reaches the pipe") {
      ZIO.scoped {
        for
          root    <- workspace
          agent   <- peer(SessionId("queued"))
          harness <- makeHarness(List(agent))
          id      <- open(harness, root, agent)
          replay  <- harness.resume(id).runCollect.fork
          load    <- agent.nextCall("session/load")
          queued  <- harness.prompt(id, Prompt("do not send")).runCollect.fork
          _       <- TestClock.adjust(0.seconds)
          _       <- harness.cancel(id)
          _       <- agent.loaded(load)
          _       <- replay.join
          events  <- queued.join
          sent    <- agent.requests.size
        yield assertTrue(events == Chunk(cancelled), sent == 0)
      }
    },
    test("a rejected replay publishes no prefix and a retry can recover the whole history") {
      ZIO.scoped {
        for
          root    <- workspace
          agent   <- peer(SessionId("rejected-replay"))
          next    <- peer(agent.session)
          harness <- makeHarness(List(agent, next))
          id      <- open(harness, root, agent)
          replay  <- harness.resume(id).runCollect.either.fork
          load    <- agent.nextCall("session/load")
          _       <- agent.text("partial")
          _       <- agent.replies.offer(Some(Wire.fail(load, -32000, "cannot load")))
          failed  <- replay.join
          empty   <- harness.page(id, None)
          retry   <- harness.resume(id).runCollect.fork
          reload  <- next.nextCall("session/load")
          _       <- next.text("full history")
          _       <- next.loaded(reload)
          events  <- retry.join
        yield assertTrue(
          failed == Left(
            HarnessFailure.Protocol(ProtocolFault.Rejected(RpcRejection.bounded(-32000, "cannot load", None)))
          ),
          empty.events.isEmpty,
          empty.cursor.isEmpty,
          events == Chunk(Event.Assistant("full history")),
        )
      }
    },
  ) @@ TestAspect.timeout(20.seconds)

  private def open(harness: GrokHarness, root: Workspace, agent: Peer): IO[HarnessFailure, SessionId] =
    for
      pending <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed).fork
      request <- agent.nextCall("session/new")
      _       <- agent.opened(request)
      id      <- pending.join
    yield id

  private def makeHarness(agents: List[Peer], milestones: MilestoneSink = MilestoneSink.discard) =
    for
      timeout <- ZIO.fromEither(GrokIdleTimeout.from(idleFor))
      pending <- Ref.make(agents)
      acp = new AcpOpen:
        def open(
            workspace: Workspace,
            policy: PermissionPolicy,
            ceiling: Ceiling,
            mcp: McpPolicy,
            network: NetworkPolicy,
            model: Option[ModelKey],
            home: Option[GrokHome.Prepared],
        ): ZIO[Scope, HarnessFailure, RpcPipe] =
          ZIO.acquireRelease(
            pending
              .modify {
                case next :: rest => (Some(next), rest)
                case Nil          => (None, Nil)
              }
              .someOrFail(incomplete)
          )(_.release)
      harness <- GrokHarness.make(
        GrokConfig.stdio.withIdleTimeout(timeout),
        unusedSpawner,
        acp,
        milestones = milestones,
        sandbox = ShellSandbox.missing,
        homes = GrokHomeSpec.stub,
      )
    yield harness

  private val unusedSpawner: Spawner = new:
    def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path) =
      ZIO.fail(SpawnError.Launch(LaunchError.StartFailed))

  private def holdCompletion(entered: Promise[Nothing, Unit], release: Promise[Nothing, Unit]): MilestoneSink = new:
    def started(id: SessionId, cursor: Option[Long], epoch: Long): UIO[Unit] = ZIO.unit
    def appended(id: SessionId, entry: Entry): UIO[Unit]                     =
      (entered.succeed(()) *> release.await).when(entry.event == completed).unit
    def failed(id: SessionId, failure: HarnessFailure, cursor: Option[Long], epoch: Long): UIO[Unit] = ZIO.unit

  private def timeout(phase: SetupPhase): HarnessFailure = HarnessFailure.Protocol(ProtocolFault.TimedOut(phase))

  private enum Initialization:
    case Reply, Park

  private final case class Peer(
      session: SessionId,
      requests: Queue[Wire],
      replies: Queue[Option[Json]],
      releases: Ref[Int],
      closed: Promise[Nothing, Unit],
      beforeClose: UIO[Unit],
      onCancel: UIO[Unit],
      initialize: Initialization,
  ) extends RpcPipe:
    def read: IO[HarnessFailure, Option[Json]] = replies.take

    def write(json: Json): IO[HarnessFailure, Unit] =
      ZIO.fromEither(Wire.parse(json)).mapError(HarnessFailure.Protocol(_)).flatMap {
        case Wire.Call(id, "initialize", _) if initialize == Initialization.Reply =>
          reply(id, Json.Obj("protocolVersion" -> Json.Num(1)))
        case note @ Wire.Note("session/cancel", _) => requests.offer(note) *> onCancel
        case request                               => requests.offer(request).unit
      }

    def close: UIO[Unit] = replies.offer(None).unit

    def release: UIO[Unit] = beforeClose *> close *> releases.update(_ + 1) *> closed.succeed(()).unit

    def nextRequest(method: String): IO[HarnessFailure, Wire.Call] =
      requests.take.flatMap {
        case call @ Wire.Call(_, `method`, _) => ZIO.succeed(call)
        case _                                => ZIO.fail(incomplete)
      }

    def nextCall(method: String): IO[HarnessFailure, Json] = nextRequest(method).map(_.id)

    def loaded(id: Json): UIO[Unit] = reply(id, Json.Obj())

    def text(value: String): UIO[Unit] = replies
      .offer(
        Some(
          Wire.notify(
            "session/update",
            Json.Obj(
              "sessionId" -> Json.Str(session.value),
              "update"    -> Json.Obj(
                "sessionUpdate" -> Json.Str("agent_message_chunk"),
                "content"       -> Json.Obj("type" -> Json.Str("text"), "text" -> Json.Str(value)),
              ),
            ),
          )
        )
      )
      .unit

    def opened(id: Json): UIO[Unit] = reply(id, Json.Obj("sessionId" -> Json.Str(session.value)))

    def finished(id: Json): UIO[Unit] = reply(id, Json.Obj("stopReason" -> Json.Str("end_turn")))

    private def reply(id: Json, body: Json): UIO[Unit] = replies.offer(Some(Wire.ok(id, body))).unit
  end Peer

  private def peer(
      session: SessionId,
      beforeClose: UIO[Unit] = ZIO.unit,
      onCancel: UIO[Unit] = ZIO.unit,
      initialize: Initialization = Initialization.Reply,
  ): UIO[Peer] =
    for
      requests <- Queue.unbounded[Wire]
      replies  <- Queue.unbounded[Option[Json]]
      releases <- Ref.make(0)
      closed   <- Promise.make[Nothing, Unit]
    yield Peer(session, requests, replies, releases, closed, beforeClose, onCancel, initialize)
end GrokIdleLifecycleSpec
