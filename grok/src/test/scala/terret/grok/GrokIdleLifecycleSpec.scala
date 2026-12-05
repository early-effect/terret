package terret.grok

import terret.error.TerretError
import terret.event.{Event, TurnOutcome}
import terret.grok.AdapterFixture.{adapter, collect, local, prepare, provider, publicId, server}
import terret.harness.{HarnessFailure, HydrationMode, ProtocolFault, RpcRejection, SetupPhase}
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy}
import terret.prompt.Prompt
import terret.transcript.JournalBound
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
  private val stage      = HydrationMode.Stage(JournalBound.default)
  private val remoteId   = "grok-remote"

  private val tests = suite("Grok idle lifecycle")(
    timeoutOpen(SetupPhase.Handshake, "initialize"),
    timeoutOpen(SetupPhase.OpenSession, "session/new"),
    test("timed-out replay releases its candidate and the next load stages only complete history") {
      ZIO.scoped {
        for
          first   <- peer
          stalled <- peer
          next    <- peer
          harness <- makeHarness(List(first, stalled, next))
          session <- open(harness, first)
          _       <- TestClock.adjust(idleFor)
          _       <- first.closed.await
          replay  <- session.hydrate(stage).either.forkScoped
          load    <- stalled.nextRequest("session/load")
          _       <- stalled.text("discard this history")
          _       <- TestClock.adjust(AcpTurn.setupBudget)
          failed  <- replay.join
          closed  <- stalled.releases.get
          bound   <- ZIO.fromEither(JournalBound.from(1))
          retry   <- session.hydrate(HydrationMode.Stage(bound)).forkScoped
          again   <- next.nextRequest("session/load")
          _       <- next.text("truncated history")
          _       <- next.thought("complete history")
          _       <- next.loaded(again.id)
          events  <- retry.join
        yield assertTrue(
          failed == Left(timeout(SetupPhase.RestoreSession)),
          closed == 1,
          load.params == again.params,
          events == Chunk(Event.Thought("complete history")),
        )
      }
    },
    test("an untouched generation expires one idle interval after session/new and retains its continuation") {
      ZIO.scoped {
        for
          root      <- workspace
          first     <- peer
          harness   <- makeHarness(List(first))
          opening   <- harness.open(publicId, local(root)).forkScoped
          call      <- first.nextRequest("session/new")
          _         <- TestClock.adjust(idleFor + 1.second)
          handshake <- first.releases.get
          _         <- first.opened(call.id)
          session   <- opening.join
          before    <- provider(session, GrokConfig.stdio)
          _         <- TestClock.adjust(9.seconds)
          early     <- first.releases.get
          _         <- TestClock.adjust(1.second)
          _         <- first.closed.await
          after     <- provider(session, GrokConfig.stdio)
          releases  <- first.releases.get
        yield assertTrue(
          handshake == 0,
          early == 0,
          releases == 1,
          before == after,
          before.session.value == remoteId,
          before.session.value != publicId.value,
          before.history.nonEmpty,
        )
      }
    },
    test("an active prompt survives expiry and receives a new interval after output flush") {
      ZIO.scoped {
        for
          first    <- peer
          harness  <- makeHarness(List(first))
          session  <- open(harness, first)
          flushing <- Promise.make[Nothing, Unit]
          flushed  <- Promise.make[Nothing, Unit]
          _        <- ZIO.addFinalizer(flushed.succeed(()))
          prepared <- prepare(session, Prompt("park"), observe = _ => flushing.succeed(()) *> flushed.await)
          _        <- TestClock.adjust(3.seconds)
          turn     <- adapter(prepared.collect).forkScoped
          request  <- first.nextRequest("session/prompt")
          _        <- TestClock.adjust(11.seconds)
          during   <- first.releases.get
          _        <- first.text("pending output")
          _        <- first.finished(request.id)
          _        <- flushing.await
          _        <- TestClock.adjust(11.seconds)
          flush    <- first.releases.get
          _        <- flushed.succeed(())
          events   <- turn.join
          _        <- TestClock.adjust(9.seconds)
          early    <- first.releases.get
          _        <- TestClock.adjust(1.second)
          _        <- first.closed.await
        yield assertTrue(
          during == 0,
          flush == 0,
          early == 0,
          events == Chunk(Event.Assistant("pending output"), completed),
        )
      }
    },
    test(
      "warm continuation keeps the generation and expired continuation waits for cleanup then loads the same remote ID"
    ) {
      ZIO.scoped {
        for
          entered <- Promise.make[Nothing, Unit]
          release <- Promise.make[Nothing, Unit]
          first   <- makePeer(beforeClose = entered.succeed(()) *> release.await)
          second  <- peer
          harness <- makeHarness(List(first, second))
          _       <- ZIO.addFinalizer(release.succeed(()))
          session <- open(harness, first)
          one     <- collect(session, Prompt("start")).forkScoped
          prompt  <- first.nextRequest("session/prompt")
          _       <- first.finished(prompt.id)
          _       <- one.join
          two     <- collect(session, Prompt("warm")).forkScoped
          warm    <- first.nextRequest("session/prompt")
          _       <- first.finished(warm.id)
          _       <- two.join
          _       <- TestClock.adjust(idleFor)
          _       <- entered.await
          cold    <- collect(session, Prompt("cold")).forkScoped
          _       <- TestClock.adjust(0.seconds)
          waiting <- second.requests.size
          _       <- release.succeed(())
          load    <- second.nextRequest("session/load")
          _       <- second.text("discard old replay")
          _       <- second.loaded(load.id)
          fresh   <- second.nextRequest("session/prompt")
          _       <- second.text("fresh response")
          _       <- second.finished(fresh.id)
          result  <- cold.join
        yield assertTrue(
          waiting == 0,
          prompt.id == Json.Num(3),
          warm.id == Json.Num(4),
          fresh.id == Json.Num(3),
          load.params.toString.contains(remoteId),
          !load.params.toString.contains(publicId.value),
          result == Chunk(Event.Assistant("fresh response"), completed),
        )
      }
    },
    test("a warm prompt can reject without retry; the next action attempts one load of the same session") {
      ZIO.scoped {
        val reason           = RpcRejection.bounded(-32603, "Path not found")
        val rejection        = HarnessFailure.Protocol(ProtocolFault.Rejected(reason))
        val restoreRejection = HarnessFailure.Protocol(ProtocolFault.RestoreRejected(reason))
        for
          first    <- peer
          next     <- peer
          harness  <- makeHarness(List(first, next))
          session  <- open(harness, first)
          initial  <- collect(session, Prompt("complete")).forkScoped
          started  <- first.nextRequest("session/prompt")
          _        <- first.finished(started.id)
          _        <- initial.join
          warm     <- collect(session, Prompt("warm")).forkScoped
          rejected <- first.nextRequest("session/prompt")
          _        <- first.replies.offer(Some(Wire.fail(rejected.id, -32603, "Path not found")))
          outcome  <- warm.join
          prior    <- first.requests.size
          unopened <- next.requests.size
          restore  <- collect(session, Prompt("explicit retry")).either.forkScoped
          load     <- next.nextRequest("session/load")
          _        <- next.replies.offer(Some(Wire.fail(load.id, -32603, "Path not found")))
          failed   <- restore.join
          pending  <- next.requests.size
          retired  <- next.releases.get
        yield assertTrue(
          outcome == Chunk(Event.TurnFinished(TurnOutcome.Failed(rejection))),
          failed == Left(restoreRejection),
          prior == 0,
          unopened == 0,
          pending == 0,
          retired == 1,
          load.params.toString.contains(remoteId),
        )
      }
    },
    test("closing Terret waits for admitted and in-flight sessions, then rejects new admissions") {
      ZIO.scoped {
        for
          root    <- workspace
          entered <- Promise.make[Nothing, Unit]
          release <- Promise.make[Nothing, Unit]
          first   <- peer
          loading <- makePeer(beforeClose = entered.succeed(()) *> release.await)
          harness <- makeHarness(List(first, loading))
          service <- server(harness)
          opening <- service.open(root).forkScoped
          call    <- first.nextRequest("session/new")
          _       <- first.opened(call.id)
          _       <- opening.join
          pending <- service.open(root).forkScoped
          _       <- loading.nextRequest("session/new")
          _       <- ZIO.addFinalizer(release.succeed(()))
          closing <- service.shutdown.forkScoped
          _       <- entered.await
          waiting <- closing.poll
          refused <- service.open(root).either.ensuring(release.succeed(()))
          _       <- closing.join
          aborted <- pending.await
          counts  <- ZIO.foreach(List(first, loading))(_.releases.get)
        yield assertTrue(
          waiting.isEmpty,
          refused == Left(TerretError.Closed),
          aborted.isInterrupted,
          counts == List(1, 1),
        )
      }
    },
    test("stop before run leaves its warm generation available and sends no stale prompt") {
      ZIO.scoped {
        for
          first    <- peer
          harness  <- makeHarness(List(first))
          session  <- open(harness, first)
          prepared <- prepare(session, Prompt("stale"))
          _        <- prepared.turn.stop
          result   <- prepared.collect
          pending  <- first.requests.size
          next     <- collect(session, Prompt("successor")).forkScoped
          call     <- first.nextRequest("session/prompt")
          _        <- first.finished(call.id)
          events   <- next.join
        yield assertTrue(
          result == Chunk(cancelled),
          pending == 0,
          call.id == Json.Num(3),
          call.params.toString.contains("successor"),
          events == Chunk(completed),
        )
      }
    },
    test("cancel bounds a blocked write, discards late output, and the successor reloads") {
      ZIO.scoped {
        for
          first    <- makePeer(onCancel = ZIO.never)
          next     <- peer
          harness  <- makeHarness(List(first, next))
          session  <- open(harness, first)
          prepared <- prepare(session, Prompt("cancel me"))
          running  <- prepared.collect.forkScoped
          _        <- first.nextRequest("session/prompt")
          _        <- prepared.turn.stop
          signal   <- first.requests.take
          _        <- first.text("late update")
          _        <- TestClock.adjust(1.second)
          ended    <- running.join
          _        <- first.closed.await
          retry    <- collect(session, Prompt("keep going")).forkScoped
          load     <- next.nextRequest("session/load")
          _        <- next.loaded(load.id)
          prompt   <- next.nextRequest("session/prompt")
          _        <- next.finished(prompt.id)
          resumed  <- retry.join
          releases <- first.releases.get
        yield assertTrue(
          signal == Wire.Note("session/cancel", Json.Obj("sessionId" -> Json.Str(remoteId))),
          ended == Chunk(cancelled),
          resumed == Chunk(completed),
          releases == 1,
        )
      }
    },
    test("a rejected replay leaves Terret's cursor empty and a retry recovers the whole history") {
      ZIO.scoped {
        for
          root    <- workspace
          first   <- peer
          next    <- peer
          harness <- makeHarness(List(first, next))
          service <- server(harness)
          opening <- service.open(root).forkScoped
          call    <- first.nextRequest("session/new")
          _       <- first.opened(call.id)
          session <- opening.join
          replay  <- service.resume(session.id).runCollect.either.forkScoped
          load    <- first.nextRequest("session/load")
          _       <- first.text("partial")
          _       <- first.replies.offer(Some(Wire.fail(load.id, -32000, "cannot load")))
          failed  <- replay.join
          empty   <- service.page(session.id, None)
          retry   <- service.resume(session.id).runCollect.forkScoped
          reload  <- next.nextRequest("session/load")
          _       <- next.text("full history")
          _       <- next.loaded(reload.id)
          result  <- retry.join
        yield assertTrue(
          failed == Left(
            TerretError.Harness(
              HarnessFailure.Protocol(ProtocolFault.RestoreRejected(RpcRejection.bounded(-32000, "cannot load")))
            )
          ),
          empty.events.isEmpty,
          empty.cursor.isEmpty,
          result == Chunk(Event.Assistant("full history")),
        )
      }
    },
  )

  def spec = tests @@ TestAspect.timeout(20.seconds)

  private def timeoutOpen(phase: SetupPhase, method: String) = test(s"silent $method retires before admission fails") {
    ZIO.scoped {
      for
        root    <- workspace
        first   <- makePeer(autoInitialize = phase != SetupPhase.Handshake)
        harness <- makeHarness(List(first))
        opening <- harness.open(publicId, local(root)).either.forkScoped
        _       <- first.nextRequest(method)
        _       <- TestClock.adjust(AcpTurn.setupBudget)
        result  <- opening.join
        closed  <- first.releases.get
      yield assertTrue(result == Left(timeout(phase)), closed == 1)
    }
  }

  private def open(
      harness: GrokHarness,
      agent: Peer,
  ): ZIO[Scope, HarnessFailure | terret.workspace.WorkspaceError, harness.Session] =
    for
      root    <- workspace
      pending <- harness.open(publicId, local(root)).forkScoped
      request <- agent.nextRequest("session/new")
      _       <- agent.opened(request.id)
      session <- pending.join
    yield session

  private def makeHarness(agents: List[Peer]) =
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
        sandbox = ShellSandbox.missing,
        homes = GrokHomeSpec.stub,
      )
    yield harness

  private val unusedSpawner: Spawner = new:
    def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path) =
      ZIO.fail(SpawnError.Launch(LaunchError.StartFailed))

  private def timeout(phase: SetupPhase): HarnessFailure = HarnessFailure.Protocol(ProtocolFault.TimedOut(phase))

  private final case class Peer(
      requests: Queue[Wire],
      replies: Queue[Option[Json]],
      releases: Ref[Int],
      closed: Promise[Nothing, Unit],
      beforeClose: UIO[Unit],
      onCancel: UIO[Unit],
      autoInitialize: Boolean,
  ) extends RpcPipe:
    def read: IO[HarnessFailure, Option[Json]]      = replies.take
    def write(json: Json): IO[HarnessFailure, Unit] =
      ZIO.fromEither(Wire.parse(json)).mapError(HarnessFailure.Protocol(_)).flatMap {
        case Wire.Call(id, "initialize", _) if autoInitialize => reply(id, Json.Obj("protocolVersion" -> Json.Num(1)))
        case note @ Wire.Note("session/cancel", _)            => requests.offer(note) *> onCancel
        case request                                          => requests.offer(request).unit
      }
    def close: UIO[Unit]   = replies.offer(None).unit
    def release: UIO[Unit] = beforeClose *> close *> releases.update(_ + 1) *> closed.succeed(()).unit
    def nextRequest(method: String): IO[HarnessFailure, Wire.Call] = requests.take.flatMap {
      case call @ Wire.Call(_, `method`, _) => ZIO.succeed(call)
      case _                                => ZIO.fail(incomplete)
    }
    def loaded(id: Json): UIO[Unit]                            = reply(id, Json.Obj())
    def text(value: String): UIO[Unit]                         = update("agent_message_chunk", value)
    def thought(value: String): UIO[Unit]                      = update("agent_thought_chunk", value)
    private def update(kind: String, value: String): UIO[Unit] =
      replies
        .offer(
          Some(
            Wire.notify(
              "session/update",
              Json.Obj(
                "sessionId" -> Json.Str(remoteId),
                "update"    -> Json.Obj(
                  "sessionUpdate" -> Json.Str(kind),
                  "content"       -> Json.Obj("type" -> Json.Str("text"), "text" -> Json.Str(value)),
                ),
              ),
            )
          )
        )
        .unit
    def opened(id: Json): UIO[Unit]                    = reply(id, Json.Obj("sessionId" -> Json.Str(remoteId)))
    def finished(id: Json): UIO[Unit]                  = reply(id, Json.Obj("stopReason" -> Json.Str("end_turn")))
    private def reply(id: Json, body: Json): UIO[Unit] = replies.offer(Some(Wire.ok(id, body))).unit

  private def peer: UIO[Peer] = makePeer()

  private def makePeer(
      beforeClose: UIO[Unit] = ZIO.unit,
      onCancel: UIO[Unit] = ZIO.unit,
      autoInitialize: Boolean = true,
  ): UIO[Peer] =
    for
      requests <- Queue.unbounded[Wire]
      replies  <- Queue.unbounded[Option[Json]]
      releases <- Ref.make(0)
      closed   <- Promise.make[Nothing, Unit]
    yield Peer(requests, replies, releases, closed, beforeClose, onCancel, autoInitialize)
end GrokIdleLifecycleSpec
