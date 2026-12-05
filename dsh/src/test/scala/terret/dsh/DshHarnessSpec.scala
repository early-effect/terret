package terret.dsh

import terret.event.{CallId, Event, ToolCall, ToolName}
import terret.harness.{
  ContinuationRef,
  HarnessFailure,
  HarnessFeature,
  HarnessOutcome,
  HarnessSession,
  HydrationMode,
  ProtocolFault,
  SavedContinuation,
  SessionRequest,
  TurnFailure,
  TurnOutput,
}
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy, SessionTools, ToolGrant}
import terret.prompt.Prompt
import terret.session.{CheckpointReceipt, SessionId, SessionIndexError, TurnRef}
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, Exit, IO, Ref, Scope, UIO, ZIO, durationInt}

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, InputStream, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.CountDownLatch

object DshHarnessSpec extends ZIOSpecDefault:
  private val id         = SessionId("public-dsh")
  private val first      = TurnRef(id, 1)
  private val second     = TurnRef(id, 2)
  private val malformed  = HarnessFailure.Protocol(ProtocolFault.Malformed)
  private val incomplete = HarnessFailure.Protocol(ProtocolFault.Incomplete)

  private val completed =
    """{"type":"session","sessionId":"session-1","cwd":"/work"}
      |{"type":"status","phase":"turn_start","turn":1}
      |{"type":"thinking","text":"thinking"}
      |{"type":"text","text":"h"}
      |{"type":"text","text":"i"}
      |{"type":"tool_call","callId":"call_1","tool":"read_file","input":{"path":"a"}}
      |{"type":"tool_result","callId":"call_1","status":"error","result":"missing"}
      |{"type":"tool_result","callId":"missing","status":"completed","result":"nope"}
      |{"type":"made_up"}
      |{"type":"status","phase":"turn_end","turn":1,"reason":{"kind":"aborted","reason":{"kind":"user"}}}
      |{"type":"status","phase":"turn_end","turn":2,"reason":{"kind":"completed"}}
      |{"type":"final","text":"hi"}
      |""".stripMargin

  private val resumed =
    """{"type":"session","sessionId":"session-1","cwd":"/work"}
      |{"type":"text","text":"next"}
      |{"type":"status","phase":"turn_end","turn":3,"reason":{"kind":"completed"}}
      |{"type":"final","text":"next"}
      |""".stripMargin

  private val turnEnd = """{"type":"status","phase":"turn_end","turn":1,"reason":{"kind":"completed"}}"""
  private val call    = ToolCall(CallId("call_1"), ToolName("read_file"), Json.Obj("path" -> Json.Str("a")))
  private val updated = call.copy(input = Json.Obj("status" -> Json.Str("error"), "result" -> Json.Str("missing")))

  def spec =
    val blocking = suite("blocking readers")(cleanup) @@ TestAspect.withLiveClock
    suite("Dsh harness")(
      test("keeps the remote id private and reuses it for the next turn") {
        fixture(Chunk((completed, 1), (resumed, 1))) { (request, harness, calls) =>
          for
            session <- harness.open(id, request)
            output  <- Output.make
            done    <- run(session, first, Prompt("hello"), output)
            next    <- Output.make
            again   <- run(session, second, Prompt("again"), next)
            events  <- output.events.get
            raised  <- next.events.get
            saves   <- output.checkpoints.get.zipWith(next.checkpoints.get)(_ + _)
            spawned <- calls.get
          yield assertTrue(
            session.model.isEmpty,
            session.continuation == SavedContinuation.ProcessLocal,
            saves == 0,
            done == HarnessOutcome.Completed,
            events == Chunk(
              Event.Thought("thinking"),
              Event.Assistant("hi"),
              Event.ToolStarted(call),
              Event.ToolUpdated(updated),
            ),
            again == HarnessOutcome.Completed,
            raised == Chunk(Event.Assistant("next")),
            spawned == Chunk(
              SpawnCall(Chunk("dsh", "--profile", "headless", "--json", "hello"), request.workspace),
              SpawnCall(
                Chunk("dsh", "--profile", "headless", "--json", "--session-id", "session-1", "again"),
                request.workspace,
              ),
            ),
          )
        }
      },
      test("refuses a restricted policy, a restricted ceiling, a model pin, and explicit grants before spawn") {
        fixture(Chunk.empty) { (request, harness, calls) =>
          val attempts = List(
            request.copy(policy = PermissionPolicy.Closed) -> HarnessFeature.RestrictedExecution,
            request.copy(ceiling = Ceiling.closed)         -> HarnessFeature.RestrictedExecution,
            request.copy(model = Some(ModelKey("pinned"))) -> HarnessFeature.ModelSelection,
            request.copy(tools = SessionTools.refused)     -> HarnessFeature.ToolSelection,
            request.copy(tools =
              SessionTools.Chosen(Chunk(ToolGrant("test-server", None)))
            ) -> HarnessFeature.ToolSelection,
          )
          for
            refused <- ZIO.foreach(attempts) { (requested, feature) =>
              harness.open(id, requested).either.map(_ == Left(HarnessFailure.Unsupported(feature)))
            }
            spawned <- calls.get
          yield assertTrue(refused.forall(identity), spawned.isEmpty)
        }
      },
      test("refuses durable attachment and provider history replay without spawning") {
        fixture(Chunk.empty) { (request, harness, calls) =>
          for
            session <- harness.open(id, request)
            ref     <- ZIO.fromEither(ContinuationRef.from(harness.key, 1, "session-1"))
            attach  <- harness.attach(id, request, ref).either
            replay  <- session.hydrate(HydrationMode.Discard).either
            spawned <- calls.get
          yield assertTrue(
            attach == Left(HarnessFailure.Unsupported(HarnessFeature.Continuation)),
            replay == Left(HarnessFailure.Unsupported(HarnessFeature.HistoryReplay)),
            spawned.isEmpty,
          )
        }
      },
      test("a turn_end at EOF decides the turn even with a nonzero exit") {
        checkOutcome(turnEnd, 1, HarnessOutcome.Completed)
      },
      test("an error event fails the turn without a final line or exit code") {
        checkOutcome("""{"type":"error","message":"boom"}""", 1, HarnessOutcome.Failed(incomplete))
      },
      test("an aborted turn is cancelled") {
        val body =
          """{"type":"status","phase":"turn_end","turn":1,"reason":{"kind":"aborted","reason":{"kind":"user"}}}
            |{"type":"final","text":""}
            |""".stripMargin
        checkOutcome(body, 1, HarnessOutcome.Cancelled)
      },
      test("emits partial output before reporting a nonzero exit with no terminal frame") {
        fixture(Chunk(("""{"type":"text","text":"partial"}""", 3))) { (request, harness, _) =>
          for
            session <- harness.open(id, request)
            output  <- Output.make
            failure <- run(session, first, Prompt("hello"), output).either
            events  <- output.events.get
          yield assertTrue(
            events == Chunk(Event.Assistant("partial")),
            failure == Left(TurnFailure.Adapter(HarnessFailure.Exited(3))),
          )
        }
      },
      test("reports incomplete on exit zero without a terminal frame") {
        checkFailure("", 0, incomplete)
      },
      test("a non-json line is malformed") {
        checkFailure("not-json", 0, malformed)
      },
      test("a different reported id on a warm turn is malformed and preserves the original id") {
        val different = """{"type":"session","sessionId":"session-2","cwd":"/work"}"""
        fixture(Chunk((completed, 0), (different, 0), (resumed, 0))) { (request, harness, calls) =>
          for
            session <- harness.open(id, request)
            output  <- Output.make
            _       <- run(session, first, Prompt("hello"), output)
            failed  <- run(session, second, Prompt("again"), output).either
            next    <- run(session, TurnRef(id, 3), Prompt("next"), output)
            spawned <- calls.get
          yield assertTrue(
            failed == Left(TurnFailure.Adapter(malformed)),
            next == HarnessOutcome.Completed,
            spawned.drop(1).map(_.argv) == Chunk(
              Launch.argv(DshConfig.headless, Prompt("again"), Some("session-1")).rendered,
              Launch.argv(DshConfig.headless, Prompt("next"), Some("session-1")).rendered,
            ),
          )
        }
      },
      test("a prompt of one dash is rejected during preparation before spawn") {
        fixture(Chunk.empty) { (request, harness, calls) =>
          for
            session <- harness.open(id, request)
            output  <- Output.make
            failed  <- session.prepare(first, Prompt("-"), output).either
            spawned <- calls.get
          yield assertTrue(failed == Left(malformed), spawned.isEmpty)
        }
      },
      test("a warm turn still omits --session-id if the previous turn never named one") {
        fixture(Chunk((turnEnd, 0), (turnEnd, 0))) { (request, harness, calls) =>
          for
            session <- harness.open(id, request)
            output  <- Output.make
            _       <- run(session, first, Prompt("hello"), output)
            again   <- run(session, second, Prompt("again"), output)
            spawned <- calls.get
          yield assertTrue(
            again == HarnessOutcome.Completed,
            spawned.lift(1).exists(_.argv == Chunk("dsh", "--profile", "headless", "--json", "again")),
          )
        }
      },
      test("stopping a prepared turn before run cancels only that turn without spawning it") {
        fixture(Chunk((resumed, 0))) { (request, harness, calls) =>
          for
            session <- harness.open(id, request)
            output  <- Output.make
            turn    <- session.prepare(first, Prompt("stale"), output)
            _       <- turn.stop
            result  <- turn.run
            next    <- session.prepare(second, Prompt("current"), output)
            _       <- turn.stop
            current <- next.run
            spawned <- calls.get
          yield assertTrue(
            result == HarnessOutcome.Cancelled,
            current == HarnessOutcome.Completed,
            spawned.map(_.argv) == Chunk(Chunk("dsh", "--profile", "headless", "--json", "current")),
          )
        }
      },
      test("closing the session interrupts a prepared turn that outlives its session scope") {
        fixture(Chunk.empty) { (request, harness, calls) =>
          for
            lifetime <- ZIO.scopeWith(_.fork)
            session  <- lifetime.extend(harness.open(id, request))
            output   <- Output.make
            turn     <- session.prepare(first, Prompt("stale"), output)
            _        <- lifetime.close(Exit.unit)
            result   <- turn.run.exit
            spawned  <- calls.get
          yield assertTrue(result.isInterrupted, spawned.isEmpty)
        }
      },
      blocking,
    )

  private val cleanup =
    test("stop releases both parked readers, joins them, and keeps the learned id for the next turn") {
      ZIO.scoped {
        for
          root  <- ZIO.fromEither(Workspace.from("/work"))
          calls <- Ref.make(Chunk.empty[SpawnCall])
          exits <- Ref.make(0)
          stdout = Parked(
            """{"type":"session","sessionId":"session-1","cwd":"/work"}""" + "\n" +
              """{"type":"text","text":"partial"}""" + "\n"
          )
          stderr  = Parked("")
          child   = spawned(stdout, stderr, 1)
          spawner = new Spawner:
            def spawn(command: String, args: Chunk[String], cwd: Workspace): ZIO[Scope, HarnessFailure, Spawned] =
              calls.modify(previous => (previous.isEmpty, previous :+ SpawnCall(command +: args, cwd))).flatMap {
                case true =>
                  ZIO.acquireRelease(ZIO.succeed(child))(_ => exits.update(_ + 1) *> stdout.release *> stderr.release)
                case false => ZIO.succeed(scripted(resumed, 0))
              }
          harness = DshHarness.make(DshConfig.headless, spawner)
          session                    <- harness.open(id, trusted(root))
          output                     <- Output.make
          (parked, stopped, drained) <- ZIO.scoped {
            for
              turn    <- session.prepare(first, Prompt("parked"), output)
              fiber   <- turn.run.forkScoped
              parked  <- stdout.parked.zipPar(stderr.parked).timeout(5.seconds)
              _       <- turn.stop
              stopped <- fiber.join.timeout(5.seconds).ensuring(stdout.release *> stderr.release)
              drained <- stdout.finished.zipWith(stderr.finished)(_ && _)
            yield (parked.isDefined, stopped, drained)
          }
          events  <- output.events.get
          next    <- run(session, second, Prompt("next"), output)
          count   <- exits.get
          spawned <- calls.get
        yield assertTrue(
          parked,
          stopped.contains(HarnessOutcome.Cancelled),
          drained,
          events == Chunk(Event.Assistant("partial")),
          next == HarnessOutcome.Completed,
          count == 1,
          spawned.lift(1).exists(_.argv == Launch.argv(DshConfig.headless, Prompt("next"), Some("session-1")).rendered),
        )
      }
    }

  private def checkOutcome(body: String, code: Int, expected: HarnessOutcome) =
    fixture(Chunk((body, code))) { (request, harness, _) =>
      for
        session <- harness.open(id, request)
        output  <- Output.make
        result  <- run(session, first, Prompt("hello"), output)
      yield assertTrue(result == expected)
    }

  private def checkFailure(body: String, code: Int, expected: HarnessFailure) =
    fixture(Chunk((body, code))) { (request, harness, _) =>
      for
        session <- harness.open(id, request)
        output  <- Output.make
        failed  <- run(session, first, Prompt("hello"), output).either
      yield assertTrue(failed == Left(TurnFailure.Adapter(expected)))
    }

  private def fixture[E](scripts: Chunk[(String, Int)])(
      check: (SessionRequest, DshHarness, Ref[Chunk[SpawnCall]]) => ZIO[Scope, E, TestResult]
  ) = ZIO.scoped {
    for
      root  <- ZIO.fromEither(Workspace.from("/work"))
      calls <- Ref.make(Chunk.empty[SpawnCall])
      spawner = new Spawner:
        def spawn(command: String, args: Chunk[String], cwd: Workspace): IO[HarnessFailure, Spawned] =
          calls.modify(previous => (previous.length, previous :+ SpawnCall(command +: args, cwd))).flatMap { index =>
            val (body, code) = scripts.lift(index).getOrElse(("", 1))
            ZIO.succeed(scripted(body, code))
          }
      result <- check(trusted(root), DshHarness.make(DshConfig.headless, spawner), calls)
    yield result
  }

  private def run(session: HarnessSession, ref: TurnRef, prompt: Prompt, output: TurnOutput) =
    ZIO.scoped(session.prepare(ref, prompt, output).mapError(TurnFailure.Adapter(_)).flatMap(_.run))

  private def trusted(root: Workspace): SessionRequest =
    SessionRequest(root, Ceiling.all, PermissionPolicy.Inherit, None, SessionTools.Unset)

  private final case class Output(events: Ref[Chunk[Event.Output]], checkpoints: Ref[Int]) extends TurnOutput:
    def emit(event: Event.Output): UIO[Unit]                                 = events.update(_ :+ event)
    def checkpoint(ref: ContinuationRef): IO[TurnFailure, CheckpointReceipt] =
      checkpoints.update(_ + 1) *> ZIO.fail(TurnFailure.Checkpoint(SessionIndexError.Unwritable))

  private object Output:
    val make: UIO[Output] = Ref.make(Chunk.empty[Event.Output]).zipWith(Ref.make(0))(Output(_, _))

  private def scripted(body: String, code: Int): Spawned =
    spawned(ByteArrayInputStream(body.getBytes(UTF_8)), ByteArrayInputStream(Array.emptyByteArray), code)

  private def spawned(out: InputStream, err: InputStream, code: Int): Spawned =
    val in = ByteArrayOutputStream()
    new:
      def stdin: OutputStream           = in
      def stdout: InputStream           = out
      def stderr: InputStream           = err
      def exit: IO[HarnessFailure, Int] = ZIO.succeed(code)

  private final class Parked(prefix: String) extends InputStream:
    private val bytes     = ByteArrayInputStream(prefix.getBytes(UTF_8))
    private val reading   = CountDownLatch(1)
    private val unblocked = CountDownLatch(1)
    private val joined    = CountDownLatch(1)

    val parked: UIO[Unit]      = ZIO.attemptBlockingInterrupt(reading.await()).orDie
    val release: UIO[Unit]     = ZIO.succeed(unblocked.countDown())
    val finished: UIO[Boolean] = ZIO.succeed(joined.getCount == 0)

    override def read(): Int = if bytes.available() > 0 then bytes.read() else eof()
    override def read(buffer: Array[Byte], offset: Int, length: Int): Int =
      if bytes.available() > 0 then bytes.read(buffer, offset, length) else eof()

    private def eof(): Int =
      reading.countDown()
      unblocked.await()
      joined.countDown()
      -1
  end Parked

  private final case class SpawnCall(argv: Chunk[String], cwd: Workspace)
end DshHarnessSpec
