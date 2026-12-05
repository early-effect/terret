package terret.grok

import terret.event.{CallId, Event, ToolCall, ToolName, TurnOutcome}
import terret.harness.{HarnessFailure, ProtocolFault, TurnFailure}
import terret.grok.AdapterFixture.{collect, local, prepare, prior, provider, publicId, server}
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy}
import terret.prompt.Prompt
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, IO, Ref, Scope, ZIO}

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.Path

object CliHarnessSpec extends ZIOSpecDefault:
  private val ndjson =
    """{"type":"thought","data":"thinking"}
      |{"type":"text","data":"hi"}
      |{"type":"tool_call","toolCallId":"call_1","toolName":"read_file","kind":"read","rawInput":{"path":"a"}}
      |{"type":"end","stopReason":"end_turn"}
      |""".stripMargin

  private val call = ToolCall(CallId("call_1"), ToolName("read_file"), Json.Obj("path" -> Json.Str("a")))

  def spec = suite("Cli harness")(
    test("closed ask spawns once per prompt, resumes from the log, and the second prompt uses -r") {
      ZIO.scoped {
        for
          calls   <- Ref.make(Chunk.empty[SpawnCall])
          harness <- GrokHarness.make(
            GrokConfig.cli,
            recording(ndjson, 0, calls),
            dead,
            sandbox = ShellSandbox.missing,
            homes = GrokHomeSpec.stub,
          )
          root     <- workspace
          service  <- server(harness)
          session  <- service.open(root)
          streamed <- service.run(session.id, Prompt("hello")).runCollect
          exported <- service.transcript(session.id)
          replayed <- service.resume(session.id).runCollect
          mid      <- calls.get
          _        <- service.run(session.id, Prompt("again")).runDrain
          spawned  <- calls.get
          remote   <- ZIO.fromOption(spawned.headOption.flatMap(_.argv.lift(4))).orElseFail(HarnessFailure.BadResume)
          id       <- ZIO.fromEither(GrokSessionId.from(remote))
          first = Launch.cli(
            GrokConfig.cli,
            id,
            Prompt("hello"),
            resume = false,
            PermissionPolicy.Closed,
            Ceiling.closed,
          )
          second = Launch.cli(
            GrokConfig.cli,
            id,
            Prompt("again"),
            resume = true,
            PermissionPolicy.Closed,
            Ceiling.closed,
          )
        yield assertTrue(
          streamed == Chunk(
            Event.Thought("thinking"),
            Event.Assistant("hi"),
            Event.ToolStarted(call),
            Event.TurnFinished(TurnOutcome.Completed),
          ),
          exported.events == streamed,
          replayed == streamed,
          remote != session.id.value,
          mid.length == 1,
          mid.lift(0).exists(call => call.argv == first.rendered && call.cwd == root),
          spawned.lift(1).exists(_.argv == second.rendered),
        )
      }
    },
    test("a CLI turn stopped before launch leaves the first prompt in fresh mode") {
      ZIO.scoped {
        for
          calls   <- Ref.make(Chunk.empty[SpawnCall])
          harness <- GrokHarness.make(
            GrokConfig.cli,
            recording(ndjson, 0, calls),
            dead,
            sandbox = ShellSandbox.missing,
            homes = GrokHomeSpec.stub,
          )
          root    <- workspace
          session <- harness.open(publicId, local(root))
          remote  <- provider(session, GrokConfig.cli)
          pending <- prepare(session, Prompt("never send"))
          _       <- pending.turn.stop
          ended   <- pending.turn.run
          before  <- calls.get
          _       <- collect(session, Prompt("first delivered"))
          after   <- calls.get
        yield assertTrue(
          ended == terret.harness.HarnessOutcome.Cancelled,
          before.isEmpty,
          after.map(_.argv.drop(1).take(4)) == Chunk(Chunk("-p", "first delivered", "-s", remote.session.value)),
        )
      }
    },
    test("a non-zero exit with no end line is Exited") {
      ZIO.scoped {
        for
          calls   <- Ref.make(Chunk.empty[SpawnCall])
          harness <- GrokHarness.make(
            GrokConfig.cli,
            recording("{\"type\":\"text\",\"data\":\"par\"}\n{\"type\":\"text\",\"data\":\"tial\"}", 3, calls),
            dead,
            sandbox = ShellSandbox.missing,
            homes = GrokHomeSpec.stub,
          )
          root     <- workspace
          session  <- harness.open(publicId, local(root))
          prepared <- prepare(session, Prompt("hello"))
          result   <- prepared.turn.run.either
          events   <- prepared.output.get
        yield assertTrue(
          events == Chunk(Event.Assistant("partial")),
          result == Left(TurnFailure.Adapter(HarnessFailure.Exited(3))),
        )
      }
    },
    test("a zero exit with no end line is incomplete") {
      ZIO.scoped {
        for
          calls   <- Ref.make(Chunk.empty[SpawnCall])
          harness <- GrokHarness.make(
            GrokConfig.cli,
            recording("", 0, calls),
            dead,
            sandbox = ShellSandbox.missing,
            homes = GrokHomeSpec.stub,
          )
          root    <- workspace
          session <- harness.open(publicId, local(root))
          failed  <- collect(session, Prompt("hello")).flip
        yield assertTrue(failed == HarnessFailure.Protocol(ProtocolFault.Incomplete))
      }
    },
    test("contiguous text joins, and a nameless update keeps the tool") {
      val body =
        """{"type":"text","data":"Look "}
          |{"type":"text","data":"in"}
          |{"type":"tool_call","toolCallId":"call_1","toolName":"grep","rawInput":{}}
          |{"type":"tool_call_update","toolCallId":"call_1","rawOutput":{"stdout":[60,119,111,114,107]}}
          |{"type":"end","stopReason":"end_turn"}
          |""".stripMargin
      val printed = ToolCall(CallId("call_1"), ToolName("grep"), Json.Obj("stdout" -> Json.Str("<work")))
      ZIO.scoped {
        for
          calls   <- Ref.make(Chunk.empty[SpawnCall])
          harness <- GrokHarness.make(
            GrokConfig.cli,
            recording(body, 0, calls),
            dead,
            sandbox = ShellSandbox.missing,
            homes = GrokHomeSpec.stub,
          )
          root     <- workspace
          service  <- server(harness)
          session  <- service.open(root)
          streamed <- service.run(session.id, Prompt("hello")).runCollect
          exported <- service.transcript(session.id)
        yield assertTrue(
          streamed == Chunk(
            Event.Assistant("Look in"),
            Event.ToolStarted(ToolCall(CallId("call_1"), ToolName("grep"), Json.Obj())),
            Event.ToolUpdated(printed),
            Event.TurnFinished(TurnOutcome.Completed),
          ),
          exported.events == streamed,
        )
      }
    },
    test("cancelling an idle session cannot change the next turn's permission denial") {
      ZIO.scoped {
        for
          calls   <- Ref.make(Chunk.empty[SpawnCall])
          harness <- GrokHarness.make(
            GrokConfig.cli,
            recording(deniedTurn, 0, calls),
            dead,
            sandbox = ShellSandbox.missing,
            homes = GrokHomeSpec.stub,
          )
          root            <- workspace
          service         <- server(harness)
          denied          <- service.open(root)
          stopped         <- service.run(denied.id, Prompt("go")).runCollect
          hosted          <- service.open(root)
          _               <- service.cancel(hosted.id)
          afterIdleCancel <- service.run(hosted.id, Prompt("go")).runCollect
        yield assertTrue(
          stopped == Chunk(
            Event.ToolStarted(
              ToolCall(
                CallId("call_1"),
                ToolName("run_terminal_command"),
                Json.Obj("command" -> Json.Str("echo hi > out.txt")),
              )
            ),
            Event.TurnFinished(TurnOutcome.Failed(HarnessFailure.Protocol(ProtocolFault.PermissionDenied))),
          ),
          afterIdleCancel == stopped,
        )
      }
    },
    test("a chosen model is passed as --model") {
      ZIO.scoped {
        for
          calls   <- Ref.make(Chunk.empty[SpawnCall])
          harness <- GrokHarness.make(
            GrokConfig.cli,
            recording(ndjson, 0, calls),
            dead,
            sandbox = ShellSandbox.missing,
            homes = GrokHomeSpec.stub,
          )
          root    <- workspace
          session <- harness.open(publicId, local(root, model = Some(ModelKey("grok-4.7"))))
          remote  <- provider(session, GrokConfig.cli)
          id = remote.session
          _       <- collect(session, Prompt("hello"))
          spawned <- calls.get
          expected = Launch.cli(
            GrokConfig.cli,
            id,
            Prompt("hello"),
            resume = false,
            PermissionPolicy.Closed,
            Ceiling.closed,
            model = Some(ModelKey("grok-4.7")),
          )
        yield assertTrue(spawned.lift(0).exists(_.argv == expected.rendered))
      }
    },
    test("attach resumes the Grok ID and enforces its ceiling under inherited server policy") {
      val remote = "33333333-3333-3333-3333-333333333333"
      ZIO.scoped {
        for
          calls   <- Ref.make(Chunk.empty[SpawnCall])
          harness <- GrokHarness.make(
            GrokConfig.cli,
            recording(ndjson, 0, calls),
            dead,
            sandbox = ShellSandbox.missing,
            homes = GrokHomeSpec.stub,
          )
          root    <- workspace
          ref     <- prior(remote)
          session <- harness.attach(publicId, local(root, policy = PermissionPolicy.Inherit), ref)
          id      <- ZIO.fromEither(GrokSessionId.from(remote))
          _       <- collect(session, Prompt("next"))
          spawned <- calls.get
          expected = Launch.cli(
            GrokConfig.cli,
            id,
            Prompt("next"),
            resume = true,
            PermissionPolicy.Closed,
            Ceiling.closed,
          )
        yield assertTrue(spawned.lift(0).exists(_.argv == expected.rendered))
      }
    },
    test("a non-json line is malformed") {
      ZIO.scoped {
        for
          calls   <- Ref.make(Chunk.empty[SpawnCall])
          harness <- GrokHarness.make(
            GrokConfig.cli,
            recording("not-json", 0, calls),
            dead,
            sandbox = ShellSandbox.missing,
            homes = GrokHomeSpec.stub,
          )
          root    <- workspace
          session <- harness.open(publicId, local(root))
          failed  <- collect(session, Prompt("hello")).flip
        yield assertTrue(failed == HarnessFailure.Protocol(ProtocolFault.Malformed))
      }
    },
  )

  private def workspace: IO[Nothing, Workspace] =
    ZIO.fromEither(Workspace.from("/work")).orDieWith(_ => new IllegalArgumentException("workspace"))

  private val dead: AcpOpen = new:
    def open(
        workspace: Workspace,
        policy: PermissionPolicy,
        ceiling: Ceiling,
        mcp: McpPolicy,
        network: NetworkPolicy,
        model: Option[ModelKey] = None,
        home: Option[GrokHome.Prepared] = None,
    ): ZIO[Scope, HarnessFailure, RpcPipe] =
      ZIO.fail(HarnessFailure.Protocol(ProtocolFault.Incomplete))

  private val deniedTurn =
    """{"type":"tool_call","toolCallId":"call_1","toolName":"run_terminal_command","rawInput":{"command":"echo hi > out.txt"}}
      |{"type":"end","stopReason":"cancelled"}
      |""".stripMargin

  private def recording(body: String, code: Int, calls: Ref[Chunk[SpawnCall]]): Spawner = new:
    def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path) =
      calls.update(_ :+ SpawnCall(command +: args, cwd)) *> ZIO.succeed(scripted(body, code))

  private def scripted(body: String, code: Int): Spawned =
    Spawned(
      ByteArrayOutputStream(),
      ByteArrayInputStream(body.getBytes(StandardCharsets.UTF_8)),
      ByteArrayInputStream(Array.emptyByteArray),
      ZIO.succeed(code),
    )

  private final case class SpawnCall(argv: Chunk[String], cwd: Workspace)
end CliHarnessSpec
