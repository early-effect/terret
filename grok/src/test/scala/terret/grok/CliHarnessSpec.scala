package terret.grok

import terret.event.{CallId, Event, ToolCall, ToolName, TurnOutcome}
import terret.harness.{HarnessFailure, ProtocolFault}
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy, SessionTools}
import terret.session.{SessionId, SessionRow}
import terret.prompt.Prompt
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, IO, Ref, Scope, UIO, ZIO}

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, InputStream, OutputStream}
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
          id       <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed)
          streamed <- harness.prompt(id, Prompt("hello")).runCollect
          exported <- harness.transcript(id)
          replayed <- harness.resume(id).runCollect
          mid      <- calls.get
          _        <- harness.prompt(id, Prompt("again")).runDrain
          spawned  <- calls.get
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
          mid.length == 1,
          mid.lift(0).exists(call => call.argv == first.rendered && call.cwd == root),
          spawned.lift(1).exists(_.argv == second.rendered),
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
          root   <- workspace
          id     <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed)
          events <- harness.prompt(id, Prompt("hello")).either.runCollect
        yield assertTrue(
          events.exists {
            case Right(Event.Assistant("partial")) => true
            case _                                 => false
          },
          events.exists {
            case Left(HarnessFailure.Exited(3)) => true
            case _                              => false
          },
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
          root   <- workspace
          id     <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed)
          failed <- harness.prompt(id, Prompt("hello")).runCollect.flip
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
          id       <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed)
          streamed <- harness.prompt(id, Prompt("hello")).runCollect
          exported <- harness.transcript(id)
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
    test("a cancelled end line is a permission denial unless terret cancelled") {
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
          root      <- workspace
          denied    <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed)
          stopped   <- harness.prompt(denied, Prompt("go")).runCollect
          hosted    <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed)
          _         <- harness.cancel(hosted)
          cancelled <- harness.prompt(hosted, Prompt("go")).runCollect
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
          cancelled.exists {
            case Event.TurnFinished(TurnOutcome.Cancelled) => true
            case _                                         => false
          },
          !cancelled.exists {
            case Event.TurnFinished(TurnOutcome.Failed(_)) => true
            case _                                         => false
          },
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
          id      <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed, Some(ModelKey("grok-4.7")))
          _       <- harness.prompt(id, Prompt("hello")).runCollect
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
    test("an attached session resumes the grok id") {
      val id = SessionId("33333333-3333-3333-3333-333333333333")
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
          root <- workspace
          _    <- harness.attach(
            SessionRow(id, root, Ceiling.closed, None, SessionTools.Unset, Some(GrokHomeSpec.historyId)),
            PermissionPolicy.Closed,
          )
          _       <- harness.prompt(id, Prompt("next")).runDrain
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
          root   <- workspace
          id     <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed)
          failed <- harness.prompt(id, Prompt("hello")).runCollect.flip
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
    def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path): IO[HarnessFailure, Spawned] =
      calls.update(_ :+ SpawnCall(command +: args, cwd)) *> ZIO.succeed(scripted(body, code))

  private def scripted(body: String, code: Int): Spawned =
    val out = ByteArrayInputStream(body.getBytes(StandardCharsets.UTF_8))
    val err = ByteArrayInputStream(Array.emptyByteArray)
    val in  = ByteArrayOutputStream()
    new:
      def stdin: OutputStream           = in
      def stdout: InputStream           = out
      def stderr: InputStream           = err
      def exit: IO[HarnessFailure, Int] = ZIO.succeed(code)
      def destroy: UIO[Unit]            = ZIO.unit

  private final case class SpawnCall(argv: Chunk[String], cwd: Workspace)
end CliHarnessSpec
