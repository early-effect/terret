package terret.milestone

import terret.Terret
import terret.config.TerretConfig
import terret.error.TerretError
import terret.event.{CallId, Event, PlanStep, ToolCall, ToolName, ToolNameError, TurnOutcome}
import terret.harness.{HarnessFailure, ProtocolFault, RpcRejection}
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.prompt.Prompt
import terret.session.SessionId
import terret.transcript.{Entry, Journal}
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.stream.ZStream
import zio.test.*
import zio.{Chunk, Ref, ZIO}

object MilestoneSpec extends ZIOSpecDefault:
  private val id = SessionId("session")

  def spec = suite("milestones")(
    test("streamed updates and an ordinary tool start are not milestones") {
      val started = tool("Edit")
      val renamed = tool("n" * (Milestones.SummaryLimit + 40))
      assertTrue(
        Milestones.classify(Event.Assistant("hello")).isEmpty,
        Milestones.classify(Event.Thought("hmm")).isEmpty,
        Milestones.classify(Event.Plan(Chunk(PlanStep("step")))).isEmpty,
        started.map(Milestones.classify) == Right(Chunk.empty),
        tool("spawn_subagent").map(Milestones.classify) == Right(
          Chunk(Notice(MilestoneKind.Progress, "helper started c1", "helper:c1:started"))
        ),
        marked(ToolName("spawn_subagent"), """{"secret":"no"}""") == Right(
          Chunk(Notice(MilestoneKind.Progress, "helper c1", "helper:c1:updated"))
        ),
        renamed.map(Milestones.classify) == Right(Chunk.empty),
        Milestones.classify(Event.TurnFinished(TurnOutcome.Completed)) ==
          Chunk(Notice(MilestoneKind.TurnFinished, "completed", "turn-finished:completed")),
        Milestones.classify(Event.TurnFinished(TurnOutcome.Cancelled)) ==
          Chunk(Notice(MilestoneKind.TurnFinished, "cancelled", "turn-finished:cancelled")),
        Milestones.classify(Event.TurnFinished(TurnOutcome.Failed(HarnessFailure.Exited(7)))) ==
          Chunk(Notice(MilestoneKind.Error, "exited 7", "error")),
        Milestones.turnStarted == Notice(MilestoneKind.TurnStarted, "started", "turn-started"),
        marked(ToolName("Edit"), """{"secret":"no"}""", started = false) == Right(Chunk.empty),
      )
    },
    test("a finished git commit is a commit, a dry run is not, and a failed exit is CommandFailed") {
      val subject  = "[histos-0.7.1 7077bce] Pin Histos 0.7.1"
      val recorded =
        "git add histos && git commit -F target/commit-msg.txt && git status -sb && git log -1 --format='author:%an <%ae>'"
      assertTrue(
        marked(ToolName("run_terminal_command"), command(recorded, s"$subject\n 7 files changed\n", Some("0"))) ==
          Right(Chunk(Notice(MilestoneKind.Commit, subject, s"commit:$subject"))),
        marked(
          ToolName("run_terminal_command"),
          command("/usr/bin/git -C repo commit -m pin", "[main abc] Pin\n", Some("0")),
        ) == Right(Chunk(Notice(MilestoneKind.Commit, "[main abc] Pin", "commit:[main abc] Pin"))),
        marked(ToolName("run_terminal_command"), command("git commit -m pin", "[main abc] Pin\n", None)) ==
          Right(Chunk(Notice(MilestoneKind.Commit, "[main abc] Pin", "commit:[main abc] Pin"))),
        marked(ToolName("run_terminal_command"), command("git commit --dry-run -m x", "dry\n", Some("0"))) ==
          Right(Chunk.empty),
        marked(ToolName("run_terminal_command"), command("git commit -m x", "[main abc] Pin\n", Some("1"))) ==
          Right(Chunk(failed("git commit -m x", 1, "[main abc] Pin"))),
        marked(ToolName("run_terminal_command"), command("git commit -m x", "[main abc] Pin\n", Some("1.5"))) ==
          Right(Chunk.empty),
        marked(ToolName("run_terminal_command"), command("git commit -m x", "", Some("0"))) == Right(Chunk.empty),
        marked(ToolName("run_terminal_command"), command("echo git commit", "git commit\n", Some("0"))) ==
          Right(Chunk.empty),
        marked(ToolName("run_terminal_command"), command("rg 'git commit'", "src: git commit -m hello\n", Some("0"))) ==
          Right(Chunk.empty),
      )
    },
    test("a histos, sbt, test, or compile finish is CommandFinished, and a non-zero exit is CommandFailed") {
      val rollup   = "tests passed: 7 failed: 0 cached: 10 modules: 7"
      val builders = List("histos", "sbt", "test", "compile")
      val others   = List("mill", "cargo", "npm", "pnpm", "yarn", "go")
      val passed   = "tests passed: 1"
      val nested   =
        s"""{"type":"TaskOutput","Result":{"command":"./histos test --quick","exit_code":0,"status":"completed","output":"grok 62 tests passed. 0 tests failed.\\n$rollup"}}"""
      val both = "git commit -m pin && ./histos test"
      assertTrue(
        builders.forall { runner =>
          marked(ToolName("run_terminal_command"), command(s"./$runner test", s"$passed\n", Some("0"))) ==
            Right(Chunk(finished(s"./$runner test", 0, passed)))
        },
        others.forall { runner =>
          marked(ToolName("run_terminal_command"), command(s"./$runner test", s"$passed\n", Some("0"))) ==
            Right(Chunk.empty)
        },
        marked(ToolName("run_terminal_command"), command("pytest -q", "tests failed: 1\n", Some("1"))) ==
          Right(Chunk(failed("pytest -q", 1, "tests failed: 1"))),
        marked(ToolName("run_terminal_command"), command("mill test", "nope\n", Some("1"))) ==
          Right(Chunk(failed("mill test", 1, "nope"))),
        marked(ToolName("get_command_or_subagent_output"), nested) ==
          Right(Chunk(finished("./histos test --quick", 0, "grok 62 tests passed. 0 tests failed."))),
        marked(ToolName("run_terminal_command"), command("./histos test", "tests failed: 2\n", Some("1"))) ==
          Right(Chunk(finished("./histos test", 1, "tests failed: 2"), failed("./histos test", 1, "tests failed: 2"))),
        marked(ToolName("run_terminal_command"), command("./histos compile", "tests passed: 1\n", Some("0"))) ==
          Right(Chunk(finished("./histos compile", 0, "tests passed: 1"))),
        marked(
          ToolName("run_terminal_command"),
          command("./histos test", "ghp_abcdefghijklmnopqrstuvwxyz\nrest of the file\n", Some("0")),
        ) == Right(Chunk(finished("./histos test", 0, "[redacted]"))),
        marked(
          ToolName("run_terminal_command"),
          """{"type":"BackgroundTaskStarted","command":"./histos test --quick","status":"running","task_id":"c0"}""",
        ) == Right(Chunk.empty),
        marked(
          ToolName("read_file"),
          """{"type":"ReadFile","path":"notes.md","content":"./histos test --quick\ntests passed: 1 failed: 0"}""",
        ) == Right(Chunk.empty),
        marked(
          ToolName("run_terminal_command"),
          command(both, "[main abc] Pin\ntests passed: 1 failed: 0\n", Some("0")),
        ) == Right(
          Chunk(
            Notice(MilestoneKind.Commit, "[main abc] Pin", "commit:[main abc] Pin"),
            finished(both, 0, "[main abc] Pin"),
          )
        ),
        marked(
          ToolName("run_terminal_command"),
          command(both, "error\ntests failed: 2\n", Some("1")),
        ) == Right(Chunk(finished(both, 1, "error"), failed(both, 1, "error"))),
      )
    },
    test("a push and a pull request are milestones, and a dry run is not") {
      val url  = "https://github.com/early-effect/terret/pull/28"
      val both =
        "git commit -m pin && git push origin main && gh pr create --fill"
      assertTrue(
        marked(ToolName("run_terminal_command"), command("git push origin main", "main -> main\n", Some("0"))) ==
          Right(Chunk(Notice(MilestoneKind.Push, "main -> main", "push:main -> main"))),
        marked(ToolName("run_terminal_command"), command("git push --dry-run", "dry\n", Some("0"))) ==
          Right(Chunk.empty),
        marked(ToolName("run_terminal_command"), command("git push -n origin main", "dry\n", Some("0"))) ==
          Right(Chunk.empty),
        marked(ToolName("run_terminal_command"), command("gh pr merge 28", s"$url\n", Some("0"))) ==
          Right(Chunk(Notice(MilestoneKind.PrState, s"merged $url", s"pr:$url:merged"))),
        marked(ToolName("run_terminal_command"), command("gh pr view 28", "\"OPEN\"\n", Some("0"))) ==
          Right(Chunk(Notice(MilestoneKind.PrState, "open \"OPEN\"", "pr:\"OPEN\":open"))),
        marked(ToolName("run_terminal_command"), command(both, s"[main abc] Pin\n$url\n", Some("0"))) ==
          Right(
            Chunk(
              Notice(MilestoneKind.Commit, "[main abc] Pin", "commit:[main abc] Pin"),
              Notice(MilestoneKind.Push, "[main abc] Pin", "push:[main abc] Pin"),
              Notice(MilestoneKind.PrState, s"open $url", s"pr:$url:open"),
            )
          ),
      )
    },
    test("a file refusal is Refused and names the operation and the path") {
      val outside = "edit reads /etc/passwd, outside the workspace; grant it in terret.readRoots"
      val write   = "edit writes /tmp/x, outside the workspace; grant it in terret.writeRoots"
      val cwd     = "run_terminal_command cwd is /tmp, outside the workspace"
      val clamped = "edit needs WriteWorkspace, clamped by server policy"
      assertTrue(
        Milestones.classify(Event.Refused("c1", "edit", outside)) ==
          Chunk(Notice(MilestoneKind.Refused, "edit refused read of /etc/passwd", "refused:c1")),
        Milestones.classify(Event.Refused("c2", "edit", write)) ==
          Chunk(Notice(MilestoneKind.Refused, "edit refused write of /tmp/x", "refused:c2")),
        Milestones.classify(Event.Refused("c3", "run_terminal_command", cwd)) ==
          Chunk(Notice(MilestoneKind.Refused, "run_terminal_command refused cwd of /tmp", "refused:c3")),
        Milestones.classify(Event.Refused("c4", "edit", clamped)) ==
          Chunk(Notice(MilestoneKind.Refused, s"edit was refused: $clamped", "refused:c4")),
      )
    },
    test("a sandbox denial is Refused and names the operation, path, and command") {
      val denied = Event.SandboxDenied("t1", "read", "/Users/russ/.ssh/known_hosts", "cat /Users/russ/.ssh/known_hosts")
      val notice = Milestones.classify(denied)
      assertTrue(
        notice.length == 1,
        notice.headOption.exists(_.kind == MilestoneKind.Refused),
        notice.headOption.exists(
          _.summary == "Sandbox refused read of /Users/russ/.ssh/known_hosts (cat /Users/russ/.ssh/known_hosts)"
        ),
        notice.headOption.exists(_.key == "refused:t1:read:/Users/russ/.ssh/known_hosts"),
      )
    },
    test("ask_user_question waits on permission when the call starts") {
      val question = "How should a restart keep webhook subscriptions?"
      val asked    = s"""{"questions":[{"question":"$question"}]}"""
      val long     = "q" * (Milestones.SummaryLimit + 20)
      assertTrue(
        marked(ToolName("ask_user_question"), asked, started = true) ==
          Right(Chunk(Notice(MilestoneKind.WaitingOnPermission, question, "wait:c1"))),
        marked(ToolName("ask_user_question"), """{"questions":[]}""", started = true) ==
          Right(Chunk(Notice(MilestoneKind.WaitingOnPermission, "ask_user_question", "wait:c1"))),
        marked(ToolName("ask_user_question"), s"""{"questions":[{"question":"$long"}]}""", started = true) ==
          Right(Chunk(Notice(MilestoneKind.WaitingOnPermission, "q" * Milestones.SummaryLimit, "wait:c1"))),
        marked(ToolName("ask_user_question"), asked, started = false) == Right(Chunk.empty),
        marked(
          ToolName("Ask: How should a restart keep webhook subscriptions?"),
          s"""{"variant":"AskUserQuestion","questions":[{"question":"$question"}]}""",
          started = false,
        ) == Right(Chunk.empty),
      )
    },
    test("a failure summary is the enum label") {
      assertTrue(
        Milestones.failed(HarnessFailure.UnknownSession(id)) ==
          Notice(MilestoneKind.Error, "unknown session", "error"),
        Milestones.failed(HarnessFailure.Cancelled) == Notice(MilestoneKind.Error, "cancelled", "error"),
        Milestones.failed(HarnessFailure.Exited(3)) == Notice(MilestoneKind.Error, "exited 3", "error"),
        Milestones.failed(HarnessFailure.Protocol(ProtocolFault.Malformed)) ==
          Notice(MilestoneKind.Error, "malformed", "error"),
        Milestones.failed(HarnessFailure.Protocol(ProtocolFault.RestoreRejected(RpcRejection.bounded(9, "gone")))) ==
          Notice(MilestoneKind.Error, "session restore rejected 9: gone", "error"),
        Milestones.failed(HarnessFailure.Protocol(ProtocolFault.Rejected(RpcRejection.bounded(9, "")))) ==
          Notice(MilestoneKind.Error, "rejected 9", "error"),
        Milestones.failed(HarnessFailure.Protocol(ProtocolFault.Incomplete)) ==
          Notice(MilestoneKind.Error, "incomplete", "error"),
        Milestones.failed(HarnessFailure.Protocol(ProtocolFault.Refused)) ==
          Notice(MilestoneKind.Error, "refused", "error"),
        Milestones.failed(HarnessFailure.Protocol(ProtocolFault.PermissionDenied)) ==
          Notice(MilestoneKind.Error, "permission denied", "error"),
      )
    },
    test("rejection summaries keep the code and redacted reason") {
      val reason  = RpcRejection.bounded(-32603, "could not use Bearer token123")
      val failure = HarnessFailure.Protocol(ProtocolFault.Rejected(reason))
      val notice  = Notice(MilestoneKind.Error, "rejected -32603: could not use [redacted]", "error")
      assertTrue(
        Milestones.failed(failure) == notice,
        Milestones.classify(Event.TurnFinished(TurnOutcome.Failed(failure))) == Chunk(notice),
      )
    },
    test("rejection message and summary bounds keep supplementary characters whole") {
      val symbol = "\ud834\udd1e"
      val start  = "q" * (RpcRejection.MessageLimit - 2)
      val reason = RpcRejection.bounded(9, start + symbol + " remainder")
      val prefix = "rejected 9: "
      val edge   = "q" * (Milestones.SummaryLimit - prefix.length - 1)
      val fault  = ProtocolFault.Rejected(RpcRejection.bounded(9, edge + symbol + " remainder"))
      assertTrue(
        reason.message == start + "…",
        Milestones.failed(HarnessFailure.Protocol(fault)).summary == prefix + edge,
      )
    },
    test("oversized rejection data becomes a small JSON marker and nested diagnostics are redacted") {
      val large   = Json.Arr(Json.Str("q" * (RpcRejection.DataLimit + 1)))
      val escaped = Json.Str("\t" * (RpcRejection.DataLimit * 3 / 4))
      val data    = Json.Obj("details" -> Json.Arr(Json.Str("x-terret-key=secret\\\"tail")))
      val marker  = Json.Obj("truncated" -> Json.Bool(true))
      val safe    = RpcRejection.bounded(9, "failed", Some(data))
      assertTrue(
        RpcRejection.bounded(9, "failed", Some(large)).data.contains(marker),
        RpcRejection.bounded(9, "failed", Some(escaped)).data.contains(marker),
        safe.data.contains(Json.Obj("details" -> Json.Arr(Json.Str("x-terret-key=[redacted]\"tail")))),
        safe.data.exists(value => value.toJson.fromJson[Json] == Right(value)),
      )
    },
    test("latest keeps the newest N and a missing bound keeps the selection") {
      val entries =
        Chunk(Entry(0, Event.Assistant("a")), Entry(1, Event.Assistant("b")), Entry(2, Event.Assistant("c")))
      assertTrue(
        Milestones.latest(entries, None) == entries,
        Milestones.latest(entries, Some(1)) == entries.takeRight(1),
        Milestones.latest(entries, Some(10)) == entries,
        Milestones.latest(Chunk.empty, Some(1)).isEmpty,
      )
    },
    test("append offers each entry in index order") {
      for
        seen    <- Ref.make(Chunk.empty[Mark])
        journal <- Journal.make(id, recording(seen))
        _       <- journal.append(Event.Assistant("a"))
        _       <- journal.append(Event.Thought("b"))
        got     <- seen.get
      yield assertTrue(got == Chunk(Mark.Appended(id.value, 0), Mark.Appended(id.value, 1)))
    },
    test("a turn offers its start and each append") {
      for
        seen              <- Ref.make(Chunk.empty[Mark])
        (terret, session) <- opened(Script.echo, recording(seen))
        _                 <- terret.run(session.id, Prompt("hi")).runDrain
        got               <- seen.get
      yield assertTrue(
        got == Chunk(
          Mark.Started(session.id.value, 1, None),
          Mark.Appended(session.id.value, 0),
          Mark.Appended(session.id.value, 1),
        )
      )
    },
    test("a stream failure has one journal row and one milestone offer") {
      val script = Script((_, _) => ZStream.fail(HarnessFailure.Exited(7)))
      for
        seen              <- Ref.make(Chunk.empty[Mark])
        (terret, session) <- opened(script, recording(seen))
        result            <- terret.run(session.id, Prompt("hi")).runCollect.either
        got               <- seen.get
        page              <- terret.page(session.id, None)
      yield assertTrue(
        result == Left(TerretError.Harness(HarnessFailure.Exited(7))),
        got == Chunk(
          Mark.Started(session.id.value, 1, None),
          Mark.Appended(session.id.value, 0),
        ),
        page.events.map(_.event) == Chunk(Event.TurnFinished(TurnOutcome.Failed(HarnessFailure.Exited(7)))),
      )
    },
    test("a push milestone names the branch and the sha") {
      val sha   = "a" * 40
      val notes = Milestones.classify(Event.Pushed("feature", sha))
      assertTrue(
        notes == Chunk(Notice(MilestoneKind.Push, s"feature $sha", s"push:feature:$sha")),
        notes.forall(note => !note.summary.contains("ghp_")),
      )
    },
  )

  private def marked(name: ToolName, json: String, started: Boolean = false): Either[String, Chunk[Notice]] =
    json.fromJson[Json].map { parsed =>
      val call  = ToolCall(CallId("c1"), name, parsed)
      val event = if started then Event.ToolStarted(call) else Event.ToolUpdated(call)
      Milestones.classify(event)
    }

  private def finished(command: String, code: Int, line: String): Notice =
    commandNotice(MilestoneKind.CommandFinished, "command-finished", command, code, line)

  private def failed(command: String, code: Int, line: String): Notice =
    commandNotice(MilestoneKind.CommandFailed, "command-failed", command, code, line)

  private def commandNotice(
      kind: MilestoneKind,
      prefix: String,
      command: String,
      code: Int,
      line: String,
  ): Notice =
    Notice(kind, s"$command exited $code: $line", s"$prefix:$code:$command:$line")

  private def command(line: String, output: String, exit: Option[String]): String =
    val code = exit.fold("")(value => s""","exit_code":$value""")
    s"""{"command":${Json.Str(line).toJson},"output":${Json.Str(output).toJson}$code}"""

  private def tool(name: String): Either[ToolNameError, Event] =
    ToolName.from(name).map { found =>
      Event.ToolStarted(ToolCall(CallId("c1"), found, Json.Obj("secret" -> Json.Str("no"))))
    }

  private def recording(seen: Ref[Chunk[Mark]]): MilestoneSink = new:
    def started(id: SessionId, cursor: Option[Long], epoch: Long): zio.UIO[Unit] =
      seen.update(_ :+ Mark.Started(id.value, epoch, cursor))
    def appended(id: SessionId, entry: Entry): zio.UIO[Unit] =
      seen.update(_ :+ Mark.Appended(id.value, entry.index))
    def failed(id: SessionId, failure: HarnessFailure, cursor: Option[Long], epoch: Long): zio.UIO[Unit] =
      seen.update(_ :+ Mark.Failed(id.value, epoch, failure, cursor))

  private def opened(script: Script, sink: MilestoneSink) =
    for
      memory  <- InMemory.make(script)
      terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity, sink)
      root    <- ZIO.fromEither(Workspace.from("/work")).mapError(TerretError.WorkspaceInvalid(_))
      session <- terret.open(root)
    yield (terret, session)

  private enum Mark:
    case Started(session: String, epoch: Long, cursor: Option[Long])
    case Appended(session: String, index: Long)
    case Failed(session: String, epoch: Long, failure: HarnessFailure, cursor: Option[Long])
end MilestoneSpec
