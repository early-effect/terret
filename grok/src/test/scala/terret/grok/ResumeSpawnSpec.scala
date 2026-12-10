package terret.grok

import terret.Terret
import terret.config.TerretConfig
import terret.error.TerretError
import terret.event.{Event, TurnOutcome}
import terret.harness.{HarnessFailure, SavedContinuation}
import terret.hooks.Hooks
import terret.permission.{PermissionPolicy, SessionTools}
import terret.prompt.Prompt
import terret.session.{SessionId, SessionIndex, SessionIndexError, SessionState}
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, Queue, Ref, ZIO, durationInt}

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}
import java.util.UUID
object ResumeSpawnSpec extends ZIOSpecDefault:
  def spec = suite("resume spawn")(
    restart(GrokTransport.Cli),
    restart(GrokTransport.AcpStdio),
    restartBeforeDispatch(GrokTransport.Cli),
    restartBeforeDispatch(GrokTransport.AcpStdio),
    test("idle ACP replay and run reopen disk history in fresh processes without moving old cursors") {
      ZIO.scoped {
        for
          fixture  <- setup
          timeout  <- ZIO.fromEither(GrokIdleTimeout.from(1.second))
          terret   <- server(fixture, GrokTransport.AcpStdio, timeout)
          session  <- terret.open(fixture.workspace, tools = SessionTools.refused)
          initial  <- terret.run(session.id, Prompt("first")).runCollect
          before   <- terret.page(session.id, None)
          _        <- fixture.released.take
          first    <- fixture.calls.get
          replayed <- terret.resume(session.id).runCollect
          retained <- terret.page(session.id, None)
          second   <- fixture.calls.get
          _        <- fixture.released.take
          next     <- terret.run(session.id, Prompt("continue")).runCollect
          after    <- terret.page(session.id, before.cursor)
          _        <- terret.shutdown
          all      <- fixture.calls.get
          stayed   <- ZIO.attemptBlocking(all.forall(call => Files.exists(call.home))).orDie
        yield assertTrue(
          initial == Chunk(Event.Assistant("memory from first turn"), Event.TurnFinished(TurnOutcome.Completed)),
          replayed == initial,
          retained == before,
          next == initial,
          after.events.map(_.event) == next,
          first.size == 1,
          second.size == 2,
          all.map(_.home).distinct.size == 1,
          stayed,
        )
      }
    } @@ TestAspect.withLiveClock @@ TestAspect.timeout(15.seconds),
    test("an ACP child that fails the handshake leaves no private launch home") {
      ZIO.scoped {
        for
          fixture <- setup
          _       <- ZIO.attemptBlocking(Files.writeString(fixture.agent, "#!/bin/sh\nexit 1\n")).orDie
          terret  <- server(fixture, GrokTransport.AcpStdio)
          failed  <- terret.open(fixture.workspace).either
          seen    <- fixture.calls.get
          gone    <- ZIO.attemptBlocking(seen.forall(call => !Files.exists(call.home))).orDie
          backed  <- historyDirectories(fixture)
        yield assertTrue(failed.isLeft, seen.length == 1, gone, backed.isEmpty)
      }
    },
    test("index publication failure rolls back the live child and its uncommitted history") {
      ZIO.scoped {
        for
          fixture <- setup
          _       <- ZIO.attemptBlocking(Files.createDirectories(fixture.index)).orDie
          terret  <- server(fixture, GrokTransport.AcpStdio)
          result  <- terret.open(fixture.workspace).either
          seen    <- fixture.calls.get
          gone    <- ZIO.attemptBlocking(seen.forall(call => !Files.exists(call.home))).orDie
          backing <- historyDirectories(fixture)
          opened  <- terret.list
        yield assertTrue(
          result == Left(TerretError.Sessions(SessionIndexError.Unreadable)),
          seen.size == 1,
          gone,
          backing.isEmpty,
          opened.isEmpty,
        )
      }
    },
    test("an expired never-sent ACP session retries a failed checkpoint before sending the first prompt") {
      ZIO.scoped {
        for
          fixture <- setup
          _       <- ZIO.attemptBlocking(Files.writeString(fixture.agent, neverSentScript)).orDie
          timeout <- ZIO.fromEither(GrokIdleTimeout.from(3.seconds))
          terret  <- server(fixture, GrokTransport.AcpStdio, timeout)
          session <- terret.open(fixture.workspace)
          before  <- SessionIndex.file(fixture.index).flatMap(_.get(session.id))
          _       <- fixture.released.take
          backup = fixture.state.resolve("checkpoint-backup.json")
          _ <- ZIO.attemptBlocking {
            Files.move(fixture.index, backup)
            Files.createDirectory(fixture.index)
          }.orDie
          refused <- terret.run(session.id, Prompt("must not reach provider")).runCollect.either
          failed  <- terret.status(session.id)
          _       <- ZIO.attemptBlocking {
            Files.delete(fixture.index)
            Files.move(backup, fixture.index)
          }.orDie
          events <- terret.run(session.id, Prompt("first after expiry")).runCollect
          after  <- SessionIndex.file(fixture.index).flatMap(_.get(session.id))
          seen   <- fixture.calls.get
          stores <- historyDirectories(fixture)
        yield assertTrue(
          events == Chunk(Event.Assistant("checkpointed before prompt"), Event.TurnFinished(TurnOutcome.Completed)),
          before.map(_.session).contains(session.id),
          after.map(_.session).contains(session.id),
          before.map(_.continuation) != after.map(_.continuation),
          refused == Left(TerretError.Sessions(SessionIndexError.Unwritable)),
          failed.state == SessionState.Settled(TurnOutcome.CheckpointFailed(SessionIndexError.Unwritable)),
          seen.size == 2,
          stores.size() == 1,
        )
      }
    } @@ TestAspect.withLiveClock @@ TestAspect.timeout(15.seconds),
    test("a delivered prompt cancelled before persistence refuses resume without spawning and keeps its transcript") {
      ZIO.scoped {
        for
          fixture <- setup
          terret  <- server(fixture, GrokTransport.AcpStdio)
          session <- terret.open(fixture.workspace)
          _       <- terret.start(session.id, Prompt("park without history"))
          ready   <- terret.follow(session.id, None).map(_.event).collect { case plan: Event.Plan => plan }.runHead
          _       <- terret.cancel(session.id)
          before  <- terret.page(session.id, None)
          opened  <- terret.open(fixture.workspace, resume = Some(session.id.value))
          failed  <- terret.run(session.id, Prompt("continue")).runCollect.either
          again   <- terret.run(session.id, Prompt("continue")).runCollect.either
          after   <- terret.page(session.id, None)
          seen    <- fixture.calls.get
          stores  <- historyDirectories(fixture)
        yield assertTrue(
          ready.nonEmpty,
          before.events.map(_.event).contains(Event.TurnFinished(TurnOutcome.Cancelled)),
          opened.id == session.id,
          failed == Left(TerretError.Harness(HarnessFailure.BadResume)),
          again == Left(TerretError.Harness(HarnessFailure.BadResume)),
          after.events.take(before.events.size) == before.events,
          seen.size == 1,
          stores.isEmpty,
        )
      }
    } @@ TestAspect.withLiveClock @@ TestAspect.timeout(15.seconds),
    test("cancelling after ACP history lands reloads the same conversation and advances the original journal") {
      ZIO.scoped {
        for
          fixture <- setup
          terret  <- server(fixture, GrokTransport.AcpStdio)
          session <- terret.open(fixture.workspace, tools = SessionTools.refused)
          _       <- terret.start(session.id, Prompt("persist then park"))
          ready   <- terret.follow(session.id, None).map(_.event).collect { case plan: Event.Plan => plan }.runHead
          _       <- terret.cancel(session.id)
          before  <- terret.page(session.id, None)
          ended   <- terret.status(session.id)
          resumed <- terret.run(session.id, Prompt("continue")).runCollect
          after   <- terret.page(session.id, before.cursor)
          calls   <- fixture.calls.get
          stores  <- historyDirectories(fixture)
        yield assertTrue(
          ready.nonEmpty,
          ended.state == SessionState.Settled(TurnOutcome.Cancelled),
          before.events.map(_.event).contains(Event.TurnFinished(TurnOutcome.Cancelled)),
          resumed == Chunk(Event.Assistant("memory from first turn"), Event.TurnFinished(TurnOutcome.Completed)),
          after.events.map(_.event) == resumed,
          calls.size == 2,
          stores.size() == 1,
        )
      }
    } @@ TestAspect.withLiveClock @@ TestAspect.timeout(15.seconds),
    test("shutdown kills a CLI child parked in stdout and leaves its history directory") {
      ZIO.scoped {
        for
          fixture <- setup
          _       <- ZIO.attemptBlocking {
            Files.writeString(
              fixture.agent,
              """|#!/bin/sh
                 |printf '%s\n' '{"type":"plan","entries":["waiting for stdin"]}'
                 |read -r stop
                 |""".stripMargin,
            )
          }.orDie
          terret  <- server(fixture, GrokTransport.Cli)
          session <- terret.open(fixture.workspace, tools = SessionTools.refused)
          _       <- terret.start(session.id, Prompt("park"))
          ready   <- terret.follow(session.id, None).map(_.event).collect { case plan: Event.Plan => plan }.runHead
          _       <- terret.shutdown
          seen    <- fixture.calls.get
          stayed  <- ZIO.attemptBlocking(seen.forall(call => Files.exists(call.home))).orDie
        yield assertTrue(ready.nonEmpty, seen.length == 1, stayed)
      }
    } @@ TestAspect.withLiveClock @@ TestAspect.timeout(10.seconds),
    test("legacy rows are rejected before launching either local transport") {
      ZIO.scoped {
        for
          fixture <- setup
          _       <- ZIO.attemptBlocking {
            Files.createDirectories(fixture.state)
            val legacy = Json.Obj(
              "session"   -> Json.Str(legacyId.value),
              "workspace" -> Json.Str(fixture.workspace.path.toString),
              "allow"     -> Json.Arr(),
              "tools"     -> Json.Obj("grants" -> Json.Arr(), "narrowed" -> Json.Bool(true)),
            )
            Files.writeString(fixture.index, Json.Obj("sessions" -> Json.Arr(legacy)).toJson)
          }.orDie
          results <- ZIO.foreach(Chunk(GrokTransport.Cli, GrokTransport.AcpStdio)) { transport =>
            ZIO.scoped(
              server(fixture, transport).flatMap(_.open(fixture.workspace, resume = Some(legacyId.value))).either
            )
          }
          seen <- fixture.calls.get
          old  <- ZIO.attemptBlocking(Files.readString(fixture.legacy)).orDie
        yield assertTrue(
          results.forall(_ == Left(TerretError.Harness(HarnessFailure.BadResume))),
          seen.isEmpty,
          old == "untouched",
        )
      }
    },
  )

  private def restartBeforeDispatch(transport: GrokTransport) =
    test(s"$transport preserves the first-delivery state across restart") {
      ZIO.scoped {
        for
          fixture <- setup
          _       <- ZIO
            .attemptBlocking(Files.writeString(fixture.agent, neverSentScript))
            .when(transport == GrokTransport.AcpStdio)
          id <- ZIO.scoped {
            server(fixture, transport).flatMap(_.open(fixture.workspace, tools = SessionTools.refused)).map(_.id)
          }
          callsBefore <- fixture.calls.get
          config      <- ZIO.fromEither(GrokConfig.make(fixture.agent.toString, transport, GrokApproval.Ask, None))
          before      <- persisted(fixture, id, config)
          result      <- ZIO.scoped {
            for
              terret <- server(fixture, transport)
              opened <- terret.open(fixture.workspace, resume = Some(id.value))
              events <- terret.run(opened.id, Prompt("first after restart")).runCollect
            yield (opened.id, events)
          }
          (opened, events) = result
          after <- persisted(fixture, id, config)
          calls <- fixture.calls.get
          wire = transport match
            case GrokTransport.Cli =>
              calls.drop(callsBefore.size).exists(_.args.contains("-s")) && after.session == before.session
            case GrokTransport.AcpStdio =>
              events.contains(Event.Assistant("checkpointed before prompt")) && after.session != before.session
            case GrokTransport.AcpWebSocket => false
        yield assertTrue(
          opened == id,
          wire,
          calls.size == callsBefore.size + 1,
          events.contains(Event.TurnFinished(TurnOutcome.Completed)),
          before.delivery == GrokContinuation.Delivery.Unsent,
          after.delivery == GrokContinuation.Delivery.MayHaveSent,
          before.history == after.history,
        )
      }
    } @@ TestAspect.withLiveClock @@ TestAspect.timeout(15.seconds)

  private def persisted(fixture: Fixture, id: SessionId, config: GrokConfig) =
    SessionIndex.file(fixture.index).flatMap(_.get(id)).flatMap { row =>
      ZIO
        .fromOption(row.flatMap(_.continuation match
          case SavedContinuation.Saved(ref) => GrokContinuation.decode(ref, config).toOption
          case SavedContinuation.ProcessLocal | SavedContinuation.Pending => None))
        .orElseFail(HarnessFailure.BadResume)
    }

  private def restart(transport: GrokTransport) =
    test(s"$transport restores the isolated disk store across server restart") {
      ZIO.scoped {
        for
          fixture <- setup
          first   <- ZIO.scoped {
            for
              terret  <- server(fixture, transport)
              session <- terret.open(fixture.workspace, tools = SessionTools.refused)
              event   <- terret.run(session.id, Prompt("first")).runCollect
              _       <- terret.shutdown
            yield (session.id, event)
          }
          (id, created) = first
          before  <- fixture.calls.get
          oldKept <- ZIO.attemptBlocking(before.forall(call => Files.exists(call.home))).orDie
          second  <- ZIO.scoped {
            for
              terret   <- server(fixture, transport)
              selected <- terret.open(fixture.workspace, resume = Some(id.value))
              attached <- fixture.calls.get
              retained <- terret.run(id, Prompt("continue")).runCollect
              _        <- terret.shutdown
            yield (selected.id, attached, retained)
          }
          (selected, attached, resumed) = second
          after  <- fixture.calls.get
          index  <- SessionIndex.file(fixture.index)
          row    <- index.get(id)
          config <- ZIO.fromEither(GrokConfig.make(fixture.agent.toString, transport, GrokApproval.Ask, None))
          remote <- ZIO
            .fromOption(row.flatMap(_.continuation match
              case SavedContinuation.Saved(ref) => GrokContinuation.decode(ref, config).toOption
              case SavedContinuation.ProcessLocal | SavedContinuation.Pending => None))
            .orElseFail(HarnessFailure.BadResume)
          proof <- ZIO.attemptBlocking {
            val stores = remote.history.map { token =>
              fixture.state
                .resolve("grok-history")
                .resolve(token.toString)
                .resolve("sessions")
                .resolve("%2Ffixture")
                .resolve(remote.session.value)
            }
            (
              after.forall(call => Files.exists(call.home)),
              stores.exists { store =>
                Files.isRegularFile(store.resolve("summary.json")) &&
                Files.readString(store.resolve("updates.jsonl")).contains("memory from first turn")
              },
              Files.readString(fixture.legacy),
              Files.readString(fixture.source),
            )
          }.orDie
          (kept, diskPresent, old, source) = proof
        yield assertTrue(
          id == selected,
          id.value != remote.session.value,
          row.exists(_.tools == SessionTools.refused),
          created.contains(Event.TurnFinished(TurnOutcome.Completed)),
          resumed == Chunk(Event.Assistant("memory from first turn"), Event.TurnFinished(TurnOutcome.Completed)),
          oldKept && kept && diskPresent,
          before.length == 1 && attached == before && after.length == 2,
          after.map(_.home).distinct.length == 1,
          after.forall(call => !call.args.contains("--resume") && call.args.exists(_.contains("search_tool"))),
          old == "untouched",
          source == original,
        )
      }
    }

  private final case class SpawnedAt(args: Chunk[String], home: Path)

  private final case class Fixture(
      workspace: Workspace,
      state: Path,
      source: Path,
      agent: Path,
      legacy: Path,
      calls: Ref[Chunk[SpawnedAt]],
      released: Queue[Unit],
  ):
    def index: Path = state.resolve(SessionIndex.FileName)

  private def historyDirectories(fixture: Fixture) = ZIO.attemptBlocking {
    val history = fixture.state.resolve("grok-history")
    if Files.isDirectory(history) then
      val children = Files.list(history)
      try children.toList
      finally children.close()
    else java.util.List.of[Path]()
  }.orDie

  private val legacyId = SessionId("legacy")

  private val original =
    """|[models]
       |default = "grok-4.7-bedrock"
       |[mcp_servers.global]
       |command = "ambient"
       |""".stripMargin

  private def setup =
    for
      root    <- GrokHomeSpec.scratch
      fixture <- ZIO.attemptBlocking {
        val source = Files.writeString(root.resolve("config.toml"), original)
        val agent  = Files.writeString(root.resolve("fixture-agent"), script)
        Files.setPosixFilePermissions(agent, PosixFilePermissions.fromString("rwx------"))
        val old       = Files.createDirectories(root.resolve("host/.grok/sessions/%2Ffixture/legacy"))
        val untouched = Files.writeString(old.resolve("updates.jsonl"), "untouched")
        (source, agent, untouched)
      }.orDie
      (source, executable, legacy) = fixture
      workspace <- ZIO.fromEither(Workspace.from(root.toString))
      calls     <- Ref.make(Chunk.empty[SpawnedAt])
      released  <- Queue.unbounded[Unit]
    yield Fixture(workspace, root.resolve("state"), source, executable, legacy, calls, released)

  private def server(
      fixture: Fixture,
      transport: GrokTransport,
      timeout: GrokIdleTimeout = GrokIdleTimeout.default,
  ) =
    val inherited = Map(
      "GROK_HOME"        -> fixture.workspace.path.resolve("host/.grok").toString,
      "GROK_CONFIG_PATH" -> fixture.source.toString,
    )
    val disk            = GrokHome.live(fixture.source, fixture.state)
    val homes: GrokHome = new:
      def reserve                                          = disk.reserve
      def resumable(history: UUID, session: GrokSessionId) = disk.resumable(history, session)
      def remove(history: UUID)                            = disk.remove(history)
      def open(history: UUID) = ZIO.addFinalizer(fixture.released.offer(())) *> disk.open(history)
    for
      config   <- ZIO.fromEither(GrokConfig.make(fixture.agent.toString, transport, GrokApproval.Ask, None, timeout))
      index    <- SessionIndex.file(fixture.index)
      launcher <- ZIO.service[ProcessGroupLauncher].provideLayer(SystemPerlProcessGroup.layer)
      child   = Spawner.withEnv(launcher, ZIO.succeed(inherited))
      spawner = new Spawner:
        def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path) =
          fixture.calls.update(_ :+ SpawnedAt(args, home)) *> child.spawn(command, args, cwd, home)
      harness <- GrokHarness.make(
        config,
        spawner,
        AcpOpen.live(config, spawner),
        mcp = McpPolicy(Chunk(McpGrant("histos", None))),
        sandbox = ShellSandbox.missing,
        homes = homes,
      )
      terret <- Terret.make(
        harness,
        TerretConfig(PermissionPolicy.Closed, Some(fixture.workspace)),
        Hooks.identity,
        index = index,
      )
    yield terret

  private val neverSentScript =
    """|#!/bin/sh
       |set -eu
       |id="provider-$$"
       |while IFS= read -r line; do
       |  case "$line" in
       |    *'"method":"initialize"'*)
       |      printf '%s\n' '{"jsonrpc":"2.0","id":1,"result":{"protocolVersion":1}}' ;;
       |    *'"method":"session/new"'*)
       |      printf '{"jsonrpc":"2.0","id":2,"result":{"sessionId":"%s"}}\n' "$id" ;;
       |    *'"method":"session/load"'*)
       |      printf '%s\n' '{"jsonrpc":"2.0","id":2,"error":{"code":-32603,"message":"Path not found"}}' ;;
       |    *'"method":"session/prompt"'*"$id"*)
       |      /usr/bin/grep -q "$id" "$GROK_HOME/../../sessions.json"
       |      printf '%s\n' '{"jsonrpc":"2.0","method":"session/update","params":{"update":{"sessionUpdate":"agent_message_chunk","content":{"type":"text","text":"checkpointed before prompt"}}}}'
       |      printf '%s\n' '{"jsonrpc":"2.0","id":3,"result":{"stopReason":"end_turn"}}' ;;
       |  esac
       |done
       |""".stripMargin

  private val script =
    """|#!/bin/sh
       |set -eu
       |test -z "${GROK_CONFIG_PATH-}"
       |test -f "$GROK_HOME/config.toml"
       |if [ -L "$GROK_HOME/sessions" ]; then exit 93; fi
       |/usr/bin/grep -q '^\[models\]' "$GROK_HOME/config.toml"
       |if /usr/bin/grep -q 'mcp_servers' "$GROK_HOME/config.toml"; then exit 91; fi
       |
       |write_memory() {
       |  /bin/mkdir -p "$history"
       |  printf '{"info":{"id":"%s","cwd":"/fixture"}}\n' "$id" > "$history/summary.json"
       |  printf '%s\n' '{"update":{"sessionUpdate":"agent_message_chunk","content":{"type":"text","text":"memory from first turn"}}}' > "$history/updates.jsonl"
       |}
       |read_memory() {
       |  test -s "$history/summary.json" && /usr/bin/grep -q 'memory from first turn' "$history/updates.jsonl"
       |}
       |
       |if [ "$1" = '-p' ]; then
       |  id="$4"
       |  history="$GROK_HOME/sessions/%2Ffixture/$id"
       |  case "$3" in
       |    -s) write_memory ;;
       |    -r) read_memory; printf '%s\n' '{"type":"text","data":"memory from first turn"}' ;;
       |    *) exit 92 ;;
       |  esac
       |  printf '%s\n' '{"type":"end","stopReason":"end_turn"}'
       |  exit 0
       |fi
       |
       |id=disk-fixture
       |history="$GROK_HOME/sessions/%2Ffixture/$id"
       |while IFS= read -r line; do
       |  case "$line" in
       |    *'"method":"initialize"'*)
       |      printf '%s\n' '{"jsonrpc":"2.0","id":1,"result":{"protocolVersion":1}}' ;;
       |    *'"method":"session/new"'*)
       |      printf '%s\n' '{"jsonrpc":"2.0","id":2,"result":{"sessionId":"disk-fixture"}}' ;;
       |    *'"method":"session/load"'*'"sessionId":"disk-fixture"'*)
       |      if read_memory; then
       |        restored=yes
       |        printf '%s\n' '{"jsonrpc":"2.0","method":"session/update","params":{"sessionId":"disk-fixture","update":{"sessionUpdate":"agent_message_chunk","content":{"type":"text","text":"memory from first turn"}}}}'
       |        printf '%s\n' '{"jsonrpc":"2.0","id":2,"result":{}}'
       |      else
       |        printf '%s\n' '{"jsonrpc":"2.0","id":2,"error":{"code":-32603,"message":"Path not found"}}'
       |      fi ;;
       |    *'"method":"session/prompt"'*'park without history'*)
       |      printf '%s\n' '{"jsonrpc":"2.0","method":"session/update","params":{"sessionId":"disk-fixture","update":{"sessionUpdate":"plan","entries":[{"content":"prompt reached agent before persistence"}]}}}' ;;
       |    *'"method":"session/prompt"'*'persist then park'*)
       |      write_memory
       |      printf '%s\n' '{"jsonrpc":"2.0","method":"session/update","params":{"sessionId":"disk-fixture","update":{"sessionUpdate":"plan","entries":[{"content":"history persisted"}]}}}' ;;
       |    *'"method":"session/prompt"'*)
       |      if [ "${restored-}" != yes ]; then write_memory; fi
       |      printf '%s\n' '{"jsonrpc":"2.0","method":"session/update","params":{"sessionId":"disk-fixture","update":{"sessionUpdate":"agent_message_chunk","content":{"type":"text","text":"memory from first turn"}}}}'
       |      printf '%s\n' '{"jsonrpc":"2.0","id":3,"result":{"stopReason":"end_turn"}}' ;;
       |    *'"method":"session/cancel"'*) exit 0 ;;
       |  esac
       |done
       |""".stripMargin
end ResumeSpawnSpec
