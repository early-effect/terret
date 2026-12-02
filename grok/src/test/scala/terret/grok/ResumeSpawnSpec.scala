package terret.grok

import terret.Terret
import terret.config.TerretConfig
import terret.error.TerretError
import terret.event.{Event, TurnOutcome}
import terret.hooks.Hooks
import terret.permission.{Ceiling, PermissionPolicy, SessionTools}
import terret.prompt.Prompt
import terret.session.{SessionId, SessionIndex, SessionRow}
import terret.workspace.Workspace
import zio.test.*
import zio.{Chunk, Queue, Ref, ZIO, durationInt}

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}
object ResumeSpawnSpec extends ZIOSpecDefault:
  def spec = suite("resume spawn")(
    restart(GrokTransport.Cli),
    restart(GrokTransport.AcpStdio),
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
          gone     <- ZIO.attemptBlocking(all.forall(call => !Files.exists(call.home))).orDie
        yield assertTrue(
          initial == Chunk(Event.Assistant("memory from first turn"), Event.TurnFinished(TurnOutcome.Completed)),
          replayed == initial,
          retained == before,
          next == initial,
          after.events.map(_.event) == next,
          first.size == 1,
          second.size == 2,
          all.map(_.home).distinct.size == 3,
          gone,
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
        yield assertTrue(failed.isLeft, seen.length == 1, gone)
      }
    },
    test("shutdown kills a CLI child parked in stdout and removes its isolated home") {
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
          session <- terret.open(fixture.workspace)
          _       <- terret.start(session.id, Prompt("park"))
          ready   <- terret.follow(session.id, None).map(_.event).collect { case plan: Event.Plan => plan }.runHead
          _       <- terret.shutdown
          seen    <- fixture.calls.get
          gone    <- ZIO.attemptBlocking(seen.forall(call => !Files.exists(call.home))).orDie
        yield assertTrue(ready.nonEmpty, seen.length == 1, gone)
      }
    } @@ TestAspect.withLiveClock @@ TestAspect.timeout(10.seconds),
    test("legacy rows are rejected before launching either local transport") {
      ZIO.scoped {
        for
          fixture <- setup
          index   <- SessionIndex.file(fixture.index)
          legacy = SessionRow(legacyId, fixture.workspace, Ceiling.closed, None, SessionTools.Unset)
          _       <- index.save(legacy)
          results <- ZIO.foreach(Chunk(GrokTransport.Cli, GrokTransport.AcpStdio)) { transport =>
            ZIO.scoped(
              server(fixture, transport).flatMap(_.open(fixture.workspace, resume = Some(legacyId.value))).either
            )
          }
          seen <- fixture.calls.get
          old  <- ZIO.attemptBlocking(Files.readString(fixture.legacy)).orDie
        yield assertTrue(results.forall(_ == Left(TerretError.BadResume)), seen.isEmpty, old == "untouched")
      }
    },
  )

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
          oldGone <- ZIO.attemptBlocking(before.forall(call => !Files.exists(call.home))).orDie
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
          after <- fixture.calls.get
          index <- SessionIndex.file(fixture.index)
          row   <- index.get(id)
          proof <- ZIO.attemptBlocking {
            val stores = row.flatMap(_.grokHistory).map { token =>
              fixture.state.resolve("grok-history").resolve(token.toString).resolve("%2Ffixture").resolve(id.value)
            }
            (
              after.forall(call => !Files.exists(call.home)),
              stores.exists { store =>
                Files.isRegularFile(store.resolve("summary.json")) &&
                Files.readString(store.resolve("updates.jsonl")).contains("memory from first turn")
              },
              Files.readString(fixture.legacy),
              Files.readString(fixture.source),
            )
          }.orDie
          (newGone, diskPresent, old, source) = proof
        yield assertTrue(
          id == selected,
          row.exists(_.tools == SessionTools.refused),
          created.contains(Event.TurnFinished(TurnOutcome.Completed)),
          resumed == Chunk(Event.Assistant("memory from first turn"), Event.TurnFinished(TurnOutcome.Completed)),
          oldGone && newGone && diskPresent,
          before.length == 1 && attached == before && after.length == 2,
          after.map(_.home).distinct.length == 2,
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
      def open(history: GrokHome.History) = ZIO.addFinalizer(fixture.released.offer(())) *> disk.open(history)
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

  private val script =
    """|#!/bin/sh
       |set -eu
       |test -z "${GROK_CONFIG_PATH-}"
       |test -L "$GROK_HOME/sessions"
       |test -f "$GROK_HOME/config.toml"
       |/usr/bin/grep -q '^\[models\]' "$GROK_HOME/config.toml"
       |if /usr/bin/grep -q 'mcp_servers' "$GROK_HOME/config.toml"; then exit 91; fi
       |
       |write_memory() {
       |  /bin/mkdir -p "$history"
       |  printf '{"info":{"id":"%s","cwd":"/fixture"}}\n' "$id" > "$history/summary.json"
       |  printf '%s\n' '{"update":{"sessionUpdate":"agent_message_chunk","content":{"type":"text","text":"memory from first turn"}}}' > "$history/updates.jsonl"
       |}
       |read_memory() {
       |  test -s "$history/summary.json"
       |  /usr/bin/grep -q 'memory from first turn' "$history/updates.jsonl"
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
       |      read_memory
       |      restored=yes
       |      printf '%s\n' '{"jsonrpc":"2.0","method":"session/update","params":{"sessionId":"disk-fixture","update":{"sessionUpdate":"agent_message_chunk","content":{"type":"text","text":"memory from first turn"}}}}'
       |      printf '%s\n' '{"jsonrpc":"2.0","id":2,"result":{}}' ;;
       |    *'"method":"session/prompt"'*)
       |      if [ "${restored-}" != yes ]; then write_memory; fi
       |      printf '%s\n' '{"jsonrpc":"2.0","method":"session/update","params":{"sessionId":"disk-fixture","update":{"sessionUpdate":"agent_message_chunk","content":{"type":"text","text":"memory from first turn"}}}}'
       |      printf '%s\n' '{"jsonrpc":"2.0","id":3,"result":{"stopReason":"end_turn"}}' ;;
       |    *'"method":"session/cancel"'*) exit 0 ;;
       |  esac
       |done
       |""".stripMargin
end ResumeSpawnSpec
