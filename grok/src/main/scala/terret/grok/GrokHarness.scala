package terret.grok

import heddle.LinePipe
import terret.config.CommandBudget
import terret.event.{Event, ToolName, TurnOutcome}
import terret.harness.{Harness, HarnessFailure, ProtocolFault}
import terret.milestone.MilestoneSink
import terret.transcript.JournalBound
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy, SessionTools}
import terret.prompt.Prompt
import terret.session.{SessionId, SessionRow}
import terret.transcript.{Entry, Journal, Page, Retain, Transcript}
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.stream.{Take, ZStream}
import zio.{Chunk, Exit, IO, Promise, Queue, Random, Ref, Scope, Semaphore, UIO, ZIO, ZLayer}

import java.nio.file.Path
import java.util.UUID

final class GrokHarness private (
    config: GrokConfig,
    spawner: Spawner,
    acp: AcpOpen,
    scope: Scope,
    sessions: Ref[Map[SessionId, GrokHarness.Slot]],
    gates: Ref[Map[SessionId, Promise[HarnessFailure, Unit]]],
    journal: Journal,
    writeRoots: Chunk[Workspace],
    mcp: McpPolicy,
    catalog: McpCatalog,
    hosts: HostAllowlist,
    readRoots: Chunk[Workspace],
    files: FileRoots,
    sandboxes: SessionSandboxes,
    budget: CommandBudget,
    homes: GrokHome,
) extends Harness:

  def open(
      workspace: Workspace,
      ceiling: Ceiling,
      policy: PermissionPolicy,
      model: Option[ModelKey] = None,
      tools: SessionTools = SessionTools.Unset,
  ): IO[HarnessFailure, SessionId] =
    val chosen = grantsOf(tools)
    config.transport match
      case GrokTransport.Cli => openCli(workspace, ceiling, policy, model, chosen)
      case _                 => openAcp(workspace, ceiling, policy, model, chosen)

  def prompt(id: SessionId, prompt: Prompt): ZStream[Any, HarnessFailure, Event] =
    ZStream.unwrap {
      require(id).flatMap { slot =>
        for
          gate     <- Promise.make[HarnessFailure, Unit]
          finished <- Ref.make(false)
          _        <- gates.update(_.updated(id, gate))
        yield watched(id, slot, prompt, gate, finished).ensuring {
          gates.update { active =>
            if active.get(id).contains(gate) then active.removed(id) else active
          }
        }
      }
    }

  def resume(id: SessionId): ZStream[Any, HarnessFailure, Event] =
    ZStream.unwrap {
      require(id).flatMap { slot =>
        journal.isEmpty(id).flatMap { empty =>
          slot.pipe match
            case Some(pipe) if empty =>
              reload(id, slot, pipe).map(stream => Retain.coalesce(stream)(append(id, _)).tap(append(id, _)))
            case _ => journal.events(id).map(ZStream.fromChunk(_))
        }
      }
    }

  def transcript(id: SessionId): IO[HarnessFailure, Transcript] =
    require(id) *> journal.events(id).map(Transcript(id, _))

  def markTurn(id: SessionId, turn: Long): UIO[Unit] =
    journal.mark(id, turn)

  def follow(id: SessionId, after: Option[Long]): ZStream[Any, HarnessFailure, Entry] =
    ZStream.unwrap(require(id).as(journal.follow(id, after)))

  def page(id: SessionId, after: Option[Long]): IO[HarnessFailure, Page] =
    require(id) *> journal.page(id, after).flatMap {
      case Some(found) => ZIO.succeed(found)
      case None        => ZIO.fail(HarnessFailure.UnknownSession(id))
    }

  def note(id: SessionId, event: Event): UIO[Unit] =
    journal.append(id, event)

  def cancel(id: SessionId): IO[HarnessFailure, Unit] =
    require(id).flatMap { slot =>
      release(id, slot) *>
        ZIO.foreachDiscard(slot.pipe) { pipe =>
          pipe.write(Wire.notify("session/cancel", Json.Obj("sessionId" -> Json.Str(slot.grok.value)))).ignore
        }
    }

  /** The confinement a running helper was given. Empty when that call is not a live helper. */
  private[grok] def helperSeat(id: SessionId, callId: String): UIO[Option[Confinement]] =
    sessions.get.flatMap { rows =>
      rows.get(id) match
        case Some(slot) => slot.helpers.seat(callId)
        case None       => ZIO.succeed(None)
    }

  override def checkRetirement(id: SessionId): ZIO[Scope, HarnessFailure, Unit] =
    sessions.get.flatMap { rows =>
      ZIO.foreachDiscard(rows.get(id)) { slot =>
        slot.terminals.reserveRetirement.mapError(_ => HarnessFailure.Protocol(ProtocolFault.Refused))
      }
    }

  def retire(id: SessionId): UIO[Unit] =
    sessions.modify(rows => (rows.get(id), rows.removed(id))).flatMap { slot =>
      ZIO.foreachDiscard(slot) { held =>
        release(id, held) *> held.terminals.retireExited *> ZIO.foreachDiscard(held.pipe)(_.close) *>
          held.lifetime.close(Exit.unit)
      }
    } *> journal.retire(id)

  def close: UIO[Unit] =
    sessions.getAndSet(Map.empty).flatMap { rows =>
      ZIO.foreachDiscard(rows) { (id, slot) =>
        release(id, slot) *>
          slot.terminals.shutdown *>
          ZIO.foreachDiscard(slot.pipe) { pipe =>
            pipe.write(Wire.notify("session/cancel", Json.Obj("sessionId" -> Json.Str(slot.grok.value)))).ignore *>
              pipe.close
          } *> slot.lifetime.close(Exit.unit)
      }
    }

  override def grokHistory(id: SessionId): UIO[Option[UUID]] =
    sessions.get.map(_.get(id).flatMap(_.home.map(_.history)))

  private def prepareHome(history: GrokHome.History): ZIO[Scope, HarnessFailure, Option[GrokHome.Prepared]] =
    config.transport match
      case GrokTransport.AcpWebSocket                 => ZIO.none
      case GrokTransport.Cli | GrokTransport.AcpStdio =>
        homes
          .open(history)
          .tapError { error =>
            val diagnostic = error match
              case GrokHomeError.SourceMalformed(found) => found.message
              case GrokHomeError.SourceUnreadable | GrokHomeError.HomeUnavailable | GrokHomeError.HistoryUnavailable =>
                error.productPrefix
            ZIO.logWarning(s"Grok home preparation failed: $diagnostic")
          }
          .mapBoth(
            {
              case GrokHomeError.HistoryUnavailable => HarnessFailure.BadResume
              case GrokHomeError.SourceMalformed(_) => HarnessFailure.Protocol(ProtocolFault.Malformed)
              case GrokHomeError.SourceUnreadable | GrokHomeError.HomeUnavailable =>
                HarnessFailure.Protocol(ProtocolFault.Incomplete)
            },
            Some(_),
          )

  private def release(id: SessionId, slot: GrokHarness.Slot): UIO[Unit] =
    slot.hostCancel.set(true) *>
      slot.helpers.cancel *>
      gates.get.flatMap(open => ZIO.foreachDiscard(open.get(id))(_.succeed(())))

  private def openCli(
      workspace: Workspace,
      ceiling: Ceiling,
      policy: PermissionPolicy,
      model: Option[ModelKey],
      grants: McpPolicy,
  ): IO[HarnessFailure, SessionId] =
    sessionScope { lifetime =>
      for
        uuid <- Random.nextUUID
        id   <- ZIO
          .fromEither(SessionId.from(uuid.toString))
          .mapError(_ => HarnessFailure.Protocol(ProtocolFault.Incomplete))
        home       <- lifetime.extend(prepareHome(GrokHome.History.Fresh))
        network    <- hosts.load
        names      <- Ref.make(Map.empty[String, ToolName])
        refusals   <- Ref.make(Map.empty[String, String])
        printed    <- Ref.make(Map.empty[String, String])
        hostCancel <- Ref.make(false)
        helpers    <- Helpers.make
        loadGate   <- Semaphore.make(1)
        bound      <- bindSession(lifetime)
        _          <- journal.open(id)
        _          <- sessions.update(
          _.updated(
            id,
            GrokHarness.Slot
              .empty(
                workspace,
                ceiling,
                policy,
                names,
                refusals,
                printed,
                hostCancel,
                bound.sandbox,
                bound.terminals,
                helpers,
                id,
                lifetime,
                loadGate,
              )
              .copy(home = home, network = network, model = model, grants = grants),
          )
        )
      yield id
    }

  private def openAcp(
      workspace: Workspace,
      ceiling: Ceiling,
      policy: PermissionPolicy,
      model: Option[ModelKey],
      grants: McpPolicy,
  ): IO[HarnessFailure, SessionId] =
    sessionScope { lifetime =>
      for
        loaded <- catalog.load(workspace).mapError(_ => HarnessFailure.Protocol(ProtocolFault.Malformed))
        passed = grants.granted(loaded)
        network    <- hosts.load
        home       <- lifetime.extend(prepareHome(GrokHome.History.Fresh))
        pipe       <- lifetime.extend(acp.open(workspace, policy, ceiling, grants, network, model, home))
        result     <- handshake(pipe, workspace, passed).tapError(_ => pipe.close)
        id         <- ZIO.fromEither(AcpEvents.sessionId(result)).mapError(HarnessFailure.Protocol(_))
        names      <- Ref.make(Map.empty[String, ToolName])
        refusals   <- Ref.make(Map.empty[String, String])
        printed    <- Ref.make(Map.empty[String, String])
        hostCancel <- Ref.make(false)
        helpers    <- Helpers.make
        loadGate   <- Semaphore.make(1)
        bound      <- bindSession(lifetime)
        _          <- journal.open(id)
        _          <- sessions.update(
          _.updated(
            id,
            GrokHarness.Slot
              .empty(
                workspace,
                ceiling,
                policy,
                names,
                refusals,
                printed,
                hostCancel,
                bound.sandbox,
                bound.terminals,
                helpers,
                id,
                lifetime,
                loadGate,
              )
              .copy(
                pipe = Some(pipe),
                home = home,
                nextId = 3,
                mcpServers = passed,
                network = network,
                model = model,
                grants = grants,
              ),
          )
        )
      yield id
    }

  override def attach(row: SessionRow, policy: PermissionPolicy): IO[HarnessFailure, Unit] =
    val session = row.session
    sessions.get.flatMap { rows =>
      if rows.contains(session) then ZIO.unit
      else
        sessionScope { lifetime =>
          for
            home <- config.transport match
              case GrokTransport.AcpWebSocket                 => ZIO.none
              case GrokTransport.Cli | GrokTransport.AcpStdio =>
                ZIO.fromOption(row.grokHistory).orElseFail(HarnessFailure.BadResume).flatMap { id =>
                  lifetime.extend(prepareHome(GrokHome.History.Resume(id)))
                }
            network    <- hosts.load
            names      <- Ref.make(Map.empty[String, ToolName])
            refusals   <- Ref.make(Map.empty[String, String])
            printed    <- Ref.make(Map.empty[String, String])
            hostCancel <- Ref.make(false)
            helpers    <- Helpers.make
            loadGate   <- Semaphore.make(1)
            bound      <- bindSession(lifetime)
            _          <- journal.open(session)
            created    <- sessions.modify { current =>
              if current.contains(session) then (false, current)
              else
                val slot = GrokHarness.Slot
                  .empty(
                    row.workspace,
                    row.allow,
                    policy,
                    names,
                    refusals,
                    printed,
                    hostCancel,
                    bound.sandbox,
                    bound.terminals,
                    helpers,
                    session,
                    lifetime,
                    loadGate,
                  )
                  .copy(
                    prompted = true,
                    home = home,
                    network = network,
                    model = row.model,
                    grants = grantsOf(row.tools),
                  )
                (true, current.updated(session, slot))
            }
            _ <- lifetime.close(Exit.unit).unless(created)
          yield ()
        }
    }

  private def handshake(pipe: RpcPipe, workspace: Workspace, servers: Chunk[McpServer]): IO[HarnessFailure, Json] =
    for
      _      <- pipe.write(Wire.request(1, "initialize", AcpOpen.initialize))
      _      <- AcpTurn.await(pipe, 1)
      _      <- pipe.write(Wire.request(2, "session/new", AcpOpen.sessionNew(config, workspace, servers)))
      result <- AcpTurn.await(pipe, 2)
    yield result

  // The producer is what offers the end marker. Joining it from the consumer that marker
  // resumes deadlocks, so the scope only signals interruption and does not wait.
  private def watched(
      id: SessionId,
      slot: GrokHarness.Slot,
      prompt: Prompt,
      gate: Promise[HarnessFailure, Unit],
      finished: Ref[Boolean],
  ): ZStream[Any, HarnessFailure, Event] =
    ZStream.unwrapScoped {
      for
        queue <- Queue.unbounded[Take[HarnessFailure, Event]]
        fiber <- turnEvents(id, slot, prompt, gate)
          .runForeach { event =>
            ZIO.whenCase(event) { case Event.TurnFinished(_) => finished.set(true) } *>
              queue.offer(Take.single(event)).unit
          }
          .catchAllCause { cause =>
            slot.hostCancel.get.flatMap {
              case true  => ZIO.unit
              case false => queue.offer(Take.failCause(cause)).unit
            }
          }
          .ensuring {
            finished.get.zip(slot.hostCancel.get).flatMap { (done, cancelled) =>
              if !done && cancelled then
                val event = Event.TurnFinished(TurnOutcome.Cancelled)
                append(id, event) *> queue.offer(Take.single(event)).unit
              else ZIO.unit
            } *> queue.offer(Take.end)
          }
          .forkIn(slot.lifetime)
        _ <- ZIO.addFinalizer(fiber.interruptFork)
      yield ZStream.fromQueue(queue).flattenTake
    }

  private def turnEvents(
      id: SessionId,
      slot: GrokHarness.Slot,
      prompt: Prompt,
      gate: Promise[HarnessFailure, Unit],
  ): ZStream[Any, HarnessFailure, Event] =
    Retain
      .coalesce(turn(id, slot, prompt).interruptWhen(gate))(append(id, _))
      .tap(append(id, _))

  private def turn(id: SessionId, slot: GrokHarness.Slot, prompt: Prompt): ZStream[Any, HarnessFailure, Event] =
    config.transport match
      case GrokTransport.Cli => cliTurn(id, slot, prompt)
      case _                 =>
        slot.pipe match
          case Some(pipe) => acpTurn(id, prompt, pipe, slot)
          case None       => resumed(id, slot, prompt)

  private def cliTurn(id: SessionId, slot: GrokHarness.Slot, prompt: Prompt): ZStream[Any, HarnessFailure, Event] =
    ZStream.unwrapScoped {
      val argv =
        Launch.cli(
          config,
          slot.grok,
          prompt,
          slot.prompted,
          slot.policy,
          slot.ceiling,
          slot.grants,
          slot.network,
          slot.model,
        )
      for
        home    <- ZIO.fromOption(slot.home).orElseFail(HarnessFailure.Protocol(ProtocolFault.Incomplete))
        spawned <- ZIO.acquireRelease(spawner.spawn(argv.command, argv.args, slot.workspace, home.path))(_.destroy)
        _       <- markPrompted(id)
        _       <- Spawner.interruptOnClose(Spawner.drain(spawned.stderr))
        output  <- LineRpc.buffered(LinePipe.streams(spawned.stdout, spawned.stdin))
      yield CliTurn.events(output, spawned.exit, slot.hostCancel)
    }

  private def acpTurn(
      id: SessionId,
      prompt: Prompt,
      pipe: RpcPipe,
      slot: GrokHarness.Slot,
  ): ZStream[Any, HarnessFailure, Event] =
    ZStream.unwrap {
      nextId(id).map { number =>
        val expect = Json.Num(BigDecimal(number))
        ZStream.fromZIO(pipe.write(Wire.request(number, "session/prompt", promptBody(slot, prompt)))) *>
          AcpTurn.prompt(pipe, expect, scope(id, slot))
      }
    }

  private def resumed(
      id: SessionId,
      slot: GrokHarness.Slot,
      prompt: Prompt,
  ): ZStream[Any, HarnessFailure, Event] =
    ZStream.unwrap {
      slot.loadGate
        .withPermit {
          require(id).flatMap { current =>
            current.pipe match
              case Some(pipe) => ZIO.succeed((pipe, current))
              case None       => openResumed(id, current)
          }
        }
        .map { (pipe, ready) => acpTurn(id, prompt, pipe, ready) }
    }

  private def openResumed(id: SessionId, slot: GrokHarness.Slot): IO[HarnessFailure, (RpcPipe, GrokHarness.Slot)] =
    ZIO.uninterruptibleMask { restore =>
      for
        attempt <- slot.lifetime.fork
        opened  <- restore(attempt.extend(loadResumed(id, slot))).onExit {
          case Exit.Success(_) => ZIO.unit
          case failed          => attempt.close(failed)
        }
        (_, ready) = opened
        installed <- sessions.modify { rows =>
          if rows.contains(id) then (true, rows.updated(id, ready)) else (false, rows)
        }
        _ <- (attempt.close(Exit.unit) *> ZIO.fail(HarnessFailure.UnknownSession(id))).unless(installed)
      yield opened
    }

  private def loadResumed(
      id: SessionId,
      slot: GrokHarness.Slot,
  ): ZIO[Scope, HarnessFailure, (RpcPipe, GrokHarness.Slot)] =
    for
      loaded <- catalog.load(slot.workspace).mapError(_ => HarnessFailure.Protocol(ProtocolFault.Malformed))
      passed = slot.grants.granted(loaded)
      pipe <- acp.open(slot.workspace, slot.policy, slot.ceiling, slot.grants, slot.network, slot.model, slot.home)
      ready = slot.copy(pipe = Some(pipe), nextId = 3, mcpServers = passed)
      _ <- loadSession(id, pipe, ready)
    yield (pipe, ready)

  private def loadSession(id: SessionId, pipe: RpcPipe, slot: GrokHarness.Slot): IO[HarnessFailure, Unit] =
    for
      _ <- pipe.write(Wire.request(1, "initialize", AcpOpen.initialize))
      _ <- AcpTurn.await(pipe, 1)
      _ <- pipe.write(Wire.request(2, "session/load", loadBody(slot)))
      _ <- AcpTurn.load(pipe, Json.Num(BigDecimal(2)), scope(id, slot)).runDrain
    yield ()

  private def loadBody(slot: GrokHarness.Slot): Json =
    Json.Obj(
      "sessionId"  -> Json.Str(slot.grok.value),
      "cwd"        -> Json.Str(slot.workspace.path.toString),
      "mcpServers" -> McpServer.encodeAll(slot.mcpServers),
    )

  private def reload(
      id: SessionId,
      slot: GrokHarness.Slot,
      pipe: RpcPipe,
  ): ZIO[Any, HarnessFailure, ZStream[Any, HarnessFailure, Event]] =
    nextId(id).map { number =>
      val expect = Json.Num(BigDecimal(number))
      val body   = Json.Obj(
        "sessionId"  -> Json.Str(slot.grok.value),
        "cwd"        -> Json.Str(slot.workspace.path.toString),
        "mcpServers" -> McpServer.encodeAll(slot.mcpServers),
      )
      ZStream.fromZIO(pipe.write(Wire.request(number, "session/load", body))) *>
        AcpTurn.load(pipe, expect, scope(id, slot))
    }

  private def promptBody(slot: GrokHarness.Slot, prompt: Prompt): Json =
    Json.Obj(
      "sessionId" -> Json.Str(slot.grok.value),
      "prompt"    -> Json.Arr(Json.Obj("type" -> Json.Str("text"), "text" -> Json.Str(prompt.text))),
    )

  private def nextId(id: SessionId): IO[HarnessFailure, Int] =
    sessions
      .modify { rows =>
        rows.get(id) match
          case None       => (Left(HarnessFailure.UnknownSession(id)), rows)
          case Some(slot) => (Right(slot.nextId), rows.updated(id, slot.copy(nextId = slot.nextId + 1)))
      }
      .flatMap(ZIO.fromEither)

  private def markPrompted(id: SessionId): UIO[Unit] =
    sessions.update { rows =>
      rows.get(id) match
        case None       => rows
        case Some(slot) => rows.updated(id, slot.copy(prompted = true))
    }

  private def scope(id: SessionId, slot: GrokHarness.Slot): AcpTurn.Scope =
    AcpTurn.Scope(
      slot.policy,
      slot.ceiling,
      slot.workspace,
      readRoots,
      writeRoots,
      files,
      slot.names,
      slot.refusals,
      slot.printed,
      slot.hostCancel,
      McpAccess(slot.grants, slot.mcpServers.map(_.server).toSet),
      slot.network,
      slot.sandbox,
      slot.terminals,
      budget,
      slot.helpers,
      event => journal.append(id, event),
    )

  private def sessionScope[A](use: Scope.Closeable => IO[HarnessFailure, A]): IO[HarnessFailure, A] =
    ZIO.uninterruptibleMask { restore =>
      scope.fork.flatMap { lifetime =>
        restore(use(lifetime)).onExit {
          case Exit.Success(_) => ZIO.unit
          case failed          => lifetime.close(failed)
        }
      }
    }

  private def bindSession(lifetime: Scope): IO[HarnessFailure, SessionBound] =
    lifetime.extend(sandboxes.open).mapError(sandboxOpened).tap { bound =>
      // Shutdown is registered after the temp directory, so a scope close kills commands before removing it.
      lifetime.addFinalizer(bound.terminals.shutdown)
    }

  private def sandboxOpened(error: SandboxError): HarnessFailure =
    error match
      case SandboxError.Unavailable | SandboxError.BadPath(_) | SandboxError.Rejected | SandboxError.TooLarge |
          SandboxError.TimedOut =>
        HarnessFailure.Protocol(ProtocolFault.Incomplete)

  private def grantsOf(tools: SessionTools): McpPolicy =
    tools match
      case SessionTools.Unset          => mcp
      case SessionTools.Chosen(grants) => McpPolicy(grants.map(grant => McpGrant(grant.server, grant.tools)))

  private def append(id: SessionId, event: Event): UIO[Unit] =
    journal.append(id, event)

  private def require(id: SessionId): IO[HarnessFailure, GrokHarness.Slot] =
    sessions.get.map(_.get(id)).flatMap {
      case Some(slot) => ZIO.succeed(slot)
      case None       => ZIO.fail(HarnessFailure.UnknownSession(id))
    }
end GrokHarness

object GrokHarness:
  private[grok] final case class Slot(
      workspace: Workspace,
      ceiling: Ceiling,
      policy: PermissionPolicy,
      prompted: Boolean,
      pipe: Option[RpcPipe],
      nextId: Int,
      names: Ref[Map[String, ToolName]],
      refusals: Ref[Map[String, String]],
      printed: Ref[Map[String, String]],
      hostCancel: Ref[Boolean],
      sandbox: ShellSandbox,
      terminals: ShellTerminals,
      helpers: Helpers,
      grok: SessionId,
      lifetime: Scope.Closeable,
      loadGate: Semaphore,
      home: Option[GrokHome.Prepared] = None,
      mcpServers: Chunk[McpServer] = Chunk.empty,
      network: NetworkPolicy = NetworkPolicy.empty,
      model: Option[ModelKey] = None,
      grants: McpPolicy = McpPolicy.empty,
  )

  private[grok] object Slot:
    def empty(
        workspace: Workspace,
        ceiling: Ceiling,
        policy: PermissionPolicy,
        names: Ref[Map[String, ToolName]],
        refusals: Ref[Map[String, String]],
        printed: Ref[Map[String, String]],
        hostCancel: Ref[Boolean],
        sandbox: ShellSandbox,
        terminals: ShellTerminals,
        helpers: Helpers,
        grok: SessionId,
        lifetime: Scope.Closeable,
        loadGate: Semaphore,
    ): Slot =
      Slot(
        workspace,
        ceiling,
        policy,
        prompted = false,
        pipe = None,
        nextId = 1,
        names,
        refusals,
        printed,
        hostCancel,
        sandbox = sandbox,
        terminals = terminals,
        helpers = helpers,
        grok = grok,
        lifetime = lifetime,
        loadGate = loadGate,
      )

  def make(
      config: GrokConfig,
      spawner: Spawner,
      acp: AcpOpen,
      writeRoots: Chunk[Workspace] = Chunk.empty,
      mcp: McpPolicy = McpPolicy.empty,
      catalog: McpCatalog = McpCatalog.empty,
      hosts: HostAllowlist = HostAllowlist.closed,
      milestones: MilestoneSink = MilestoneSink.discard,
      journalBound: JournalBound = JournalBound.default,
      readRoots: Chunk[Workspace] = Chunk.empty,
      files: FileRoots = FileRoots.live,
      sandbox: ShellSandbox,
      denials: SandboxLog = SandboxLog.quiet,
      budget: CommandBudget = CommandBudget.default,
      homes: GrokHome,
  ): ZIO[Scope, Nothing, GrokHarness] =
    build(
      config,
      spawner,
      acp,
      SessionSandboxes.shared(sandbox, denials, budget),
      writeRoots,
      mcp,
      catalog,
      hosts,
      milestones,
      journalBound,
      readRoots,
      files,
      budget,
      homes,
    )

  private[grok] def build(
      config: GrokConfig,
      spawner: Spawner,
      acp: AcpOpen,
      sandboxes: SessionSandboxes,
      writeRoots: Chunk[Workspace] = Chunk.empty,
      mcp: McpPolicy = McpPolicy.empty,
      catalog: McpCatalog = McpCatalog.empty,
      hosts: HostAllowlist = HostAllowlist.closed,
      milestones: MilestoneSink = MilestoneSink.discard,
      journalBound: JournalBound = JournalBound.default,
      readRoots: Chunk[Workspace] = Chunk.empty,
      files: FileRoots = FileRoots.live,
      budget: CommandBudget = CommandBudget.default,
      homes: GrokHome,
  ): ZIO[Scope, Nothing, GrokHarness] =
    for
      scope    <- ZIO.scope
      sessions <- Ref.make(Map.empty[SessionId, Slot])
      gates    <- Ref.make(Map.empty[SessionId, Promise[HarnessFailure, Unit]])
      journal  <- Journal.make(milestones, journalBound)
      harness = GrokHarness(
        config,
        spawner,
        acp,
        scope,
        sessions,
        gates,
        journal,
        writeRoots,
        mcp,
        catalog,
        hosts,
        readRoots,
        files,
        sandboxes,
        budget,
        homes,
      )
      _ <- ZIO.addFinalizer(harness.close)
    yield harness

  def layer(
      config: GrokConfig,
      writeRoots: Chunk[Workspace] = Chunk.empty,
      mcp: McpPolicy = McpPolicy.empty,
      catalog: McpCatalog = McpCatalog.live,
      network: NetworkPolicy = NetworkPolicy.empty,
      milestones: MilestoneSink = MilestoneSink.discard,
      journal: JournalBound = JournalBound.default,
      readRoots: Chunk[Workspace] = Chunk.empty,
      root: Option[Workspace] = None,
      budget: CommandBudget = CommandBudget.default,
      worktreeRoot: Option[Path] = None,
  ): ZLayer[Scope & GrokHome, SandboxError, Harness] =
    val services = ZLayer.succeed(config) ++ Spawner.layer
    (services ++ (services >>> AcpOpen.layer) ++ ZLayer.service[GrokHome]) >>> ZLayer.scoped {
      for
        acp     <- ZIO.service[AcpOpen]
        spawner <- ZIO.service[Spawner]
        homes   <- ZIO.service[GrokHome]
        denials <- SandboxLog.spawn
        harness <- build(
          config,
          spawner,
          acp,
          SessionSandboxes.fresh(FileRoots.home, root.map(_.path), denials, budget, worktreeRoot = worktreeRoot),
          writeRoots,
          mcp,
          catalog,
          HostAllowlist.fixed(network),
          milestones,
          journal,
          readRoots,
          budget = budget,
          homes = homes,
        )
      yield harness: Harness
    }
end GrokHarness
