package terret.grok

import terret.config.CommandBudget
import terret.event.{Event, ToolName, TurnOutcome}
import terret.harness.{Harness, HarnessFailure, ProtocolFault, SetupPhase}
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
import zio.{
  Chunk,
  ExecutionStrategy,
  Exit,
  IO,
  Promise,
  Queue,
  Random,
  Ref,
  Scope,
  Semaphore,
  UIO,
  ZIO,
  ZLayer,
  durationInt,
}

import java.nio.file.Path
import java.util.UUID

final class GrokHarness private (
    config: GrokConfig,
    spawner: Spawner,
    acp: AcpOpen,
    lifetime: Scope.Closeable,
    sessions: Ref[Option[Map[SessionId, GrokHarness.Slot]]],
    stopped: Promise[Nothing, Unit],
    registration: Semaphore,
    journal: Journal,
    journalBound: JournalBound,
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
    ZStream.unwrap(require(id).map(slot => watched(id, slot, prompt)))

  def resume(id: SessionId): ZStream[Any, HarnessFailure, Event] =
    ZStream.fromZIO {
      require(id).flatMap { slot =>
        config.transport match
          case GrokTransport.Cli                                   => journal.events(id)
          case GrokTransport.AcpStdio | GrokTransport.AcpWebSocket =>
            inSession(slot.workers) {
              slot.serial.withPermit {
                require(id) *> replay(id, slot).ensuring(armIdle(slot)) *> journal.events(id)
              }
            }
      }
    }.flattenChunks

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
    require(id).flatMap(requestCancel)

  /** The confinement a running helper was given. Empty when that call is not a live helper. */
  private[grok] def helperSeat(id: SessionId, callId: String): UIO[Option[Confinement]] =
    lookup(id).flatMap {
      case Some(slot) => slot.helpers.seat(callId)
      case None       => ZIO.none
    }

  override def checkRetirement(id: SessionId): ZIO[Scope, HarnessFailure, Unit] =
    lookup(id).flatMap { slot =>
      ZIO.foreachDiscard(slot)(
        _.terminals.reserveRetirement.mapError(_ => HarnessFailure.Protocol(ProtocolFault.Refused))
      )
    }

  def retire(id: SessionId): UIO[Unit] =
    registration.withPermit {
      sessions.modify(rows => (rows.flatMap(_.get(id)), rows.map(_.removed(id)))).flatMap { slot =>
        ZIO.foreachDiscard(slot) { held =>
          (requestCancel(held) *> held.helpers.cancel *> held.terminals.retireExited)
            .ensuring(held.lifetime.close(Exit.unit))
        }
      } *> journal.retire(id)
    }.uninterruptible

  def close: UIO[Unit] =
    sessions
      .getAndSet(None)
      .flatMap {
        case None       => stopped.await
        case Some(rows) =>
          ZIO
            .foreachDiscard(rows.values)(slot => requestCancel(slot) *> slot.helpers.cancel)
            .ensuring(lifetime.close(Exit.unit))
            .ensuring(registration.withPermit(ZIO.unit))
            .ensuring(stopped.succeed(()))
      }
      .uninterruptible

  override def grokHistory(id: SessionId): UIO[Option[UUID]] =
    lookup(id).map(_.flatMap(_.history))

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

  private def requestCancel(slot: GrokHarness.Slot): UIO[Unit] =
    slot.operations.get.flatMap { pending =>
      ZIO.foreachDiscard(pending.headOption)(op => op.cancelled.set(true) *> op.stop.succeed(()))
    }.uninterruptible

  private def openCli(
      workspace: Workspace,
      ceiling: Ceiling,
      policy: PermissionPolicy,
      model: Option[ModelKey],
      grants: McpPolicy,
  ): IO[HarnessFailure, SessionId] =
    sessionScope { scopes =>
      for
        uuid <- Random.nextUUID
        id   <- ZIO
          .fromEither(SessionId.from(uuid.toString))
          .mapError(_ => HarnessFailure.Protocol(ProtocolFault.Incomplete))
        home <- ZIO.scoped(prepareHome(GrokHome.History.Fresh))
        row = SessionRow(id, workspace, ceiling, model, SessionTools.Unset, home.map(_.history))
        network <- hosts.load
        slot    <- makeSlot(scopes, row, policy, grants, GrokHarness.CliStart.Fresh, network)
      yield slot
    }(slot => publish(slot.grok, slot).as(slot.grok))

  private def openAcp(
      workspace: Workspace,
      ceiling: Ceiling,
      policy: PermissionPolicy,
      model: Option[ModelKey],
      grants: McpPolicy,
  ): IO[HarnessFailure, SessionId] =
    sessionScope { scopes =>
      for
        generationScope <- scopes.resources.fork
        servers         <- serversFor(workspace, grants)
        network         <- hosts.load
        home            <- generationScope.extend(prepareHome(GrokHome.History.Fresh))
        pipe            <- generationScope.extend(acp.open(workspace, policy, ceiling, grants, network, model, home))
        result          <- handshake(pipe, workspace, servers)
        id              <- ZIO.fromEither(AcpEvents.sessionId(result)).mapError(HarnessFailure.Protocol(_))
        row = SessionRow(id, workspace, ceiling, model, SessionTools.Unset, home.map(_.history))
        slot       <- makeSlot(scopes, row, policy, grants, GrokHarness.CliStart.Fresh, network)
        generation <- makeGeneration(generationScope, pipe, servers)
        _          <- slot.acp.set(GrokHarness.AcpState.Ready(generation))
        _          <- armIdle(slot)
      yield slot
    }(slot => publish(slot.grok, slot).as(slot.grok))

  override def attach(row: SessionRow, policy: PermissionPolicy): IO[HarnessFailure, Unit] =
    lookup(row.session).flatMap {
      case Some(_) => ZIO.unit
      case None    =>
        sessionScope { scopes =>
          for
            _ <- config.transport match
              case GrokTransport.AcpWebSocket                 => ZIO.unit
              case GrokTransport.Cli | GrokTransport.AcpStdio =>
                ZIO.fail(HarnessFailure.BadResume).when(row.grokHistory.isEmpty).unit
            network <- hosts.load
            slot    <- makeSlot(scopes, row, policy, grantsOf(row.tools), GrokHarness.CliStart.Resume, network)
          yield slot
        } { slot =>
          register(row.session, slot).flatMap(won => slot.lifetime.close(Exit.unit).unless(won).unit)
        }
    }

  private def makeSlot(
      scopes: GrokHarness.SessionScopes,
      row: SessionRow,
      policy: PermissionPolicy,
      grants: McpPolicy,
      start: GrokHarness.CliStart,
      network: NetworkPolicy,
  ): IO[HarnessFailure, GrokHarness.Slot] =
    for
      bound      <- bindSession(scopes.resources)
      helpers    <- Helpers.make
      names      <- Ref.make(Map.empty[String, ToolName])
      refusals   <- Ref.make(Map.empty[String, String])
      printed    <- Ref.make(Map.empty[String, String])
      cliStart   <- Ref.make(start)
      serial     <- Semaphore.make(1)
      acpState   <- Ref.make[GrokHarness.AcpState](GrokHarness.AcpState.Dormant)
      operations <- Ref.make(List.empty[GrokHarness.Operation])
    yield GrokHarness.Slot(
      row.workspace,
      row.allow,
      policy,
      names,
      refusals,
      printed,
      bound,
      helpers,
      row.session,
      scopes,
      serial,
      row.grokHistory,
      cliStart,
      acpState,
      operations,
      network,
      row.model,
      grants,
    )

  private def publish(id: SessionId, slot: GrokHarness.Slot): IO[HarnessFailure, Unit] =
    register(id, slot).flatMap(won => ZIO.fail(HarnessFailure.Protocol(ProtocolFault.Incomplete)).unless(won).unit)

  private def register(id: SessionId, slot: GrokHarness.Slot): IO[HarnessFailure, Boolean] =
    registration.withPermit {
      journal.open(id) *> sessions
        .modify {
          case None                            => (Left(HarnessFailure.Cancelled), None)
          case Some(rows) if rows.contains(id) => (Right(false), Some(rows))
          case Some(rows)                      => (Right(true), Some(rows.updated(id, slot)))
        }
        .flatMap(ZIO.fromEither)
    }

  private def serversFor(workspace: Workspace, grants: McpPolicy): IO[HarnessFailure, Chunk[McpServer]] =
    catalog.load(workspace).map(grants.granted).mapError(_ => HarnessFailure.Protocol(ProtocolFault.Malformed))

  private def initialize(pipe: RpcPipe): IO[HarnessFailure, Unit] =
    AcpTurn.setup(SetupPhase.Handshake) {
      pipe.write(Wire.request(1, "initialize", AcpOpen.initialize)) *> AcpTurn.await(pipe, 1).unit
    }

  private def handshake(pipe: RpcPipe, workspace: Workspace, servers: Chunk[McpServer]): IO[HarnessFailure, Json] =
    initialize(pipe) *> AcpTurn.setup(SetupPhase.OpenSession) {
      pipe
        .write(Wire.request(2, "session/new", AcpOpen.sessionNew(config, workspace, servers))) *> AcpTurn.await(pipe, 2)
    }

  private def watched(id: SessionId, slot: GrokHarness.Slot, prompt: Prompt): ZStream[Any, HarnessFailure, Event] =
    ZStream.unwrapScoped {
      for
        queue     <- Queue.unbounded[Take[HarnessFailure, Event]]
        stop      <- Promise.make[HarnessFailure, Unit]
        cancelled <- Ref.make(false)
        active    <- Ref.make(Option.empty[GrokHarness.Generation])
        operation = GrokHarness.Operation(stop, cancelled, active)
        _ <- ZIO.acquireRelease(slot.operations.update(operation :: _))(_ =>
          slot.operations.update(_.filterNot(_ == operation))
        )
        fiber <- slot.serial
          .withPermit {
            require(id) *> produce(id, slot, prompt, operation, queue)
          }
          .catchAllCause(cause => queue.offer(Take.failCause(cause)).unit)
          .ensuring(queue.offer(Take.end))
          .interruptible
          .forkIn(slot.workers)
        _ <- ZIO.addFinalizer(fiber.interruptFork)
      yield ZStream.fromQueue(queue).flattenTake
    }

  private def produce(
      id: SessionId,
      slot: GrokHarness.Slot,
      prompt: Prompt,
      operation: GrokHarness.Operation,
      queue: Queue[Take[HarnessFailure, Event]],
  ): IO[HarnessFailure, Unit] =
    Ref.make(false).flatMap { finished =>
      val events = ZStream.unwrap(operation.cancelled.get.map { cancelled =>
        if cancelled then ZStream.empty else turn(id, slot, prompt, operation).interruptWhen(operation.stop)
      })
      Retain
        .coalesce(events)(append(id, _))
        .tap(append(id, _))
        .runForeach { event =>
          ZIO.whenCase(event) { case Event.TurnFinished(_) => finished.set(true) } *>
            queue.offer(Take.single(event)).unit
        }
        .onExit { exit =>
          finished.get
            .zip(operation.cancelled.get)
            .flatMap { (done, cancelled) =>
              if done then ZIO.unit
              else if cancelled then
                val event = Event.TurnFinished(TurnOutcome.Cancelled)
                slot.helpers.cancel *> closeActive(id, slot, operation, GrokHarness.Stop.Cancel) *>
                  append(id, event) *> queue.offer(Take.single(event)).unit
              else if exit.isFailure then closeActive(id, slot, operation, GrokHarness.Stop.Discard)
              else ZIO.unit
            }
            .ensuring(armIdle(slot))
        }
        .catchAllCause(cause => ZIO.unlessZIO(operation.cancelled.get)(ZIO.failCause(cause)).unit)
    }

  private def closeActive(
      id: SessionId,
      slot: GrokHarness.Slot,
      operation: GrokHarness.Operation,
      stop: GrokHarness.Stop,
  ): UIO[Unit] =
    operation.active.getAndSet(None).flatMap { held =>
      ZIO.foreachDiscard(held) { generation =>
        val notify = stop match
          case GrokHarness.Stop.Discard => ZIO.unit
          case GrokHarness.Stop.Cancel  =>
            val frame = Wire.notify("session/cancel", Json.Obj("sessionId" -> Json.Str(slot.grok.value)))
            generation.pipe
              .write(frame)
              .ignore
              .timeout(1.second)
              .unit
              .interruptible
              .whenZIO(lookup(id).map(_.nonEmpty))
              .unit
        // ACP updates have no prompt ID. A stream cut short cannot share its pipe with the next turn.
        notify.ensuring(generation.lifetime.close(Exit.unit) *> slot.acp.set(GrokHarness.AcpState.Dormant))
      }
    }

  private def turn(
      id: SessionId,
      slot: GrokHarness.Slot,
      prompt: Prompt,
      operation: GrokHarness.Operation,
  ): ZStream[Any, HarnessFailure, Event] =
    config.transport match
      case GrokTransport.Cli                                   => cliTurn(slot, prompt, operation.cancelled)
      case GrokTransport.AcpStdio | GrokTransport.AcpWebSocket =>
        ZStream.unwrap {
          acquireAcp(id, slot, operation.cancelled, GrokHarness.Replay.Discard).flatMap { generation =>
            for
              number <- generation.nextId.getAndUpdate(_ + 1)
              _      <- operation.active.set(Some(generation))
            yield ZStream.fromZIO(
              generation.pipe.write(Wire.request(number, "session/prompt", promptBody(slot, prompt)))
            ) *>
              AcpTurn.prompt(
                generation.pipe,
                Json.Num(BigDecimal(number)),
                scope(id, slot, generation, operation.cancelled),
              )
          }
        }

  private def reopenHome(slot: GrokHarness.Slot): ZIO[Scope, HarnessFailure, Option[GrokHome.Prepared]] =
    config.transport match
      case GrokTransport.AcpWebSocket                 => ZIO.none
      case GrokTransport.Cli | GrokTransport.AcpStdio =>
        ZIO
          .fromOption(slot.history)
          .orElseFail(HarnessFailure.BadResume)
          .flatMap(history => prepareHome(GrokHome.History.Resume(history)))

  private def cliTurn(
      slot: GrokHarness.Slot,
      prompt: Prompt,
      cancelled: Ref[Boolean],
  ): ZStream[Any, HarnessFailure, Event] =
    ZStream.unwrapScoped {
      for
        start <- slot.cliStart.get
        argv = Launch.cli(
          config,
          slot.grok,
          prompt,
          start == GrokHarness.CliStart.Resume,
          slot.policy,
          slot.ceiling,
          slot.grants,
          slot.network,
          slot.model,
        )
        prepared <- reopenHome(slot)
        home     <- ZIO.fromOption(prepared).orElseFail(HarnessFailure.Protocol(ProtocolFault.Incomplete))
        output   <- LineRpc
          .cli(spawner.spawn(argv.command, argv.args, slot.workspace, home.path))
          .mapError(_ => HarnessFailure.Protocol(ProtocolFault.Incomplete))
        _ <- slot.cliStart.set(GrokHarness.CliStart.Resume)
      yield CliTurn.events(output, cancelled)
    }

  private def replay(id: SessionId, slot: GrokHarness.Slot): IO[HarnessFailure, Unit] =
    for
      empty     <- journal.isEmpty(id)
      cancelled <- Ref.make(false)
      mode = if empty then GrokHarness.Replay.Retain else GrokHarness.Replay.Discard
      generation <- acquireAcp(id, slot, cancelled, mode)
      _          <- ZIO.whenZIO(generation.loaded.get.map(loaded => empty && !loaded)) {
        generation.nextId.getAndUpdate(_ + 1).flatMap(load(id, slot, generation, _, cancelled, mode)).onExit {
          case Exit.Success(_) => ZIO.unit
          case failed          => generation.lifetime.close(failed) *> slot.acp.set(GrokHarness.AcpState.Dormant)
        }
      }
    yield ()

  private def acquireAcp(
      id: SessionId,
      slot: GrokHarness.Slot,
      cancelled: Ref[Boolean],
      replay: GrokHarness.Replay,
  ): IO[HarnessFailure, GrokHarness.Generation] =
    import GrokHarness.AcpState.*
    ZIO.uninterruptibleMask { restore =>
      slot.acp.get.flatMap {
        case Ready(generation)       => ZIO.succeed(generation)
        case Idle(generation, reset) => (reset.succeed(()) *> slot.acp.set(Ready(generation))).as(generation)
        case Dormant                 =>
          slot.scopes.resources.fork.flatMap { attempt =>
            restore(attempt.extend(loadResumed(id, slot, attempt, cancelled, replay)))
              .onExit {
                case Exit.Success(_) => ZIO.unit
                case failed          => attempt.close(failed)
              }
              .tap(generation => slot.acp.set(Ready(generation)))
          }
      }
    }

  private def loadResumed(
      id: SessionId,
      slot: GrokHarness.Slot,
      lifetime: Scope.Closeable,
      cancelled: Ref[Boolean],
      replay: GrokHarness.Replay,
  ): ZIO[Scope, HarnessFailure, GrokHarness.Generation] =
    for
      servers    <- serversFor(slot.workspace, slot.grants)
      home       <- reopenHome(slot)
      pipe       <- acp.open(slot.workspace, slot.policy, slot.ceiling, slot.grants, slot.network, slot.model, home)
      generation <- makeGeneration(lifetime, pipe, servers)
      _          <- initialize(pipe)
      _          <- load(id, slot, generation, 2, cancelled, replay)
    yield generation

  private def load(
      id: SessionId,
      slot: GrokHarness.Slot,
      generation: GrokHarness.Generation,
      number: Int,
      cancelled: Ref[Boolean],
      replay: GrokHarness.Replay,
  ): IO[HarnessFailure, Unit] =
    val body = Json.Obj(
      "sessionId"  -> Json.Str(slot.grok.value),
      "cwd"        -> Json.Str(slot.workspace.path.toString),
      "mcpServers" -> McpServer.encodeAll(generation.servers),
    )
    val context                           = scope(id, slot, generation, cancelled)
    def receive(note: Event => UIO[Unit]) =
      AcpTurn.load(generation.pipe, Json.Num(BigDecimal(number)), context.copy(note = note))
    val send     = generation.pipe.write(Wire.request(number, "session/load", body))
    val exchange = replay match
      case GrokHarness.Replay.Discard =>
        AcpTurn.setup(SetupPhase.RestoreSession)(send *> receive(_ => ZIO.unit).runDrain)
      case GrokHarness.Replay.Retain =>
        Ref.make(scala.collection.immutable.Queue.empty[Event]).flatMap { staged =>
          def stage(event: Event): UIO[Unit] = staged.update { events =>
            val added = events.enqueue(event)
            if added.size <= journalBound.limit then added else added.drop(1)
          }
          AcpTurn.setup(SetupPhase.RestoreSession)(send *> Retain.coalesce(receive(stage))(stage).runForeach(stage)) *>
            staged.get.flatMap(events => ZIO.foreachDiscard(events)(append(id, _))).uninterruptible
        }
    exchange *> generation.loaded.set(true)

  private def makeGeneration(lifetime: Scope.Closeable, pipe: RpcPipe, servers: Chunk[McpServer]) =
    for
      nextId <- Ref.make(3)
      loaded <- Ref.make(false)
    yield GrokHarness.Generation(lifetime, pipe, servers, nextId, loaded)

  private def armIdle(slot: GrokHarness.Slot): UIO[Unit] =
    import GrokHarness.AcpState.*
    config.transport match
      case GrokTransport.Cli | GrokTransport.AcpWebSocket => ZIO.unit
      case GrokTransport.AcpStdio                         =>
        slot.acp.get.flatMap {
          case Ready(generation) =>
            for
              reset <- Promise.make[Nothing, Unit]
              _     <- slot.acp.set(Idle(generation, reset))
              _     <- ZIO
                .sleep(config.idleTimeout.duration)
                .as(true)
                .raceFirst(reset.await.as(false))
                .flatMap(elapsed => expire(slot, reset).when(elapsed))
                .interruptible
                .forkIn(slot.workers)
            yield ()
          case Dormant | Idle(_, _) => ZIO.unit
        }.uninterruptible

  private def expire(slot: GrokHarness.Slot, reset: Promise[Nothing, Unit]): UIO[Unit] =
    import GrokHarness.AcpState.*
    slot.serial.withPermit {
      slot.acp.get.flatMap {
        case Idle(generation, current) if current == reset =>
          generation.lifetime.close(Exit.unit) *> slot.acp.set(Dormant)
        case Dormant | Ready(_) | Idle(_, _) => ZIO.unit
      }.uninterruptible
    }

  private def promptBody(slot: GrokHarness.Slot, prompt: Prompt): Json =
    Json.Obj(
      "sessionId" -> Json.Str(slot.grok.value),
      "prompt"    -> Json.Arr(Json.Obj("type" -> Json.Str("text"), "text" -> Json.Str(prompt.text))),
    )

  private def scope(
      id: SessionId,
      slot: GrokHarness.Slot,
      generation: GrokHarness.Generation,
      cancelled: Ref[Boolean],
  ): AcpTurn.Scope =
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
      cancelled,
      McpAccess(slot.grants, generation.servers.map(_.server).toSet),
      slot.network,
      slot.sandbox,
      slot.terminals,
      budget,
      slot.helpers,
      event => journal.append(id, event),
    )

  private def sessionScope[A, B](build: GrokHarness.SessionScopes => IO[HarnessFailure, A])(
      publish: A => IO[HarnessFailure, B]
  ): IO[HarnessFailure, B] =
    ZIO.uninterruptibleMask { restore =>
      ZIO.fail(HarnessFailure.Cancelled).whenZIO(sessions.get.map(_.isEmpty)) *>
        lifetime.forkWith(ExecutionStrategy.Sequential).flatMap { child =>
          val prepare = for
            resources <- child.fork
            workers   <- child.fork
            slot      <- restore(inSession(workers)(build(GrokHarness.SessionScopes(child, workers, resources))))
            result    <- publish(slot)
          yield result
          prepare.onExit {
            case Exit.Success(_) => ZIO.unit
            case failed          => child.close(failed)
          }
        }
    }

  private def inSession[A](lifetime: Scope)(use: IO[HarnessFailure, A]): IO[HarnessFailure, A] =
    Promise.make[Nothing, Unit].flatMap { start =>
      ZIO.acquireReleaseWith((start.await *> use).interruptible.forkIn(lifetime))(_.interrupt) { fiber =>
        start.succeed(()) *> fiber.join
      }
    }

  private def bindSession(lifetime: Scope): IO[HarnessFailure, SessionBound] =
    lifetime.forkWith(ExecutionStrategy.Sequential).flatMap { child =>
      child.extend(sandboxes.open).mapError(sandboxOpened).tap(bound => child.addFinalizer(bound.terminals.shutdown))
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

  private def lookup(id: SessionId): UIO[Option[GrokHarness.Slot]] =
    sessions.get.map(_.flatMap(_.get(id)))

  private def require(id: SessionId): IO[HarnessFailure, GrokHarness.Slot] =
    lookup(id).someOrFail(HarnessFailure.UnknownSession(id))
end GrokHarness

object GrokHarness:
  private enum CliStart:
    case Fresh, Resume

  private enum Replay:
    case Retain, Discard

  private enum Stop:
    case Cancel, Discard

  private enum AcpState:
    case Dormant
    case Ready(generation: Generation)
    case Idle(generation: Generation, reset: Promise[Nothing, Unit])

  private final case class Generation(
      lifetime: Scope.Closeable,
      pipe: RpcPipe,
      servers: Chunk[McpServer],
      nextId: Ref[Int],
      loaded: Ref[Boolean],
  )

  private final case class Operation(
      stop: Promise[HarnessFailure, Unit],
      cancelled: Ref[Boolean],
      active: Ref[Option[Generation]],
  )

  private final case class SessionScopes(lifetime: Scope.Closeable, workers: Scope, resources: Scope)

  private final case class Slot(
      workspace: Workspace,
      ceiling: Ceiling,
      policy: PermissionPolicy,
      names: Ref[Map[String, ToolName]],
      refusals: Ref[Map[String, String]],
      printed: Ref[Map[String, String]],
      bound: SessionBound,
      helpers: Helpers,
      grok: SessionId,
      scopes: SessionScopes,
      serial: Semaphore,
      history: Option[UUID],
      cliStart: Ref[CliStart],
      acp: Ref[AcpState],
      operations: Ref[List[Operation]],
      network: NetworkPolicy,
      model: Option[ModelKey],
      grants: McpPolicy,
  ):
    def lifetime: Scope.Closeable = scopes.lifetime
    def workers: Scope            = scopes.workers
    def sandbox: ShellSandbox     = bound.sandbox
    def terminals: ShellTerminals = bound.terminals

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
      lifetime     <- Scope.parallel
      sessions     <- Ref.make(Option(Map.empty[SessionId, Slot]))
      stopped      <- Promise.make[Nothing, Unit]
      registration <- Semaphore.make(1)
      journal      <- Journal.make(milestones, journalBound)
      harness = GrokHarness(
        config,
        spawner,
        acp,
        lifetime,
        sessions,
        stopped,
        registration,
        journal,
        journalBound,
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
  ): ZLayer[Scope & GrokHome & Spawner, SandboxError, Harness] =
    val services = ZLayer.succeed(config) ++ ZLayer.service[Spawner]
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
