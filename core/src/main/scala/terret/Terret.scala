package terret

import terret.config.{CommandBudget, TerretConfig}
import terret.error.TerretError
import terret.event.{Event, TurnOutcome}
import terret.git.{SessionWorktree, WorktreeError, WorktreeLeases, WorktreeRemoval, WorktreeRequest}
import terret.harness.*
import terret.hooks.Hooks
import terret.milestone.MilestoneSink
import terret.model.{ModelCatalog, ModelKey}
import terret.permission.{Ceiling, Permission, SessionTools}
import terret.prompt.Prompt
import terret.session.*
import terret.transcript.{Entry, JournalBound, Page, Journal, Transcript}
import terret.workspace.Workspace
import zio.stream.{SubscriptionRef, ZStream}
import zio.{Chunk, Duration, Exit, IO, Promise, Queue, Random, Ref, Scope, Semaphore, UIO, URIO, ZIO, ZLayer}

import java.nio.file.Path

final class Terret private (
    harness: Harness,
    config: TerretConfig,
    hooks: Hooks,
    sessions: SubscriptionRef[Map[SessionId, Terret.Held]],
    workers: Scope.Closeable,
    resources: Scope.Closeable,
    stopping: Promise[Nothing, Unit],
    stopped: Promise[Nothing, Unit],
    sink: MilestoneSink,
    catalog: ModelCatalog,
    stall: Duration,
    progress: Duration,
    index: SessionIndex,
    gitOperations: Semaphore,
    attaching: Ref[Map[SessionId, Terret.WaitingAttach]],
    worktreeLeases: WorktreeLeases,
    journalBound: JournalBound,
):
  import Terret.{Held, Turn, TurnPhase}

  def open(
      workspace: Workspace,
      requested: Ceiling = Ceiling.all,
      model: Option[String] = None,
      tools: SessionTools = SessionTools.Unset,
      worktree: Option[WorktreeRequest] = None,
      resume: Option[String] = None,
  ): IO[TerretError, Session] =
    accepting *> (resume match
      case None      => inService(opened(workspace, requested, model, tools, worktree))
      case Some(raw) =>
        ZIO.fromEither(SessionId.from(raw.trim)).orElseFail(TerretError.BadResume).flatMap { id =>
          ensure(id).map(_.session).catchSome { case TerretError.UnknownSession(_) => ZIO.fail(TerretError.BadResume) }
        })

  private[terret] def resumeAuthorized(id: SessionId, expected: Session): IO[TerretError, Session] =
    ZIO.scoped {
      for
        current <- lease(id)
        _       <- ZIO.fail(TerretError.BadResume).unless(current.sameAdmission(expected))
        held    <- ensure(id, Some(expected))
        _       <- ZIO.fail(TerretError.BadResume).unless(held.session.sameAdmission(expected))
      yield held.session
    }

  /** Removes an idle linked checkout while retaining its branch. All sessions on that checkout are retired. */
  def removeWorktree(repository: Workspace, workspace: Workspace, policy: WorktreeRemoval): IO[TerretError, Path] =
    accepting *> gitOperations.withPermit {
      ZIO.scoped {
        ZIO.scopeWith { scope =>
          SessionWorktree
            .remove(config.root.map(_.path), config.worktreeRoot, repository.path, workspace.path, policy) { path =>
              scope.extend(worktreeLeases.remove(path) *> retireWorktree(path))
            }
            .mapError(TerretError.Worktree(_))
        }
      }
    }

  /** A foreground stream owns its turn. Closing the stream stops and joins that turn. */
  def run(id: SessionId, prompt: Prompt): ZStream[Any, TerretError, Event] =
    ZStream.unwrapScoped {
      ZIO.uninterruptibleMask { restore =>
        for
          held <- restore(ensure(id))
          turn <- launch(held, prompt, Terret.Delivery.Foreground)
          _    <- ZIO.addFinalizer(stopTurn(turn))
          _    <- restore(turn.accepted.await)
        yield ZStream.fromQueue(turn.events).collectWhileSome ++ ZStream.fromZIO(turn.done.await).drain
      }
    }

  /** Acceptance transfers ownership to Terret. Subsequent caller interruption leaves the turn running. */
  def start(id: SessionId, prompt: Prompt): IO[TerretError, Session] =
    ZIO.uninterruptibleMask { restore =>
      for
        held     <- restore(ensure(id))
        turn     <- launch(held, prompt, Terret.Delivery.Detached)
        accepted <- restore(turn.accepted.await)
          .onInterrupt(abandonPreparation(turn))
      yield accepted
    }

  def resume(id: SessionId): ZStream[Any, TerretError, Event] =
    val replay = ZIO.scoped {
      for
        _    <- lease(id)
        held <- ensure(id)
        _    <- held.serial.withPermit {
          sessions.get.map(_.get(id)).flatMap {
            case Some(current) if current.active.isEmpty && harness.capabilities.replay == ReplaySupport.Provider =>
              current.journal.page(None).flatMap { page =>
                val mode = if page.events.isEmpty then HydrationMode.Stage(journalBound) else HydrationMode.Discard
                ZIO.scoped(current.binding.hydrate(mode)).mapError(TerretError.Harness(_)).flatMap { entries =>
                  ZIO.foreachDiscard(entries)(current.journal.append(_, current.epoch)).uninterruptible
                }
              }
            case _ => ZIO.unit
          }
        }
        page <- held.journal.page(None)
      yield page.events.map(_.event)
    }
    ZStream.fromZIO(inService(replay)).flattenChunks

  def transcript(id: SessionId): IO[TerretError, Transcript] =
    page(id, None).map(found => Transcript(id, found.events.map(_.event)))

  def page(id: SessionId, after: Option[Long]): IO[TerretError, Page] =
    sessions.get.flatMap { rows =>
      rows.get(id) match
        case Some(held) => held.journal.page(after)
        case None       => inspect(id).as(Page(Chunk.empty, None))
    }

  /** Stays open across turns and closes with its session. It does not acquire an adapter. */
  def follow(id: SessionId, after: Option[Long]): ZStream[Any, TerretError, Entry] =
    ZStream.unwrap {
      inspect(id).as {
        sessions.changes.mapConcat(_.get(id).toList).take(1).flatMap(_.journal.follow(after)).interruptWhen(stopped)
      }
    }

  def status(id: SessionId): IO[TerretError, Session] = inspect(id)

  /** Resolves persisted authorization evidence without starting or attaching the adapter. */
  private[terret] def inspect(id: SessionId): IO[TerretError, Session] =
    sessions.get.flatMap { rows =>
      rows.get(id) match
        case Some(held) => ZIO.succeed(held.session)
        case None       =>
          indexed(id).map { row =>
            val (effective, dropped) = row.allow.clamp(config.policy.ceiling)
            Session(id, row.workspace, effective, dropped, SessionState.Open, row.model, row.tools)
          }
    }

  /** Holds a checkout against removal for the lifetime of a request or turn. */
  def lease(id: SessionId): ZIO[Scope, TerretError, Session] =
    inspect(id).flatMap(session => holdWorkspace(session.workspace) *> inspect(id))

  def list: UIO[Chunk[Session]] = sessions.get.map(visibleSessions)

  def sessionChanges: ZStream[Any, Nothing, Chunk[Session]] =
    sessions.changes.map(visibleSessions).changes.interruptWhen(stopped)

  private def visibleSessions(rows: Map[SessionId, Held]): Chunk[Session] =
    Chunk.fromIterator(rows.valuesIterator.map(_.session)).sortBy(_.id.value)

  def cancel(id: SessionId): IO[TerretError, Unit] =
    inspect(id) *> sessions.get.flatMap(rows => ZIO.foreachDiscard(rows.get(id).flatMap(_.active))(stopTurn))

  def note(id: SessionId, event: Event): IO[TerretError, Unit] =
    ensure(id).flatMap(held => held.journal.append(event, held.epoch))

  def shutdown: UIO[Unit] =
    stopping
      .succeed(())
      .flatMap {
        case false => stopped.await
        case true  =>
          sessions.get
            .flatMap { rows =>
              val running = rows.valuesIterator.flatMap(_.active).toList
              ZIO.foreachDiscard(running)(signalStop) *> ZIO.foreachDiscard(running)(_.ended.await)
            }
            .ensuring(workers.close(Exit.unit))
            .ensuring(resources.close(Exit.unit))
            .ensuring(stopped.succeed(()).unit)
      }
      .uninterruptible

  private def accepting: IO[TerretError, Unit] = ZIO.fail(TerretError.Closed).whenZIO(stopping.isDone).unit

  private def inService[A](effect: IO[TerretError, A]): IO[TerretError, A] =
    ZIO.uninterruptibleMask { restore =>
      accepting *> effect.interruptible.forkIn(workers).flatMap { fiber =>
        restore(fiber.join).onInterrupt(fiber.interrupt.unit)
      }
    }

  private def launch(held: Held, prompt: Prompt, delivery: Terret.Delivery): IO[TerretError, Turn] =
    val id = held.session.id
    ZIO.scoped {
      held.serial.withPermitScoped.interruptible *> ZIO.uninterruptible {
        for
          _        <- accepting
          phase    <- Ref.make(TurnPhase.Preparing)
          stop     <- Promise.make[Nothing, Unit]
          accepted <- Promise.make[TerretError, Session]
          done     <- Promise.make[TerretError, Unit]
          ended    <- Promise.make[Nothing, Unit]
          events   <- Queue.unbounded[Option[Event]]
          turn     <- sessions
            .modify { rows =>
              rows.get(id) match
                case Some(current) if current.active.isEmpty && current.lifetime == held.lifetime =>
                  val ref    = TurnRef(id, current.epoch + 1L)
                  val handle = Turn(ref, current.session, phase, stop, accepted, done, ended, events, delivery)
                  val next   = current.copy(
                    session = current.session.copy(state = SessionState.Running),
                    epoch = ref.epoch,
                    active = Some(handle),
                  )
                  (Right(handle), rows.updated(id, next))
                case Some(_) => (Left(TerretError.Busy(id)), rows)
                case None    => (Left(TerretError.UnknownSession(id)), rows)
            }
            .flatMap(ZIO.fromEither)
          _ <- signalStop(turn).whenZIO(stopping.isDone)
          _ <- ZIO
            .scoped(execute(held, turn, prompt))
            .interruptible
            .onExit(exit => finish(held, turn, exit))
            .forkIn(workers)
        yield turn
      }
    }

  private def execute(held: Held, turn: Turn, prompt: Prompt): ZIO[Scope, TerretError, TurnOutcome] =
    val session = turn.previous.copy(state = SessionState.Running)
    val setup   = for
      _       <- lease(turn.ref.session)
      revised <- hooks.beforePrompt(session, prompt)
      feed    <- Queue.unbounded[Option[Event]]
      output = new TurnOutput:
        def emit(event: Event.Output): UIO[Unit] =
          held.journal.append(event, turn.ref.epoch) *> feed.offer(Some(event)).unit
        def checkpoint(ref: ContinuationRef): IO[TurnFailure, CheckpointReceipt] =
          if ref.harness != harness.key then ZIO.fail(TurnFailure.Adapter(HarnessFailure.BadResume))
          else index.checkpoint(session.id, ref).mapError(TurnFailure.Checkpoint(_))
      active <- held.binding.prepare(turn.ref, revised, output).mapError(TerretError.Harness(_))
      page   <- held.journal.page(None)
      _      <- sink.started(session.id, page.cursor, turn.ref.epoch)
    yield (feed, active)
    for
      (feed, active) <- setup.raceFirst(turn.stop.await *> ZIO.fail(TerretError.Harness(HarnessFailure.Cancelled)))
      stopOnce       <- active.stop.memoize
      activated      <- turn.phase.modify {
        case TurnPhase.Preparing => (true, TurnPhase.Accepted(stopOnce))
        case state @ (TurnPhase.Accepted(_) | TurnPhase.Dispatching(_) | TurnPhase.Stopping | TurnPhase.Finished) =>
          (false, state)
      }
      _ <- (stopOnce *> ZIO.fail(TerretError.Harness(HarnessFailure.Cancelled))).unless(activated)
      _ <- turn.accepted.succeed(session)
      run = turn.phase
        .modify {
          case TurnPhase.Accepted(stop) => (true, TurnPhase.Dispatching(stop))
          case state @ (TurnPhase.Preparing | TurnPhase.Dispatching(_) | TurnPhase.Stopping | TurnPhase.Finished) =>
            (false, state)
        }
        .flatMap {
          case true  => active.run
          case false => ZIO.succeed(HarnessOutcome.Cancelled)
        }
      producer <- run.ensuring(feed.offer(None)).interruptible.forkScoped
      _        <- ZIO.addFinalizer(producer.poll.flatMap(result => stopOnce.when(result.isEmpty)).unit)
      live           = ZStream.fromQueue(feed).collectWhileSome
      notify         = (event: Event.Output) => held.journal.append(event, turn.ref.epoch)
      progressEvents = TurnProgress.attach(TurnStall.attach(live, stall, notify), progress, notify)
      _       <- progressEvents.runForeach(event => hooks.onEvent(session, event) *> deliver(turn, event))
      outcome <- producer.join.mapError {
        case TurnFailure.Adapter(error)    => TerretError.Harness(error)
        case TurnFailure.Checkpoint(error) => TerretError.Sessions(error)
      }
    yield outcome match
      case HarnessOutcome.Completed     => TurnOutcome.Completed
      case HarnessOutcome.Cancelled     => TurnOutcome.Cancelled
      case HarnessOutcome.Failed(error) => TurnOutcome.Failed(error)

  private def deliver(turn: Turn, event: Event): UIO[Unit] =
    turn.events.offer(Some(event)).when(turn.delivery == Terret.Delivery.Foreground).unit

  private def finish(held: Held, turn: Turn, exit: Exit[TerretError, TurnOutcome]): UIO[Unit] =
    val result = turn.accepted.isDone.flatMap {
      case false =>
        val accepted = exit match
          case Exit.Success(_)     => Exit.succeed(turn.previous)
          case Exit.Failure(cause) => Exit.failCause(cause)
        updateTurn(turn, turn.previous.state) *> turn.accepted.done(accepted).unit
      case true =>
        val outcome = exit match
          case Exit.Success(value) => value
          case Exit.Failure(cause) =>
            cause.failureOption match
              case Some(TerretError.Harness(error))  => TurnOutcome.Failed(error)
              case Some(TerretError.Sessions(error)) => TurnOutcome.CheckpointFailed(error)
              case _ if cause.isInterruptedOnly      => TurnOutcome.Cancelled
              case _ => TurnOutcome.Failed(HarnessFailure.Protocol(ProtocolFault.Incomplete))
        val event = Event.TurnFinished(outcome)
        hooks.onEvent(turn.previous.copy(state = SessionState.Running), event).ensuring {
          held.journal.commit(event, turn.ref.epoch)(updateTurn(turn, SessionState.Ended(outcome))) *>
            deliver(turn, event).when(exit.isSuccess).unit
        }
    }
    val done = exit match
      case Exit.Success(_)     => Exit.unit
      case Exit.Failure(cause) => Exit.failCause(cause)
    turn.phase.set(TurnPhase.Finished) *>
      result.ensuring(turn.events.offer(None) *> turn.done.done(done) *> turn.ended.succeed(())).unit

  private def updateTurn(turn: Turn, state: SessionState): UIO[Unit] =
    sessions.update { rows =>
      rows.get(turn.ref.session) match
        case Some(current) if current.active.exists(_.ref == turn.ref) =>
          rows.updated(turn.ref.session, current.copy(session = current.session.copy(state = state), active = None))
        case _ => rows
    }

  private def signalStop(turn: Turn): UIO[Unit] =
    turn.phase
      .modify {
        case TurnPhase.Preparing                               => (turn.stop.succeed(()).unit, TurnPhase.Stopping)
        case TurnPhase.Accepted(stop)                          => (turn.stop.succeed(()) *> stop, TurnPhase.Stopping)
        case TurnPhase.Dispatching(stop)                       => (turn.stop.succeed(()) *> stop, TurnPhase.Stopping)
        case phase @ (TurnPhase.Stopping | TurnPhase.Finished) => (ZIO.unit, phase)
      }
      .flatten
      .uninterruptible

  private def stopTurn(turn: Turn): UIO[Unit] = signalStop(turn) *> turn.ended.await

  private def abandonPreparation(turn: Turn): UIO[Unit] =
    turn.phase
      .modify {
        case TurnPhase.Preparing => (true, TurnPhase.Stopping)
        case phase @ (TurnPhase.Accepted(_) | TurnPhase.Dispatching(_) | TurnPhase.Stopping | TurnPhase.Finished) =>
          (false, phase)
      }
      .flatMap(abandoned => (turn.stop.succeed(()) *> turn.ended.await).when(abandoned))
      .unit

  private def indexed(id: SessionId): IO[TerretError, SessionRow] =
    index.get(id).mapError(TerretError.Sessions(_)).someOrFail(TerretError.UnknownSession(id))

  private def ensure(id: SessionId, expected: Option[Session] = None): IO[TerretError, Held] =
    accepting *> sessions.get.flatMap { rows =>
      rows.get(id) match
        case Some(held) => ZIO.succeed(held)
        case None       =>
          ZIO.uninterruptibleMask { restore =>
            for
              ready <- Promise.make[TerretError, Held]
              stop  <- Promise.make[Nothing, Unit]
              proposed = Terret.Attaching(ready, stop)
              selected <- attaching.modify { pending =>
                pending.get(id) match
                  case Some(Terret.WaitingAttach(current, 0))     => (Terret.AttachJoin.Draining(current), pending)
                  case Some(Terret.WaitingAttach(current, count)) =>
                    (Terret.AttachJoin.Shared(current), pending.updated(id, Terret.WaitingAttach(current, count + 1)))
                  case None =>
                    (Terret.AttachJoin.Shared(proposed), pending.updated(id, Terret.WaitingAttach(proposed, 1)))
              }
              held <- selected match
                case Terret.AttachJoin.Draining(previous) => restore(previous.result.await.exit *> ensure(id, expected))
                case Terret.AttachJoin.Shared(current)    =>
                  val acquire =
                    sessions.get.flatMap(rows => rows.get(id).fold(attachIndexed(id, expected))(ZIO.succeed(_)))
                  val worker = acquire.raceFirst(stop.await *> ZIO.interrupt).interruptible.onExit { exit =>
                    attaching.update(_.removed(id)) *> ready.done(exit)
                  }
                  worker.forkIn(workers).when(current == proposed) *>
                    restore(current.result.await.raceFirst(stopping.await *> ZIO.fail(TerretError.Closed)))
                      .ensuring(releaseAttach(id, current))
            yield held
          }
    }

  private def releaseAttach(id: SessionId, attempt: Terret.Attaching): UIO[Unit] =
    attaching
      .modify { pending =>
        pending.get(id) match
          case Some(Terret.WaitingAttach(current, count)) if current == attempt && count > 0 =>
            (count == 1, pending.updated(id, Terret.WaitingAttach(current, count - 1)))
          case _ => (false, pending)
      }
      .flatMap(last => attempt.stop.succeed(()).when(last))
      .unit

  private def attachIndexed(id: SessionId, expected: Option[Session]): IO[TerretError, Held] =
    ZIO.scoped {
      for
        row <- indexed(id)
        ref <- row.continuation match
          case SavedContinuation.Saved(value) if value.harness == harness.key => ZIO.succeed(value)
          case SavedContinuation.Saved(_)                                     => ZIO.fail(TerretError.BadResume)
          case SavedContinuation.ProcessLocal | SavedContinuation.Pending     => ZIO.fail(TerretError.BadResume)
        workspace <- admit(row.workspace, None)
        current   <- indexed(id)
        _         <- ZIO.fail(TerretError.BadResume).unless(current == row)
        (effective, dropped) = row.allow.clamp(config.policy.ceiling)
        request              = SessionRequest(workspace, effective, config.policy, row.model, row.tools)
        admission            = Session(id, workspace, effective, dropped, SessionState.Open, row.model, row.tools)
        _    <- ZIO.fail(TerretError.BadResume).unless(expected.forall(_.sameAdmission(admission)))
        _    <- request.validate(harness.capabilities).mapError(TerretError.Harness(_))
        held <- provision(id, request, dropped, harness.attach(id, request, ref)) { held =>
          accepting *> sessions.update(_.updated(id, held))
        }
      yield held
    }

  private def opened(
      workspace: Workspace,
      requested: Ceiling,
      model: Option[String],
      tools: SessionTools,
      worktree: Option[WorktreeRequest],
  ): IO[TerretError, Session] =
    ZIO.scoped {
      for
        chosen <- resolve(model)
        (effective, dropped) = requested.clamp(config.policy.ceiling)
        requestedSession     = SessionRequest(workspace, effective, config.policy, chosen, tools)
        _       <- requestedSession.validate(harness.capabilities).mapError(TerretError.Harness(_))
        checked <- admit(workspace, worktree)
        uuid    <- Random.nextUUID
        id      = SessionId.trusted(uuid.toString)
        request = requestedSession.copy(workspace = checked)
        held <- provision(id, request, dropped, harness.open(id, request)) { held =>
          val row = SessionRow(id, checked, effective, held.session.model, tools, held.binding.continuation)
          index
            .publish(row) { receipt =>
              held.binding.commitAdmission(receipt) *> sessions.update(_.updated(id, held))
            }
            .mapError(TerretError.Sessions(_))
        }
      yield held.session
    }

  private def provision(
      id: SessionId,
      request: SessionRequest,
      dropped: Set[Permission],
      acquire: ZIO[Scope, HarnessFailure, HarnessSession],
  )(publish: Held => IO[TerretError, Unit]): IO[TerretError, Held] =
    ZIO.uninterruptibleMask { restore =>
      for
        lifetime  <- resources.fork
        committed <- Ref.make(false)
        held      <- (for
          binding <- restore(lifetime.extend(acquire)).mapError(TerretError.Harness(_))
          journal <- lifetime.extend(Journal.make(id, sink, journalBound))
          serial  <- Semaphore.make(1)
          session = Session(
            id,
            request.workspace,
            request.ceiling,
            dropped,
            SessionState.Open,
            binding.model,
            request.tools,
          )
          held = Held(session, binding, lifetime, journal, serial)
          _ <- restore(publish(held)).onExit {
            case Exit.Success(_) => committed.set(true)
            case Exit.Failure(_) =>
              sessions.get.flatMap(rows => committed.set(rows.get(id).exists(_.lifetime == lifetime)))
          }
        yield held).onExit { exit => lifetime.close(exit).unlessZIO(committed.get).unit }
      yield held
    }

  private def admit(workspace: Workspace, worktree: Option[WorktreeRequest]): ZIO[Scope, TerretError, Workspace] =
    val chosen = checkedOut(workspace, worktree).tap(holdWorkspace)
    if worktree.isDefined || managedPath(workspace) then gitOperations.withPermit(chosen) else chosen

  private def managedPath(workspace: Workspace): Boolean =
    config.root.exists(root => !workspace.path.startsWith(root.path))

  private def holdWorkspace(workspace: Workspace): ZIO[Scope, TerretError, Unit] =
    worktreeLeases.use(workspace.path).mapError(TerretError.Worktree(_)).when(managedPath(workspace)).unit

  private def retireWorktree(path: Path): ZIO[Scope, WorktreeError, Unit] =
    for
      workspace <- ZIO.fromEither(Workspace.from(path.toString)).mapError(_ => WorktreeError.Escaped)
      loaded    <- sessions.get
      owned = loaded.filter { (_, held) => held.session.workspace.path.startsWith(path) }
      _ <- ZIO.fail(WorktreeError.InUse).when(owned.valuesIterator.exists(_.active.nonEmpty))
      _ <- ZIO.foreachDiscard(owned.values)(_.binding.checkRetirement).mapError(_ => WorktreeError.InUse)
      _ <- index.forget(workspace).mapError(_ => WorktreeError.RetirementFailed)
      _ <- sessions.update(_ -- owned.keys)
      _ <- ZIO.foreachDiscard(owned.values)(_.lifetime.close(Exit.unit))
    yield ()

  private def checkedOut(workspace: Workspace, worktree: Option[WorktreeRequest]): IO[TerretError, Workspace] =
    worktree match
      case None          => confine(workspace)
      case Some(request) =>
        SessionWorktree
          .open(config.root.map(_.path), config.worktreeRoot, workspace.path, request)
          .mapError(TerretError.Worktree(_))
          .flatMap(asWorkspace)

  private def confine(workspace: Workspace): IO[TerretError, Workspace] =
    config.root match
      case None =>
        val checkoutRoot = config.worktreeRoot.path
        val managed      = workspace.path.startsWith(checkoutRoot)
        ZIO
          .fail(TerretError.Worktree(WorktreeError.NoRoot))
          .whenZIO(if managed then ZIO.succeed(true) else Workspace.resolvesWithin(workspace.path, checkoutRoot))
          .as(workspace)
      case Some(root) =>
        val denied = TerretError.WorkspaceDenied(workspace, root)
        if workspace.path.startsWith(root.path) then
          Workspace.resolvesWithin(workspace.path, root.path).filterOrFail(identity)(denied).as(workspace)
        else
          SessionWorktree
            .managed(root.path, config.worktreeRoot, workspace.path)
            .orElseFail(denied)
            .flatMap(asWorkspace)

  private def asWorkspace(path: Path): IO[TerretError, Workspace] =
    ZIO.fromEither(Workspace.from(path.toString)).mapError(TerretError.WorkspaceInvalid(_))

  private def resolve(model: Option[String]): IO[TerretError, Option[ModelKey]] =
    model match
      case None                                                                => ZIO.none
      case Some(_) if harness.capabilities.model == ModelSelection.DefaultOnly =>
        ZIO.fail(TerretError.Harness(HarnessFailure.Unsupported(HarnessFeature.ModelSelection)))
      case Some(name) =>
        catalog.known.mapError(TerretError.Models(_)).flatMap { keys =>
          ZIO
            .fromEither(ModelKey.choose(Some(name), keys))
            .mapError(unknown => TerretError.UnknownModel(unknown.name, unknown.known))
        }
end Terret

object Terret:
  private final case class Held(
      session: Session,
      binding: HarnessSession,
      lifetime: Scope.Closeable,
      journal: Journal,
      serial: Semaphore,
      epoch: Long = 0L,
      active: Option[Turn] = None,
  )

  private enum TurnPhase:
    case Preparing, Stopping, Finished
    case Accepted(stop: UIO[Unit])
    case Dispatching(stop: UIO[Unit])

  private final case class Attaching(result: Promise[TerretError, Held], stop: Promise[Nothing, Unit])
  private final case class WaitingAttach(attempt: Attaching, count: Int)

  private enum AttachJoin:
    case Shared(attempt: Attaching)
    case Draining(attempt: Attaching)

  private enum Delivery:
    case Foreground, Detached

  private final case class Turn(
      ref: TurnRef,
      previous: Session,
      phase: Ref[TurnPhase],
      stop: Promise[Nothing, Unit],
      accepted: Promise[TerretError, Session],
      done: Promise[TerretError, Unit],
      ended: Promise[Nothing, Unit],
      events: Queue[Option[Event]],
      delivery: Delivery,
  )

  def make(
      harness: Harness,
      config: TerretConfig,
      hooks: Hooks,
      milestones: MilestoneSink = MilestoneSink.discard,
      catalog: ModelCatalog = ModelCatalog.empty,
      stall: Duration = CommandBudget.stallDefault,
      progress: Duration = CommandBudget.progressDefault,
      index: SessionIndex = SessionIndex.empty,
      journalBound: JournalBound = JournalBound.default,
  ): URIO[Scope, Terret] =
    for
      sessions <- SubscriptionRef.make(Map.empty[SessionId, Held])
      // Each worker closes its forked scope on exit. Parallel finalizers would join it from another fiber.
      workers   <- Scope.make
      resources <- Scope.make
      stopping  <- Promise.make[Nothing, Unit]
      stopped   <- Promise.make[Nothing, Unit]
      gitOps    <- Semaphore.make(1)
      attaching <- Ref.make(Map.empty[SessionId, WaitingAttach])
      leases    <- WorktreeLeases.make
      service = Terret(
        harness,
        config,
        hooks,
        sessions,
        workers,
        resources,
        stopping,
        stopped,
        milestones,
        catalog,
        stall,
        progress,
        index,
        gitOps,
        attaching,
        leases,
        journalBound,
      )
      _ <- ZIO.addFinalizer(service.shutdown)
    yield service

  val layer: ZLayer[Harness & TerretConfig & Hooks & ModelCatalog, Nothing, Terret] =
    ZLayer.scoped {
      for
        harness <- ZIO.service[Harness]
        config  <- ZIO.service[TerretConfig]
        hooks   <- ZIO.service[Hooks]
        catalog <- ZIO.service[ModelCatalog]
        terret  <- make(harness, config, hooks, catalog = catalog)
      yield terret
    }
end Terret
