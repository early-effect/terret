package terret

import terret.config.{CommandBudget, TerretConfig}
import terret.error.TerretError
import terret.event.{Event, TurnOutcome}
import terret.git.{SessionWorktree, WorktreeError, WorktreeLeases, WorktreeRemoval, WorktreeRequest}
import terret.harness.{Harness, HarnessFailure, ProtocolFault}
import terret.hooks.Hooks
import terret.milestone.{MilestoneSink, Milestones}
import terret.model.{ModelCatalog, ModelKey}
import terret.permission.{Ceiling, Permission, SessionTools}
import terret.prompt.Prompt
import terret.session.{Session, SessionId, SessionIndex, SessionRow, SessionState}
import terret.transcript.{Entry, Page, Transcript}
import terret.workspace.Workspace
import zio.stream.{SubscriptionRef, ZStream}
import zio.{Chunk, Clock, Duration, Exit, Fiber, IO, Ref, Scope, Semaphore, UIO, URIO, ZIO, ZLayer}

import java.nio.file.Path
import java.time.Instant

final class Terret private (
    harness: Harness,
    config: TerretConfig,
    hooks: Hooks,
    sessions: SubscriptionRef[Map[SessionId, Terret.Held]],
    scope: Scope,
    closed: Ref[Boolean],
    sink: MilestoneSink,
    catalog: ModelCatalog,
    stall: Duration,
    progress: Duration,
    index: SessionIndex,
    gitOperations: Semaphore,
    attachGate: Semaphore,
    worktreeLeases: WorktreeLeases,
):
  def open(
      workspace: Workspace,
      requested: Ceiling = Ceiling.all,
      model: Option[String] = None,
      tools: SessionTools = SessionTools.Unset,
      worktree: Option[WorktreeRequest] = None,
      resume: Option[String] = None,
  ): IO[TerretError, Session] =
    namedResume(resume).flatMap {
      case None     => opened(workspace, requested, model, tools, worktree)
      case Some(id) =>
        index.get(id).mapError(TerretError.Sessions(_)).flatMap {
          case None      => ZIO.fail(TerretError.BadResume)
          case Some(row) => ensure(row.session) *> require(row.session)
        }
    }

  /** Removes an idle linked checkout while retaining its branch. All sessions on that checkout are retired. */
  def removeWorktree(
      repository: Workspace,
      workspace: Workspace,
      policy: WorktreeRemoval,
  ): IO[TerretError, Path] =
    gitOperations.withPermit {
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

  /** Caller scope. Interrupting the stream cancels the harness. */
  def run(id: SessionId, prompt: Prompt): ZStream[Any, TerretError, Event] =
    ZStream.unwrapScoped(acquire(id, prompt).map(_._2))

  /** Terret's scope. Interrupting the caller does not cancel the harness. `cancel` does. */
  def start(id: SessionId, prompt: Prompt): IO[TerretError, Session] =
    ZIO.uninterruptible {
      scope.fork.flatMap { child =>
        child
          .extend(acquire(id, prompt))
          .flatMap { (session, events) =>
            val drain = events.runDrain.onExit(exit => child.close(exit))
            // forkIn copies this uninterruptible region onto the fiber. An uninterruptible
            // drain ignores scope close, and the close waits forever. The drain sets its own
            // interrupt status. The fork stays in this region, so the launch is not the hole.
            drain.interruptible.forkIn(scope).flatMap { fiber =>
              sessions
                .modify { rows =>
                  rows.get(session.id) match
                    case Some(held) => (false, rows.updated(session.id, held.copy(turn = Some(fiber))))
                    case None       => (true, rows)
                }
                .flatMap {
                  case true  => fiber.interrupt.as(session)
                  case false => ZIO.succeed(session)
                }
            }
          }
          .tapError(_ => child.close(Exit.unit))
      }
    }

  def resume(id: SessionId): ZStream[Any, TerretError, Event] =
    ZStream.unwrapScoped(lease(id).as(harness.resume(id).mapError(TerretError.Harness(_))))

  def transcript(id: SessionId): IO[TerretError, Transcript] =
    require(id) *> harness.transcript(id).mapError(TerretError.Harness(_))

  def page(id: SessionId, after: Option[Long]): IO[TerretError, Page] =
    require(id) *> harness.page(id, after).mapError(TerretError.Harness(_))

  /** Stays open across turns. Interrupting this stream does not cancel the harness. */
  def follow(id: SessionId, after: Option[Long]): ZStream[Any, TerretError, Entry] =
    ZStream.fromZIO(require(id)).flatMap { _ =>
      harness.follow(id, after).mapError(TerretError.Harness(_))
    }

  def status(id: SessionId): IO[TerretError, Session] =
    require(id)

  /** Reads authorization evidence without attaching a persisted session to the harness. */
  private[terret] def inspect(id: SessionId): IO[TerretError, Session] =
    sessions.get.map(_.get(id).map(_.session)).flatMap {
      case Some(session) => ZIO.succeed(session)
      case None          =>
        index.get(id).mapError(TerretError.Sessions(_)).someOrFail(TerretError.UnknownSession(id)).map { row =>
          val (effective, dropped) = row.allow.clamp(config.policy.ceiling)
          Session(id, row.workspace, effective, dropped, SessionState.Open, row.model)
        }
    }

  /** Holds the selected checkout against removal until a workspace operation's scope closes. */
  def lease(id: SessionId): ZIO[Scope, TerretError, Session] =
    require(id).flatMap(session => holdWorkspace(session.workspace) *> heldSession(id))

  /** The configured default model, for display. Does not affect launches. */
  def defaultModel: IO[TerretError, Option[ModelKey]] =
    catalog.default.mapError(TerretError.Models(_))

  /** Sessions this process still holds, with the state of each one. */
  def list: UIO[Chunk[Session]] =
    sessions.get.map(visibleSessions)

  /** Starts at the current list and follows changes to its public session values. */
  def sessionChanges: ZStream[Any, Nothing, Chunk[Session]] =
    sessions.changes.map(visibleSessions).changes

  private[terret] def sessionSnapshot(id: SessionId): IO[TerretError, Terret.SessionSnapshot] =
    sessions.get.map(_.get(id).map(_.snapshot)).someOrFail(TerretError.UnknownSession(id))

  private[terret] def sessionSnapshots: UIO[Chunk[Terret.SessionSnapshot]] =
    sessions.get.map(snapshots)

  private[terret] def sessionSnapshotChanges: ZStream[Any, Nothing, Chunk[Terret.SessionSnapshot]] =
    sessions.changes.map(snapshots).changes

  private def snapshots(rows: Map[SessionId, Terret.Held]): Chunk[Terret.SessionSnapshot] =
    Chunk.fromIterator(rows.valuesIterator.map(_.snapshot)).sortBy(_.session.id.value)

  private def visibleSessions(rows: Map[SessionId, Terret.Held]): Chunk[Session] =
    Chunk.fromIterator(rows.valuesIterator.map(_.session)).sortBy(_.id.value)

  def cancel(id: SessionId): IO[TerretError, Unit] =
    ZIO.scoped(lease(id) *> halt(id).mapError(TerretError.Harness(_)))

  /** Append an event the adapter did not produce. The journal stamps the entry time from `Clock`. */
  def note(id: SessionId, event: Event): IO[TerretError, Unit] =
    require(id) *> harness.note(id, event)

  /** Cancel every session, wait for its turn to finish, then close harness children. */
  def shutdown: UIO[Unit] =
    closed.modify(already => (already, true)).flatMap {
      case true  => ZIO.unit
      case false =>
        sessions.get.flatMap { rows =>
          ZIO.foreachDiscard(rows) { (id, held) =>
            halt(id).ignore *> ZIO.foreachDiscard(held.turn)(_.interrupt)
          }
        } *> harness.close
    }

  private def acquire(
      id: SessionId,
      prompt: Prompt,
  ): ZIO[Scope, TerretError, (Session, ZStream[Any, TerretError, Event])] =
    for
      _       <- lease(id)
      started <- Ref.make(false)
      active  <- ZIO.acquireRelease(begin(id)) { (_, previous, epoch) =>
        release(id, previous, started, epoch)
      }
      (session, _, epoch) = active
      _       <- harness.markTurn(id, epoch)
      revised <- hooks.beforePrompt(session, prompt)
      _       <- started.set(true)
      cursor  <- cursorOf(id)
      _       <- sink.started(id, cursor, epoch)
    // The harness finalizer flushes an open text run. A gate around this stream would discard that run.
    yield (session, live(session, revised, epoch))

  private def live(session: Session, prompt: Prompt, epoch: Long): ZStream[Any, TerretError, Event] =
    val ran = harness
      .prompt(session.id, prompt)
      .mapError(TerretError.Harness(_))
      .tap(event => observe(session, event, epoch))
      .catchAll { error =>
        ZStream.fromZIO {
          val outcome = failed(error)
          setIfRunning(session.id, epoch, SessionState.Ended(outcome)).flatMap {
            case false => ZIO.unit
            case true  => cursorOf(session.id).flatMap(cursor => sink.failed(session.id, cause(error), cursor, epoch))
          }
        } *> ZStream.fail(error)
      }
    TurnProgress.attach(TurnStall.attach(ran, stall), progress).tap {
      case stalled: Event.Stalled => harness.note(session.id, stalled)
      case moved: Event.Progress  => noteActivity(session.id, epoch, moved.summary) *> harness.note(session.id, moved)
      case Event.Assistant(text)  => noteActivity(session.id, epoch, text)
      case _                      => ZIO.unit
    }

  private def noteActivity(id: SessionId, epoch: Long, text: String): UIO[Unit] =
    ZIO.foreachDiscard(text.linesIterator.map(_.trim).find(_.nonEmpty).map(Milestones.clip)) { summary =>
      sessions.update { rows =>
        rows.get(id) match
          case Some(held) if held.epoch == epoch && held.session.state == SessionState.Running =>
            rows.updated(id, held.copy(activity = held.activity.map(_.copy(summary = Some(summary)))))
          case _ => rows
      }
    }

  private def observe(session: Session, event: Event, epoch: Long): UIO[Unit] =
    val state = event match
      case Event.TurnFinished(outcome) => SessionState.Ended(outcome)
      case _                           => SessionState.Running
    setIfRunning(session.id, epoch, state).flatMap {
      case true  => hooks.onEvent(session, event)
      case false => ZIO.unit
    }

  private def failed(error: TerretError): TurnOutcome =
    TurnOutcome.Failed(cause(error))

  private def cause(error: TerretError): HarnessFailure =
    error match
      case TerretError.Harness(failure)      => failure
      case TerretError.UnknownSession(id)    => HarnessFailure.UnknownSession(id)
      case TerretError.Busy(_)               => HarnessFailure.Protocol(ProtocolFault.Incomplete)
      case TerretError.WorkspaceDenied(_, _) => HarnessFailure.Protocol(ProtocolFault.Incomplete)
      case TerretError.WorkspaceInvalid(_)   => HarnessFailure.Protocol(ProtocolFault.Incomplete)
      case TerretError.UnknownModel(_, _)    => HarnessFailure.Protocol(ProtocolFault.Incomplete)
      case TerretError.Models(_)             => HarnessFailure.Protocol(ProtocolFault.Incomplete)
      case TerretError.Worktree(_)           => HarnessFailure.Protocol(ProtocolFault.Incomplete)
      case TerretError.BadResume             => HarnessFailure.BadResume
      case TerretError.Sessions(error)       => HarnessFailure.Sessions(error)

  private def cursorOf(id: SessionId): UIO[Option[Long]] =
    harness.page(id, None).map(_.cursor).catchAll(_ => ZIO.succeed(None))

  private def begin(id: SessionId): IO[TerretError, (Session, SessionState, Long)] =
    Clock.instant.flatMap { now =>
      sessions
        .modify { rows =>
          rows.get(id) match
            case None =>
              (Left(TerretError.UnknownSession(id)), rows)
            case Some(held) if held.session.state == SessionState.Running =>
              (Left(TerretError.Busy(id)), rows)
            case Some(held) =>
              val running = held.session.copy(state = SessionState.Running)
              val next    = held.epoch + 1
              val active  = held.copy(session = running, epoch = next, activity = Some(Terret.Activity(now, None)))
              (Right((running, held.session.state, next)), rows.updated(id, active))
        }
        .flatMap(ZIO.fromEither)
    }

  // The epoch is the turn `begin` installed. A finalizer that loses the race with the next
  // turn must not halt that turn: its state is Running too.
  private def release(id: SessionId, previous: SessionState, started: Ref[Boolean], epoch: Long): UIO[Unit] =
    started.get.flatMap {
      case false => setState(id, previous)
      case true  =>
        setIfRunning(id, epoch, SessionState.Ended(TurnOutcome.Cancelled)).flatMap {
          case false => ZIO.unit
          case true  =>
            harness.cancel(id).catchAll(failure => setState(id, SessionState.Ended(TurnOutcome.Failed(failure))))
        }
    }

  private def halt(id: SessionId): IO[HarnessFailure, Unit] =
    setState(id, SessionState.Ended(TurnOutcome.Cancelled)) *> harness.cancel(id)

  private def require(id: SessionId): IO[TerretError, Session] =
    ensure(id) *> heldSession(id)

  private def heldSession(id: SessionId): IO[TerretError, Session] =
    sessions.get.map(_.get(id).map(_.session)).flatMap {
      case Some(session) => ZIO.succeed(session)
      case None          => ZIO.fail(TerretError.UnknownSession(id))
    }

  /** A known session is put back in memory. The next prompt spawns grok. This does not. */
  private def ensure(id: SessionId): IO[TerretError, Unit] =
    def held = sessions.get.map(_.contains(id))
    ZIO
      .unlessZIO(held) {
        attachGate.withPermit {
          ZIO.unlessZIO(held) {
            index.get(id).mapError(TerretError.Sessions(_)).flatMap {
              case None      => ZIO.fail(TerretError.UnknownSession(id))
              case Some(row) => attach(row)
            }
          }
        }
      }
      .unit

  private def attach(row: SessionRow): IO[TerretError, Unit] =
    ZIO.scoped {
      for
        workspace <- admit(row.workspace, None)
        _         <- index
          .get(row.session)
          .mapError(TerretError.Sessions(_))
          .filterOrFail(_.contains(row))(TerretError.UnknownSession(row.session))
        (effective, dropped) = row.allow.clamp(config.policy.ceiling)
        session              = Session(row.session, workspace, effective, dropped, SessionState.Open, row.model)
        _ <- ZIO.uninterruptibleMask { restore =>
          restore(harness.attach(row.copy(workspace = workspace, allow = effective), config.policy))
            .mapError {
              case HarnessFailure.BadResume => TerretError.BadResume
              case failure                  => TerretError.Harness(failure)
            } *> sessions.update(_.updated(row.session, Terret.Held(session)))
        }
      yield ()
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
        chosen  <- resolve(model)
        checked <- admit(workspace, worktree)
        (effective, dropped) = requested.clamp(config.policy.ceiling)
        session <- ZIO.uninterruptibleMask { restore =>
          restore(harness.open(checked, effective, config.policy, chosen, tools))
            .mapError(TerretError.Harness(_))
            .flatMap { id =>
              harness.grokHistory(id).flatMap { history =>
                remember(SessionRow(id, checked, effective, chosen, tools, history), dropped)
              }
            }
        }
      yield session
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
      owned = loaded.collect { case (id, held) if held.session.workspace.path.startsWith(path) => id }
      _ <- ZIO.foreachDiscard(owned)(harness.checkRetirement).mapError(_ => WorktreeError.InUse)
      _ <- index.forget(workspace).mapError(_ => WorktreeError.RetirementFailed)
      _ <- sessions.update(_ -- owned)
      _ <- ZIO.foreachDiscard(owned)(harness.retire)
    yield ()

  private def remember(row: SessionRow, dropped: Set[Permission]): IO[TerretError, Session] =
    index
      .save(row)
      .tapError(_ => harness.retire(row.session))
      .mapError(TerretError.Sessions(_))
      .flatMap { _ =>
        val session = Session(row.session, row.workspace, row.allow, dropped, SessionState.Open, row.model)
        sessions.update(_.updated(row.session, Terret.Held(session))).as(session)
      }

  private def namedResume(raw: Option[String]): IO[TerretError, Option[SessionId]] =
    raw match
      case None       => ZIO.succeed(None)
      case Some(text) =>
        val trimmed = text.trim
        if trimmed.isEmpty then ZIO.fail(TerretError.BadResume)
        else ZIO.fromEither(SessionId.from(trimmed)).mapBoth(_ => TerretError.BadResume, Some(_))

  // A flushed event can land after cancel, or after the next turn has begun. Only the turn that is
  // still Running for this epoch may publish state.
  private def setIfRunning(id: SessionId, epoch: Long, state: SessionState): UIO[Boolean] =
    sessions.modify { rows =>
      rows.get(id) match
        case Some(held) if held.epoch == epoch && held.session.state == SessionState.Running =>
          (true, rows.updated(id, held.withState(state)))
        case _ =>
          (false, rows)
    }

  private def setState(id: SessionId, state: SessionState): UIO[Unit] =
    sessions.update { rows =>
      rows.get(id) match
        case None       => rows
        case Some(held) => rows.updated(id, held.withState(state))
    }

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
      case None       => ZIO.succeed(None)
      case Some(name) =>
        catalog.known.mapError(TerretError.Models(_)).flatMap { keys =>
          ZIO.fromEither(ModelKey.choose(Some(name), keys)).mapError { unknown =>
            TerretError.UnknownModel(unknown.name, unknown.known)
          }
        }
end Terret

object Terret:
  private[terret] final case class Activity(startedAt: Instant, summary: Option[String])

  private[terret] final case class SessionSnapshot(session: Session, activity: Option[Activity])

  private final case class Held(
      session: Session,
      epoch: Long = 0L,
      turn: Option[Fiber[TerretError, Unit]] = None,
      activity: Option[Activity] = None,
  ):
    def snapshot: SessionSnapshot = SessionSnapshot(session, activity)

    def withState(state: SessionState): Held =
      copy(session = session.copy(state = state), activity = activity.filter(_ => state == SessionState.Running))
  end Held

  def make(
      harness: Harness,
      config: TerretConfig,
      hooks: Hooks,
      milestones: MilestoneSink = MilestoneSink.discard,
      catalog: ModelCatalog = ModelCatalog.empty,
      stall: Duration = CommandBudget.stallDefault,
      progress: Duration = CommandBudget.progressDefault,
      index: SessionIndex = SessionIndex.empty,
  ): URIO[Scope, Terret] =
    for
      sessions <- SubscriptionRef.make(Map.empty[SessionId, Held])
      scope    <- ZIO.scope
      closed   <- Ref.make(false)
      gitOps   <- Semaphore.make(1)
      attaches <- Semaphore.make(1)
      leases   <- WorktreeLeases.make
    yield Terret(
      harness,
      config,
      hooks,
      sessions,
      scope,
      closed,
      milestones,
      catalog,
      stall,
      progress,
      index,
      gitOps,
      attaches,
      leases,
    )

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
