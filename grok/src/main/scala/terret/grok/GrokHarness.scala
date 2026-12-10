package terret.grok

import terret.config.CommandBudget
import terret.event.{Event, ToolName, TurnOutcome}
import terret.harness.*
import terret.model.ModelKey
import terret.permission.{Ceiling, Permission, PermissionPolicy, SessionTools}
import terret.prompt.Prompt
import terret.session.{
  CheckpointReceipt,
  ManagedDir,
  ManagedDirs,
  SessionGhConnection,
  SessionGhPort,
  SessionGhSide,
  SessionId,
  TurnRef,
}
import terret.transcript.Retain
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.stream.ZStream
import zio.{Chunk, ExecutionStrategy, Exit, IO, Promise, Random, Ref, Scope, Semaphore, UIO, ZIO, ZLayer, durationInt}

import java.nio.file.Path
import scala.collection.immutable.Queue

final class GrokHarness private (
    config: GrokConfig,
    spawner: Spawner,
    acp: AcpOpen,
    settings: GrokHarness.Settings,
    sandboxes: SessionSandboxes,
    homes: GrokHome,
    github: SessionGhPort,
    dirs: ManagedDirs,
    sessionGhUrl: Option[String],
) extends Harness:
  import GrokHarness.*
  import GrokContinuation.{Context, Delivery}

  val key: HarnessKey = GrokContinuation.key

  val capabilities: HarnessCapabilities = config.transport match
    case GrokTransport.Cli =>
      HarnessCapabilities(
        ExecutionSupport.Restricted,
        ModelSelection.Selectable,
        ToolSelection.Selectable,
        ContinuationSupport.Durable,
        ReplaySupport.RetainedOnly,
      )
    case GrokTransport.AcpStdio =>
      HarnessCapabilities(
        ExecutionSupport.Restricted,
        ModelSelection.Selectable,
        ToolSelection.Selectable,
        ContinuationSupport.Durable,
        ReplaySupport.Provider,
      )
    case GrokTransport.AcpWebSocket =>
      HarnessCapabilities(
        ExecutionSupport.TrustedOnly,
        ModelSelection.DefaultOnly,
        ToolSelection.DefaultsOnly,
        ContinuationSupport.Durable,
        ReplaySupport.Provider,
      )

  def open(id: SessionId, requested: SessionRequest): ZIO[Scope, HarnessFailure, Session] =
    val request = effective(requested)
    validate(request) *> admission {
      config.transport match
        case GrokTransport.Cli =>
          for
            history <- withHomeDiagnostic(homes.reserve)
            remote  <- Random.nextUUID.map(GrokSessionId.generated)
            session <- sessionOf(
              id,
              request,
              GrokContinuation(remote, Context.Cli(history.history), Delivery.Unsent),
              Some(history),
            )
          yield session
        case GrokTransport.AcpStdio =>
          withHomeDiagnostic(homes.reserve).flatMap { history =>
            openAcp(id, request, Context.Stdio(history.history), Some(history))
          }
        case GrokTransport.AcpWebSocket =>
          socketContext.flatMap(context => openAcp(id, request, context, None))
    }

  def release(ref: ContinuationRef): UIO[Unit] =
    ZIO
      .fromEither(GrokContinuation.decode(ref, config))
      .foldZIO(
        _ => ZIO.unit,
        remote =>
          ZIO.foreachDiscard(remote.history) { history =>
            homes.remove(history).flatMap {
              case GrokHome.Removal.Removed => ZIO.logWarning(s"released Grok home $history")
              case GrokHome.Removal.Absent  => ZIO.unit
              case GrokHome.Removal.Kept    => ZIO.logWarning(s"Grok home $history was not removed")
            }
          },
      )

  override def attach(
      id: SessionId,
      requested: SessionRequest,
      ref: ContinuationRef,
  ): ZIO[Scope, HarnessFailure, Session] =
    val request = effective(requested)
    for
      _       <- validate(request)
      prior   <- ZIO.fromEither(GrokContinuation.decode(ref, config))
      session <- admission(sessionOf(id, request, prior, None))
    yield session

  private def admission[A](open: ZIO[Scope, HarnessFailure, A]): ZIO[Scope, HarnessFailure, A] =
    ZIO.uninterruptibleMask { restore =>
      ZIO.scopeWith(_.forkWith(ExecutionStrategy.Sequential)).flatMap { child =>
        restore(child.extend(open)).onExit {
          case Exit.Success(_) => ZIO.unit
          case failed          => child.close(failed)
        }
      }
    }

  private def effective(request: SessionRequest): SessionRequest = request.policy match
    case PermissionPolicy.Inherit if request.ceiling != Ceiling.all =>
      request.copy(policy = PermissionPolicy.Clamp(request.ceiling))
    case PermissionPolicy.Inherit | PermissionPolicy.Closed | PermissionPolicy.Clamp(_) => request

  private def validate(request: SessionRequest): IO[HarnessFailure, Unit] =
    val grants      = mcpFor(request.tools).grants
    val enforceable = config.transport match
      case GrokTransport.Cli =>
        grants.isEmpty && (request.policy != PermissionPolicy.Inherit || request.tools == SessionTools.Unset)
      case GrokTransport.AcpStdio     => config.approval != GrokApproval.Always || grants.forall(_.tools.isEmpty)
      case GrokTransport.AcpWebSocket => grants.isEmpty
    request.validate(capabilities) *> ZIO
      .fail(HarnessFailure.Unsupported(HarnessFeature.ToolSelection))
      .unless(enforceable)
      .unit

  private def mcpFor(tools: SessionTools): McpPolicy = tools match
    case SessionTools.Unset          => settings.mcp
    case SessionTools.Chosen(grants) => McpPolicy(grants.map(grant => McpGrant(grant.server, grant.tools)))

  private def socketContext: IO[HarnessFailure, Context.Socket] =
    ZIO
      .fromOption(config.bind)
      .catchAll(_ => AcpOpen.noBinding)
      .map(bind => Context.Socket(bind.host, bind.port))

  private def openAcp(
      id: SessionId,
      request: SessionRequest,
      context: Context,
      reservation: Option[GrokHome.Reservation],
  ): ZIO[Scope, HarnessFailure, Session] =
    for
      runtime  <- runtimeOf(request, Delivery.Unsent)
      lifetime <- runtime.resources.fork
      opened   <- lifetime.extend(createRemote(id, request, runtime, lifetime, context, reservation.map(_.history)))
      (generation, remote, ref) = opened
      identity <- Ref.make(remote)
      _        <- runtime.acp.set(AcpState.Ready(generation))
      session = Session(id, request, identity, ref, reservation, runtime)
      _ <- session.armIdle
    yield session

  private def createRemote(
      id: SessionId,
      request: SessionRequest,
      runtime: Runtime,
      lifetime: Scope.Closeable,
      context: Context,
      history: Option[java.util.UUID],
  ): ZIO[Scope, HarnessFailure, (Generation, GrokContinuation, ContinuationRef)] =
    for
      servers    <- serversFor(request.workspace, runtime.grants)
      home       <- prepareHome(id, history)
      pipe       <- connect(request, runtime, home)
      advertised <- initialize(pipe)
      renew      <- runtime.binding.get.map(_.isDefined)
      mode = if renew then AttachMode.Renew else AttachMode.Fresh
      attachment <- attach(runtime, id, request.ceiling.allow, advertised, mode)
      params     <- declared(AcpOpen.sessionNew(config, request.workspace, servers), attachment)
      result     <- AcpTurn.setup(SetupPhase.OpenSession) {
        pipe.write(Wire.request(2, "session/new", params)) *> AcpTurn.await(pipe, 2, dispatch(attachment))
      }
      remote <- ZIO.fromEither(AcpEvents.sessionId(result)).mapError(HarnessFailure.Protocol(_))
      initial = context match
        case Context.Cli(_) | Context.Stdio(_) => Delivery.Unsent
        case Context.Socket(_, _)              => Delivery.MayHaveSent
      continuation = GrokContinuation(remote, context, initial)
      ref        <- ZIO.fromEither(continuation.ref)
      generation <- generationOf(lifetime, pipe, servers)
    yield (generation, continuation, ref)

  private def sessionOf(
      id: SessionId,
      request: SessionRequest,
      prior: GrokContinuation,
      reservation: Option[GrokHome.Reservation],
  ): ZIO[Scope, HarnessFailure, Session] =
    for
      ref      <- ZIO.fromEither(prior.ref)
      runtime  <- runtimeOf(request, prior.delivery)
      identity <- Ref.make(prior)
    yield Session(id, request, identity, ref, reservation, runtime)

  private def runtimeOf(request: SessionRequest, initial: Delivery): ZIO[Scope, HarnessFailure, Runtime] =
    for
      resources <- ZIO.scopeWith(_.forkWith(ExecutionStrategy.Sequential))
      workers   <- ZIO.scopeWith(_.fork)
      bound     <- resources.extend(sandboxes.open).mapError(_ => incomplete)
      _         <- resources.addFinalizer {
        ZIO.ifZIO(bound.terminals.hasUnconfirmedExit)(bound.terminals.shutdown, bound.terminals.retireExited)
      }
      helpers  <- Helpers.make
      network  <- settings.hosts.load
      serial   <- Semaphore.make(1)
      state    <- Ref.make[AcpState](AcpState.Dormant)
      delivery <- Ref.make(initial)
      binding  <- Ref.make(Option.empty[AcpMcp.Attachment])
    yield Runtime(resources, workers, bound, helpers, network, mcpFor(request.tools), serial, state, delivery, binding)

  private def prepareHome(
      session: SessionId,
      history: Option[java.util.UUID],
  ): ZIO[Scope, HarnessFailure, Option[GrokHome.Prepared]] =
    ZIO.foreach(history) { historyId =>
      withHomeDiagnostic(homes.open(historyId)).tap(prepared => grant(session, prepared.path))
    }

  private def grant(session: SessionId, path: Path): ZIO[Scope, HarnessFailure, Unit] =
    ZIO
      .fromEither(ManagedDir.from(path))
      .tapError(_ => ZIO.logWarning("harness directory was not a usable absolute path"))
      .mapError(_ => incomplete)
      .flatMap(dirs.declare(session, _))

  private def connect(request: SessionRequest, runtime: Runtime, home: Option[GrokHome.Prepared]) =
    acp.open(request.workspace, request.policy, request.ceiling, runtime.grants, runtime.network, request.model, home)

  private def serversFor(workspace: Workspace, grants: McpPolicy): IO[HarnessFailure, Chunk[McpServer]] =
    settings.catalog.load(workspace).map(grants.granted).mapError(_ => HarnessFailure.Protocol(ProtocolFault.Malformed))

  private def initialize(pipe: RpcPipe): IO[HarnessFailure, AcpMcp.Advertised] =
    AcpTurn.setup(SetupPhase.Handshake) {
      pipe.write(Wire.request(1, "initialize", AcpOpen.initialize)) *>
        AcpTurn.await(pipe, 1).flatMap(result => AcpAuth.handshake(pipe, config.auth, result).as(AcpMcp.read(result)))
    }

  private def attach(
      runtime: Runtime,
      session: SessionId,
      allow: Set[Permission],
      advertised: AcpMcp.Advertised,
      mode: AttachMode,
  ): IO[HarnessFailure, Option[AcpMcp.Attachment]] =
    runtime.binding.get.flatMap {
      case Some(current) =>
        mode match
          case AttachMode.Keep  => ZIO.succeed(Some(current))
          case AttachMode.Fresh => ZIO.succeed(Some(current))
          case AttachMode.Renew => renew(runtime, current, advertised)
      case None =>
        mode match
          case AttachMode.Keep                     => ZIO.none
          case AttachMode.Fresh | AttachMode.Renew => bindFresh(runtime, session, allow, advertised)
    }

  private def bindFresh(
      runtime: Runtime,
      session: SessionId,
      allow: Set[Permission],
      advertised: AcpMcp.Advertised,
  ): IO[HarnessFailure, Option[AcpMcp.Attachment]] =
    for
      connection <- SessionGhConnection.mint
      bound      <- github.bind(session, allow, connection)
      attached   <- bound match
        case None         => ZIO.none
        case Some(server) =>
          declared(server, connection, advertised).foldZIO(
            error => github.revoke(server) *> ZIO.fail(error),
            next =>
              runtime.resources.addFinalizer(github.revoke(server)) *> runtime.binding.set(Some(next)).as(Some(next)),
          )
    yield attached

  private def declared(
      server: terret.session.SessionGhId,
      connection: SessionGhConnection,
      advertised: AcpMcp.Advertised,
  ): IO[HarnessFailure, AcpMcp.Attachment] =
    AcpMcp.choose(advertised) match
      case Left(message)    => ZIO.fail(rejected(message))
      case Right(transport) =>
        httpGrant(server, transport).map { grant =>
          AcpMcp.Attachment(server, connection, transport, grant)
        }

  private def renew(
      runtime: Runtime,
      current: AcpMcp.Attachment,
      advertised: AcpMcp.Advertised,
  ): IO[HarnessFailure, Option[AcpMcp.Attachment]] =
    AcpMcp.choose(advertised) match
      case Left(message)                                        => ZIO.fail(rejected(message))
      case Right(AcpMcp.Transport.Http) if sessionGhUrl.isEmpty =>
        ZIO.fail(rejected(AcpMcp.listenerMissing))
      case Right(transport) =>
        for
          connection <- SessionGhConnection.mint
          adopted    <- github.adopt(current.id, connection)
          _          <- ZIO.fail(rejected("GitHub server is no longer bound to this session")).unless(adopted)
          grant      <- httpGrant(current.id, transport)
          next = current.copy(connection = connection, transport = transport, http = grant)
          _ <- runtime.binding.set(Some(next))
        yield Some(next)

  private def httpGrant(
      server: terret.session.SessionGhId,
      transport: AcpMcp.Transport,
  ): IO[HarnessFailure, Option[AcpMcp.HttpGrant]] =
    transport match
      case AcpMcp.Transport.Http =>
        sessionGhUrl match
          case None      => ZIO.fail(rejected(AcpMcp.listenerMissing))
          case Some(url) =>
            github.issue(server).flatMap {
              case None             => ZIO.fail(rejected("GitHub server is no longer bound to this session"))
              case Some(credential) => ZIO.succeed(Some(AcpMcp.HttpGrant(url, credential)))
            }
      case AcpMcp.Transport.Official | AcpMcp.Transport.Sdk => ZIO.none

  private def declared(params: Json, attachment: Option[AcpMcp.Attachment]): IO[HarnessFailure, Json] =
    ZIO.fromEither(AcpMcp.install(params, attachment)).mapError(rejected)

  private def dispatch(attachment: Option[AcpMcp.Attachment])(
      _requestId: Json,
      method: String,
      params: Json,
  ): IO[HarnessFailure, AcpMcp.Dispatch] =
    attachment match
      case Some(bound) => AcpMcp.answer(github, bound, method, params)
      case None        => ZIO.succeed(AcpMcp.Dispatch.Skip)

  private def rejected(message: String): HarnessFailure =
    HarnessFailure.Protocol(ProtocolFault.Adapter(message))

  private def generationOf(lifetime: Scope.Closeable, pipe: RpcPipe, servers: Chunk[McpServer]): UIO[Generation] =
    for
      nextId  <- Ref.make(3)
      initial <- Signals.make
      signals <- Ref.make(initial)
    yield Generation(lifetime, pipe, servers, nextId, signals)

  final class Session private[GrokHarness] (
      id: SessionId,
      request: SessionRequest,
      identity: Ref[GrokContinuation],
      reference: ContinuationRef,
      reservation: Option[GrokHome.Reservation],
      runtime: Runtime,
  ) extends HarnessSession:
    val model: Option[ModelKey]         = request.model
    val continuation: SavedContinuation = SavedContinuation.Saved(reference)

    def release: UIO[Unit] =
      runtime.resources.close(Exit.unit) *> GrokHarness.this.release(reference)

    override def commitAdmission(receipt: CheckpointReceipt): UIO[Unit] = receipt match
      case CheckpointReceipt.Durable      => ZIO.foreachDiscard(reservation)(_.retain)
      case CheckpointReceipt.ProcessLocal => ZIO.unit

    def prepare(ref: TurnRef, prompt: Prompt, output: TurnOutput): ZIO[Scope, HarnessFailure, HarnessTurn] =
      for
        _         <- ZIO.fail(incomplete).unless(ref.session == id)
        halted    <- Promise.make[Nothing, Unit]
        done      <- Promise.make[Nothing, Unit]
        status    <- Ref.make(TurnStatus.Prepared)
        cancelled <- Ref.make(false)
        sent      <- Ref.make(Option.empty[(Generation, GrokSessionId)])
        operation = Operation(cancelled, halted, sent)
        _ <- ZIO.addFinalizer {
          status.getAndSet(TurnStatus.Closed).flatMap {
            case TurnStatus.Running                      => operation.stop *> done.await
            case TurnStatus.Prepared | TurnStatus.Closed => ZIO.unit
          }
        }
      yield new HarnessTurn:
        def stop: UIO[Unit] = operation.stop

        def run: IO[TurnFailure, HarnessOutcome] =
          ZIO.uninterruptibleMask { restore =>
            status
              .modify {
                case TurnStatus.Prepared => (true, TurnStatus.Running)
                case other               => (false, other)
              }
              .flatMap {
                case true =>
                  restore {
                    ZIO.acquireReleaseWith(execute(prompt, output, operation).interruptible.forkIn(runtime.workers))(
                      _.interrupt
                    )(_.join)
                  }.ensuring(done.succeed(()))
                case false => ZIO.fail(TurnFailure.Adapter(incomplete))
              }
          }

    private def execute(prompt: Prompt, output: TurnOutput, operation: Operation): IO[TurnFailure, HarnessOutcome] =
      runtime.serial.withPermit {
        val run = Ref.make(HarnessOutcome.Failed(incomplete): HarnessOutcome).flatMap { outcome =>
          val events = config.transport match
            case GrokTransport.Cli                                   => cliTurn(prompt, output, operation.cancelled)
            case GrokTransport.AcpStdio | GrokTransport.AcpWebSocket => acpTurn(prompt, output, operation)
          Retain.coalesce(events)(emit(output, _)).runForeach {
            case event: Event.Output        => output.emit(event)
            case Event.TurnFinished(result) => ZIO.fromEither(normalize(result)).flatMap(outcome.set)
            case _                          => ZIO.unit
          } *> outcome.get
        }
        ZIO
          .ifZIO(operation.halted.isDone)(
            ZIO.succeed(HarnessOutcome.Cancelled),
            run.raceFirst(operation.halted.await.as(HarnessOutcome.Cancelled)),
          )
          .onExit {
            case Exit.Success(HarnessOutcome.Cancelled) => runtime.helpers.cancel *> dispose(operation, StopMode.Cancel)
            case Exit.Success(HarnessOutcome.Failed(HarnessFailure.Protocol(ProtocolFault.Rejected(_)))) |
                Exit.Failure(_) =>
              runtime.helpers.cancel *> dispose(operation, StopMode.Discard)
            case Exit.Success(_) => runtime.helpers.clear
          }
          .ensuring(armIdle)
      }

    override def hydrate(mode: HydrationMode): ZIO[Scope, HarnessFailure, Chunk[Event.Output]] =
      config.transport match
        case GrokTransport.Cli                                   => super.hydrate(mode)
        case GrokTransport.AcpStdio | GrokTransport.AcpWebSocket =>
          runtime.serial.withPermit(acquireAcp(mode).map(_._2).ensuring(armIdle))

    override def checkRetirement: ZIO[Scope, HarnessFailure, Unit] =
      runtime.bound.terminals.reserveRetirement.mapError(_ => HarnessFailure.Protocol(ProtocolFault.Refused))

    private[grok] def helperSeat(callId: String): UIO[Option[Confinement]] = runtime.helpers.seat(callId)

    private def cliTurn(prompt: Prompt, output: TurnOutput, cancelled: Ref[Boolean]): ZStream[Any, TurnFailure, Event] =
      ZStream.unwrapScoped {
        for
          remote  <- identity.get
          started <- admitLocal(remote, output)
          argv = Launch.cli(
            config,
            remote.session,
            prompt,
            started == Delivery.MayHaveSent,
            request.policy,
            request.ceiling,
            runtime.grants,
            runtime.network,
            request.model,
          )
          found <- prepareHome(id, remote.history).mapError(TurnFailure.Adapter(_))
          home  <- ZIO.fromOption(found).orElseFail(TurnFailure.Adapter(incomplete))
          _     <- checkpointDispatch(output, remote)
          child <- ZIO.uninterruptibleMask { restore =>
            val run = LineRpc.cli(spawner.spawn(argv.command, argv.args, request.workspace, home.path))
            // CLI sends the prompt in argv. Readiness failure cannot prove the child never received it.
            ZIO.interrupt.whenZIO(cancelled.get) *> runtime.delivery.set(Delivery.MayHaveSent) *>
              restore(run).mapError(_ => TurnFailure.Adapter(incomplete))
          }
        yield CliTurn.events(child, cancelled).mapError(TurnFailure.Adapter(_))
      }

    private def admitLocal(remote: GrokContinuation, output: TurnOutput): IO[TurnFailure, Delivery] =
      runtime.delivery.get.flatMap {
        case Delivery.Released                        => ZIO.fail(TurnFailure.Adapter(HarnessFailure.BadResume))
        case Delivery.Unsent if reservation.isDefined => ZIO.succeed(Delivery.Unsent)
        case saved                                    =>
          remote.history match
            case None          => ZIO.succeed(saved)
            case Some(history) =>
              homes
                .resumable(history, remote.session)
                .foldZIO(
                  {
                    case GrokHomeError.HistoryUnavailable if saved == Delivery.MayHaveSent =>
                      seal(remote, output, "home unavailable", GrokHome.Removal.Kept)
                    case GrokHomeError.HistoryUnavailable =>
                      ZIO.fail(TurnFailure.Adapter(HarnessFailure.BadResume))
                    case other =>
                      withHomeDiagnostic(ZIO.fail(other)).mapError(TurnFailure.Adapter(_))
                  },
                  {
                    case GrokHome.Resume.Ready => runtime.delivery.set(Delivery.MayHaveSent).as(Delivery.MayHaveSent)
                    case blocked               =>
                      saved match
                        case Delivery.Unsent                          => ZIO.succeed(Delivery.Unsent)
                        case Delivery.MayHaveSent | Delivery.Released =>
                          homes.remove(history).flatMap(seal(remote, output, reason(blocked), _))
                  },
                )
      }

    private def reason(blocked: GrokHome.Resume): String = blocked match
      case GrokHome.Resume.Ready       => "summary missing"
      case GrokHome.Resume.Missing     => "summary missing"
      case GrokHome.Resume.SummaryLink => "summary is a symlink"
      case GrokHome.Resume.SessionLink => "session directory is a symlink"

    private def seal(
        remote: GrokContinuation,
        output: TurnOutput,
        why: String,
        removal: GrokHome.Removal,
    ): IO[TurnFailure, Nothing] =
      val action = removal match
        case GrokHome.Removal.Removed => "removed home"
        case GrokHome.Removal.Absent  => "nothing to remove"
        case GrokHome.Removal.Kept    => "left the directory in place"
      val history  = remote.history.fold("")(_.toString)
      val released = remote.copy(delivery = Delivery.Released)
      ZIO.logWarning(s"cannot resume Grok session $id ($why); $action $history") *>
        ZIO.fromEither(released.ref).mapError(TurnFailure.Adapter(_)).flatMap { ref =>
          output.checkpoint(ref) *> identity.set(released) *> runtime.delivery.set(Delivery.Released)
        } *> ZIO.fail(TurnFailure.Adapter(HarnessFailure.BadResume))

    private def checkpointDispatch(output: TurnOutput, remote: GrokContinuation): IO[TurnFailure, Unit] =
      remote.delivery match
        case Delivery.MayHaveSent | Delivery.Released => ZIO.unit
        case Delivery.Unsent                          =>
          val pending = remote.copy(delivery = Delivery.MayHaveSent)
          // Clear the durable never-sent marker before attempting any wire or argv delivery.
          ZIO.fromEither(pending.ref).mapError(TurnFailure.Adapter(_)).flatMap(output.checkpoint) *>
            identity.set(pending)

    private def acpTurn(prompt: Prompt, output: TurnOutput, operation: Operation): ZStream[Any, TurnFailure, Event] =
      ZStream.unwrap {
        for
          remote     <- identity.get
          _          <- admitLocal(remote, output)
          generation <- forPrompt.mapError(TurnFailure.Adapter(_))
          current    <- identity.get
          _          <- checkpointDispatch(output, current)
          number     <- generation.nextId.getAndUpdate(_ + 1)
          signals    <- generation.signals.get
          context    <- protocolScope(generation, signals, runtime.helpers, operation.cancelled, emit(output, _))
          body = SessionPrompt(current.session.value, Chunk(PromptText("text", prompt.text)))
        yield ZStream.fromZIO {
          ZIO
            .uninterruptibleMask { restore =>
              ZIO.interrupt.whenZIO(operation.cancelled.get) *> runtime.delivery.set(Delivery.MayHaveSent) *>
                operation.sent.set(Some(generation -> current.session)) *>
                restore(generation.pipe.write(Wire.request(number, "session/prompt", body)))
            }
            .mapError(TurnFailure.Adapter(_))
        } *> AcpTurn.prompt(generation.pipe, Json.Num(number), context).mapError(TurnFailure.Adapter(_))
      }

    private def dispose(operation: Operation, mode: StopMode): UIO[Unit] =
      operation.sent.getAndSet(None).flatMap { held =>
        ZIO.foreachDiscard(held) { (generation, session) =>
          val notify = mode match
            case StopMode.Discard => ZIO.unit
            case StopMode.Cancel  =>
              val frame = Wire.notify("session/cancel", SessionRef(session.value))
              generation.pipe.write(frame).ignore.timeout(1.second).unit.interruptible
          // ACP updates have no prompt identifier, so a cut-short exchange cannot share its pipe.
          notify.ensuring(closeGeneration(generation, Exit.unit))
        }
      }

    private def forPrompt: IO[HarnessFailure, Generation] =
      def loadPrior = acquireAcp(HydrationMode.Discard).map(_._1)
      identity.get.flatMap { remote =>
        remote.context match
          case Context.Stdio(history) =>
            runtime.acp.get.zip(runtime.delivery.get).flatMap {
              case (AcpState.Dormant, Delivery.Released) => ZIO.fail(HarnessFailure.BadResume)
              case (AcpState.Dormant, Delivery.Unsent)   =>
                withHomeDiagnostic(homes.resumable(history, remote.session)).flatMap {
                  case GrokHome.Resume.Ready                                                               => loadPrior
                  case GrokHome.Resume.Missing | GrokHome.Resume.SummaryLink | GrokHome.Resume.SessionLink =>
                    replaceEmpty(history)
                }
              case _ => loadPrior
            }
          case Context.Cli(_) | Context.Socket(_, _) => loadPrior
      }

    private def replaceEmpty(history: java.util.UUID): IO[HarnessFailure, Generation] =
      ZIO.uninterruptibleMask { restore =>
        runtime.resources.fork.flatMap { lifetime =>
          val opened = createRemote(id, request, runtime, lifetime, Context.Stdio(history), Some(history))
          restore(lifetime.extend(opened))
            .onExit {
              case Exit.Success(_) => ZIO.unit
              case failure         => lifetime.close(failure)
            }
            .flatMap { (generation, remote, _) =>
              // Keep the same candidate across an interrupted checkpoint, which may already be durable.
              identity.set(remote) *> runtime.acp.set(AcpState.Ready(generation)).as(generation)
            }
        }
      }

    private def acquireAcp(mode: HydrationMode): IO[HarnessFailure, (Generation, Chunk[Event.Output])] =
      def warm(generation: Generation) =
        mode match
          case HydrationMode.Stage(_) =>
            val restored = for
              number     <- generation.nextId.getAndUpdate(_ + 1)
              attachment <- attach(runtime, id, request.ceiling.allow, AcpMcp.none, AttachMode.Keep)
              entries    <- load(generation, number, mode, attachment)
            yield generation -> entries
            restored.onExit {
              case Exit.Success(_) => ZIO.unit
              case failed          => closeGeneration(generation, failed)
            }
          case HydrationMode.Discard => ZIO.succeed(generation -> Chunk.empty)

      ZIO.uninterruptibleMask { restore =>
        runtime.acp.get.flatMap {
          case AcpState.Ready(generation)       => restore(warm(generation))
          case AcpState.Idle(generation, reset) =>
            reset.succeed(()) *> runtime.acp.set(AcpState.Ready(generation)) *> restore(warm(generation))
          case AcpState.Dormant =>
            runtime.resources.fork.flatMap { attempt =>
              val opened = for
                current    <- identity.get
                servers    <- serversFor(request.workspace, runtime.grants)
                home       <- prepareHome(id, current.history)
                pipe       <- connect(request, runtime, home)
                generation <- generationOf(attempt, pipe, servers)
                advertised <- initialize(pipe)
                attachment <- attach(runtime, id, request.ceiling.allow, advertised, AttachMode.Renew)
                entries    <- load(generation, 2, mode, attachment)
              yield (generation, entries)
              restore(attempt.extend(opened))
                .onExit {
                  case Exit.Success(_) => ZIO.unit
                  case failed          => attempt.close(failed)
                }
                .tap(result => runtime.acp.set(AcpState.Ready(result._1)))
            }
        }
      }
    end acquireAcp

    private def load(
        generation: Generation,
        number: Int,
        mode: HydrationMode,
        attachment: Option[AcpMcp.Attachment],
    ): IO[HarnessFailure, Chunk[Event.Output]] =
      AcpTurn.setup(SetupPhase.RestoreSession) {
        for
          current <- identity.get
          base = Json.Obj(
            (List(
              "sessionId"  -> Json.Str(current.session.value),
              "cwd"        -> Json.Str(request.workspace.path.toString),
              "mcpServers" -> McpServer.encodeAll(generation.servers),
            ) ++ AcpOpen.approvalMeta(config))*
          )
          body <- declared(base, attachment)
          send = generation.pipe.write(Wire.request(number, "session/load", body))
          signals   <- Signals.make
          cancelled <- Ref.make(false)
          helpers   <- Helpers.make
          entries   <- mode match
            case HydrationMode.Discard =>
              protocolScope(generation, signals, helpers, cancelled, _ => ZIO.unit).flatMap { scope =>
                (send *> AcpTurn.load(generation.pipe, Json.Num(number), scope).runDrain).as(Chunk.empty)
              }
            case HydrationMode.Stage(bound) =>
              Ref.make((Queue.empty[Event.Output], 0)).flatMap { staged =>
                def stage(event: Event): UIO[Unit] = event match
                  case output: Event.Output =>
                    staged.update { (events, count) =>
                      val added = events.enqueue(output)
                      if count == bound.limit then (added.drop(1), count) else (added, count + 1)
                    }
                  case _ => ZIO.unit
                protocolScope(generation, signals, helpers, cancelled, stage).flatMap { scope =>
                  send *> Retain
                    .coalesce(AcpTurn.load(generation.pipe, Json.Num(number), scope))(stage)
                    .runForeach(stage) *>
                    staged.get.map((events, _) => Chunk.fromIterable(events))
                }
              }
          _ <- generation.signals.set(signals)
        yield entries
      }

    private[GrokHarness] def armIdle: UIO[Unit] = config.transport match
      case GrokTransport.Cli | GrokTransport.AcpWebSocket => ZIO.unit
      case GrokTransport.AcpStdio                         =>
        runtime.acp.get.flatMap {
          case AcpState.Ready(generation) =>
            for
              reset <- Promise.make[Nothing, Unit]
              _     <- runtime.acp.set(AcpState.Idle(generation, reset))
              _     <- (ZIO
                .sleep(config.idleTimeout.duration)
                .as(true)
                .raceFirst(reset.await.as(false))
                .flatMap(elapsed => expire(reset).when(elapsed)))
                .interruptible
                .forkIn(runtime.workers)
            yield ()
          case AcpState.Dormant | AcpState.Idle(_, _) => ZIO.unit
        }.uninterruptible

    private def expire(reset: Promise[Nothing, Unit]): UIO[Unit] =
      runtime.serial.withPermit {
        runtime.acp.get.flatMap {
          case AcpState.Idle(generation, current) if current == reset =>
            releaseBinding *> closeGeneration(generation, Exit.unit)
          case _ => ZIO.unit
        }.uninterruptible
      }

    /** Idle expiry drops this process's bearer. The Terret session stays settled and the next process mints a new one.
      */
    private def releaseBinding: UIO[Unit] =
      runtime.binding.get.flatMap {
        case None        => ZIO.unit
        case Some(bound) => github.revoke(bound.id) *> runtime.binding.set(None)
      }

    private def closeGeneration(generation: Generation, exit: Exit[Any, Any]): UIO[Unit] =
      generation.lifetime.close(exit) *> runtime.acp.set(AcpState.Dormant)

    private def protocolScope(
        generation: Generation,
        signals: Signals,
        helpers: Helpers,
        cancelled: Ref[Boolean],
        note: Event => UIO[Unit],
    ): UIO[AcpTurn.Scope] =
      dirs.roots(id, settings.readRoots, settings.writeRoots).map { roots =>
        AcpTurn.Scope(
          request.policy,
          request.ceiling,
          request.workspace,
          roots.reads,
          roots.writes,
          settings.files,
          signals.names,
          signals.refusals,
          signals.printed,
          cancelled,
          McpAccess(runtime.grants, generation.servers.map(_.server).toSet),
          runtime.network,
          runtime.bound.sandbox,
          runtime.bound.terminals,
          settings.budget,
          helpers,
          note,
          (_, method, params) =>
            runtime.binding.get.flatMap {
              case Some(bound) => AcpMcp.answer(github, bound, method, params)
              case None        => ZIO.succeed(AcpMcp.Dispatch.Skip)
            },
          gh = settings.gh,
        )
      }
  end Session
end GrokHarness

object GrokHarness:
  private val incomplete = HarnessFailure.Protocol(ProtocolFault.Incomplete)

  private def withHomeDiagnostic[R, A](prepare: ZIO[R, GrokHomeError, A]): ZIO[R, HarnessFailure, A] =
    prepare
      .tapError {
        case GrokHomeError.SourceMalformed(diagnostic) =>
          ZIO.logWarning(s"Grok home preparation failed: ${diagnostic.message}")
        case error => ZIO.logWarning(s"Grok home preparation failed: ${error.productPrefix}")
      }
      .mapError {
        case GrokHomeError.HistoryUnavailable => HarnessFailure.BadResume
        case GrokHomeError.SourceMalformed(_) => HarnessFailure.Protocol(ProtocolFault.Malformed)
        case GrokHomeError.SourceUnreadable | GrokHomeError.HomeUnavailable => incomplete
      }

  private def normalize(outcome: TurnOutcome): Either[TurnFailure, HarnessOutcome] = outcome match
    case TurnOutcome.Completed               => Right(HarnessOutcome.Completed)
    case TurnOutcome.Cancelled               => Right(HarnessOutcome.Cancelled)
    case TurnOutcome.Failed(error)           => Right(HarnessOutcome.Failed(error))
    case TurnOutcome.CheckpointFailed(error) => Left(TurnFailure.Checkpoint(error))

  private def emit(output: TurnOutput, event: Event): UIO[Unit] = event match
    case event: Event.Output => output.emit(event)
    case _                   => ZIO.unit

  private enum TurnStatus:
    case Prepared, Running, Closed

  private enum StopMode:
    case Cancel, Discard

  private enum AcpState:
    case Dormant
    case Ready(generation: Generation)
    case Idle(generation: Generation, reset: Promise[Nothing, Unit])

  private enum AttachMode:
    case Fresh, Renew, Keep

  private final case class Generation(
      lifetime: Scope.Closeable,
      pipe: RpcPipe,
      servers: Chunk[McpServer],
      nextId: Ref[Int],
      signals: Ref[Signals],
  )

  private final case class Operation(
      cancelled: Ref[Boolean],
      halted: Promise[Nothing, Unit],
      sent: Ref[Option[(Generation, GrokSessionId)]],
  ):
    def stop: UIO[Unit] = (cancelled.set(true) *> halted.succeed(())).uninterruptible.unit

  private final case class Signals(
      names: Ref[Map[String, ToolName]],
      refusals: Ref[Map[String, String]],
      printed: Ref[Map[String, String]],
  )

  private object Signals:
    def make: UIO[Signals] = for
      names    <- Ref.make(Map.empty[String, ToolName])
      refusals <- Ref.make(Map.empty[String, String])
      printed  <- Ref.make(Map.empty[String, String])
    yield Signals(names, refusals, printed)

  private final case class Runtime(
      resources: Scope.Closeable,
      workers: Scope,
      bound: SessionBound,
      helpers: Helpers,
      network: NetworkPolicy,
      grants: McpPolicy,
      serial: Semaphore,
      acp: Ref[AcpState],
      delivery: Ref[GrokContinuation.Delivery],
      binding: Ref[Option[AcpMcp.Attachment]],
  )

  private final case class Settings(
      writeRoots: Chunk[Workspace],
      mcp: McpPolicy,
      catalog: McpCatalog,
      hosts: HostAllowlist,
      readRoots: Chunk[Workspace],
      files: FileRoots,
      budget: CommandBudget,
      gh: Set[SessionGhSide],
  )

  def make(
      config: GrokConfig,
      spawner: Spawner,
      acp: AcpOpen,
      writeRoots: Chunk[Workspace] = Chunk.empty,
      mcp: McpPolicy = McpPolicy.empty,
      catalog: McpCatalog = McpCatalog.empty,
      hosts: HostAllowlist = HostAllowlist.closed,
      readRoots: Chunk[Workspace] = Chunk.empty,
      files: FileRoots = FileRoots.live,
      sandbox: ShellSandbox,
      denials: SandboxLog = SandboxLog.quiet,
      budget: CommandBudget = CommandBudget.default,
      homes: GrokHome,
      github: SessionGhPort = SessionGhPort.closed,
      sessionGhUrl: Option[String] = None,
      gh: Set[SessionGhSide] = Set.empty,
  ): UIO[GrokHarness] =
    build(
      config,
      spawner,
      acp,
      SessionSandboxes.shared(sandbox, denials, budget),
      writeRoots,
      mcp,
      catalog,
      hosts,
      readRoots,
      files,
      budget,
      homes,
      github,
      sessionGhUrl,
      gh,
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
      readRoots: Chunk[Workspace] = Chunk.empty,
      files: FileRoots = FileRoots.live,
      budget: CommandBudget = CommandBudget.default,
      homes: GrokHome,
      github: SessionGhPort = SessionGhPort.closed,
      sessionGhUrl: Option[String] = None,
      gh: Set[SessionGhSide] = Set.empty,
  ): UIO[GrokHarness] =
    ManagedDirs.make.map { dirs =>
      GrokHarness(
        config,
        spawner,
        acp,
        Settings(writeRoots, mcp, catalog, hosts, readRoots, files, budget, gh),
        sandboxes,
        homes,
        github,
        dirs,
        sessionGhUrl,
      )
    }

  def layer(
      config: GrokConfig,
      writeRoots: Chunk[Workspace] = Chunk.empty,
      mcp: McpPolicy = McpPolicy.empty,
      catalog: McpCatalog = McpCatalog.live,
      network: NetworkPolicy = NetworkPolicy.empty,
      readRoots: Chunk[Workspace] = Chunk.empty,
      root: Option[Workspace] = None,
      budget: CommandBudget = CommandBudget.default,
      worktreeRoot: Option[Path] = None,
      sessionGhUrl: Option[String] = None,
      closedPorts: Chunk[Int] = Chunk.empty,
      gh: Set[SessionGhSide] = Set.empty,
  ): ZLayer[Scope & GrokHome & Spawner & SessionGhPort, SandboxError, Harness] =
    val services = ZLayer.succeed(config) ++ ZLayer.service[Spawner]
    (services ++ (services >>> AcpOpen.layer) ++ ZLayer.service[GrokHome]) >>> ZLayer.scoped {
      for
        acp     <- ZIO.service[AcpOpen]
        spawner <- ZIO.service[Spawner]
        homes   <- ZIO.service[GrokHome]
        github  <- ZIO.service[SessionGhPort]
        denials <- SandboxLog.spawn
        harness <- build(
          config,
          spawner,
          acp,
          SessionSandboxes.fresh(
            FileRoots.home,
            root.map(_.path),
            denials,
            budget,
            worktreeRoot = worktreeRoot,
            closedPorts = closedPorts,
          ),
          writeRoots,
          mcp,
          catalog,
          HostAllowlist.fixed(network),
          readRoots,
          budget = budget,
          homes = homes,
          github = github,
          sessionGhUrl = sessionGhUrl,
          gh = gh,
        )
      yield harness: Harness
    }
end GrokHarness
