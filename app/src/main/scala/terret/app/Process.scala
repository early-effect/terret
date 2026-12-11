package terret.app

import heddle.Server
import heddle.client.Client
import heddle.crypto.{Digest, P256}
import heddle.http.Response
import heddle.mcp.approval.{ChallengeStore, StepUp, WebAuthnVerifier}
import heddle.mcp.events.{Events, StoreError, SubscriptionStore, WebhookTransport}
import heddle.oauth.passkey.{PasskeyPolicy, PasskeyStoreError, Passkeys}
import heddle.route.Routes
import heddle.server.Port
import terret.Terret
import terret.config.TerretConfig
import terret.catalog.{AliasCatalog, BearerMint, ContextStrategy}
import terret.session.SessionIndex
import terret.harness.{ContinuationSupport, Harness}
import terret.grok.GrokStepUpModel
import terret.hooks.Hooks
import terret.model.{ModelCatalog, ModelKey}
import terret.app.watch.{
  BrowserLogin,
  CsrfTokens,
  GithubLogin,
  PasskeyEnrollment,
  PasskeyLogin,
  Steer,
  WatchApprovals,
  WatchAuth,
  WatchBootstrap,
  WatchEnrollment,
  ModelLoads,
  WatchRoutes,
  WatchSessions,
  WatchStreams,
}
import terret.github.Gh
import terret.mcp.{
  EventKeep,
  EventsKey,
  HttpStepUp,
  McpApprovalQueue,
  McpStepUpAuthorization,
  MilestoneEvents,
  Served,
  SessionGh,
  StepUpClassifier,
  TerretMcp,
}
import terret.milestone.{MilestoneGate, Milestones}
import zio.{Chunk, Config, ExecutionStrategy, Exit, Scope, UIO, ULayer, ZEnvironment, ZIO, ZLayer}

import java.nio.file.Path

object Process:
  def listen(
      config: ProcessConfig,
      gate: MilestoneGate,
      tunnel: Option[CloudflareRun] = None,
  ): ZIO[Harness & ModelCatalog & Scope & SessionGh, ProcessError, Unit] =
    ZIO.serviceWithZIO[Harness] { harness =>
      ZIO.serviceWithZIO[SessionGh](github => listen(config, harness, gate, github, tunnel))
    }

  def listen(
      config: ProcessConfig,
      harness: Harness,
      gate: MilestoneGate,
      github: SessionGh,
      tunnel: Option[CloudflareRun],
  ): ZIO[ModelCatalog & Scope, ProcessError, Unit] =
    ZIO.scoped {
      prepared(config, harness, gate, github).flatMap { prepared =>
        val ingress = config.listen match
          case Listen.Stdio =>
            sessionGithub(config, github) *> prepared.app.served.mcp.stdio().mapError(ProcessError.Stdio(_))
          case Listen.Http(host, port) =>
            sessionGithub(config, github) *> endpoint(prepared.app, config, host, port) *>
              CloudflareRun.watch(tunnel) *> ZIO.never
        withIngress(prepared)(ingress)
      }
    }

  /** Bind HTTP and leave the socket open until the scope closes. */
  def bind(
      config: ProcessConfig,
      harness: Harness,
      github: SessionGh = SessionGh.inactive,
  ): ZIO[ModelCatalog & Scope, ProcessError, Server] =
    config.listen match
      case Listen.Stdio            => ZIO.fail(ProcessError.Listen("stdio"))
      case Listen.Http(host, port) =>
        ZIO.uninterruptibleMask { restore =>
          ZIO.scopeWith(_.forkWith(ExecutionStrategy.Sequential)).flatMap { owner =>
            restore(owner.extend {
              for
                gate   <- MilestoneGate.make
                ready  <- prepared(config, harness, gate, github)
                server <- withIngress(ready)(sessionGithub(config, github) *> endpoint(ready.app, config, host, port))
              yield server
            }).onExit {
              case Exit.Success(_)           => ZIO.unit
              case failure @ Exit.Failure(_) => owner.close(failure)
            }
          }
        }

  private def prepared(
      config: ProcessConfig,
      harness: Harness,
      gate: MilestoneGate,
      github: SessionGh,
  ): ZIO[ModelCatalog & Scope, ProcessError, Running] =
    for
      publisher <- ZIO.scopeWith(_.forkWith(ExecutionStrategy.Sequential))
      app       <- assemble(config, harness, gate, github)
      env       <- publisher.extend(publish(app.served, app.terret, gate, config))
    yield Running(app, env)

  private def withIngress[A](app: Running)(ingress: ZIO[Gate & Scope, ProcessError, A]): ZIO[Scope, ProcessError, A] =
    ZIO.environment[Scope].flatMap(scope => ingress.provideEnvironment(app.env ++ scope))

  private def endpoint(
      app: Prepared,
      config: ProcessConfig,
      host: String,
      port: Int,
  ): ZIO[Gate & Scope, ProcessError, Server] =
    ZIO.fromEither(app.key.toRight(ProcessError.KeyMissing)).flatMap { key =>
      http(app, config, host, port, key)
    }

  private def http(
      app: Prepared,
      config: ProcessConfig,
      host: String,
      port: Int,
      key: EventsKey,
  ): ZIO[Gate & Scope, ProcessError, Server] =
    for
      mint     <- BearerMint.live(app.aliases)
      upstream <- Client.live.build.mapError(ProcessError.UpstreamClient(_)).map(_.get[Client])
      served = ProxyRoutes.routes(app.aliases, mint, upstream, ContextStrategy.failClosed, key) ++ app.served.routes
      tunnel <- ZIO.foreach(config.watchAuth.listener(config.access)) { watchPort =>
        for
          streams    <- WatchStreams.make
          loads      <- ModelLoads.make
          csrf       <- CsrfTokens.make
          steer      <- Steer.make(app.terret, Chunk.from(config.root))
          enrollment <- ZIO.service[PasskeyEnrollment]
          browser    <- browserLogin(config.watchAuth, enrollment)
          decisions  <- ZIO.foreach(app.approvals) { queue =>
            ZIO
              .service[WatchApprovals]
              .provide(
                ZLayer.succeed(queue),
                Digest.live,
                P256.live,
                ZLayer.succeed(enrollment.store),
                WatchApprovals.layer(enrollment.policy),
              )
          }
          (login, setup) = browser
          auth           = WatchAuth(config.access.nonEmpty, login, csrf, enrollment.policy.origins)
          routes         = HttpStepUp.watch(
            WatchRoutes.routes(
              app.terret,
              streams,
              steer,
              csrf,
              enrollment.state,
              app.approvals,
              app.aliases,
              app.known,
              loads = loads,
              workspaces = Chunk.from(config.root),
            ),
            enrollment.policy,
            login.map(_.site).toSet,
          ) ++ WatchEnrollment.routes(enrollment, csrf)
          watch = decisions.fold(routes)(controls => routes ++ controls.routes(streams, csrf))
        yield (Ingress.tunnel(served, watch, WatchRoutes.assets, key, auth), watchPort, setup)
      }
      local <- bind(Ingress.local(served, key), host, port)
      _     <- ZIO.foreachDiscard(tunnel) { (routes, watchPort, setup) =>
        bind(routes, AccessConfig.TunnelHost, watchPort) *>
          ZIO.consoleWith(_.printLine(s"http://${AccessConfig.TunnelHost}:$watchPort/watch")).ignore *>
          ZIO.foreachDiscard(setup) { (origin, code) =>
            ZIO
              .consoleWith(
                _.printLineError(
                  s"Watch first passkey setup: open $origin/watch/login and enter this one-time code: $code"
                )
              )
              .ignore
          }
      }
    yield local

  private def browserLogin(
      config: WatchAuthSettings,
      enrollment: PasskeyEnrollment,
  ): ZIO[Scope, ProcessError, (Option[BrowserLogin], Option[(String, String)])] =
    config.origin.filter(_ => config.native || config.github.nonEmpty) match
      case None         => ZIO.succeed((None, None))
      case Some(origin) =>
        for
          sessions <- WatchSessions.make.mapError(ProcessError.WatchCrypto(_))
          native   <- ZIO.when(config.native)(
            ZIO.service[ChallengeStore].provide(ChallengeStore.memory).map(PasskeyLogin(enrollment, _))
          )
          github <- ZIO.foreach(config.github) { settings =>
            Client.live.build
              .mapError(ProcessError.WatchGithubClient(_))
              .flatMap(env => GithubLogin.make(settings, origin, env.get[Client]))
          }
          bootstrap <- if config.native then WatchBootstrap.start(enrollment) else ZIO.none
        yield (
          Some(new BrowserLogin(origin, sessions, native, github, bootstrap.map(_._1))),
          bootstrap.map((_, code) => origin.value -> code),
        )

  private def sessionGithub(config: ProcessConfig, github: SessionGh): ZIO[Scope, ProcessError, Unit] =
    ZIO.foreachDiscard(config.sessionGh) { listen =>
      bind(terret.mcp.SessionGhHttp.routes(listen, github), "127.0.0.1", listen.port).unit
    }

  private def bind[R](
      routes: Routes[R, Response],
      host: String,
      port: Int,
  ): ZIO[R & Scope, ProcessError, Server] =
    for
      bound  <- ZIO.fromEither(Port.make(port).left.map(_ => ProcessError.Port(port)))
      server <- Server
        .install(routes, Server.Config.default.copy(host = host, port = bound))
        .mapError(ProcessError.Server(_))
    yield server

  private def openCatalog(state: Option[Path]): ZIO[Any, ProcessError, AliasCatalog] =
    state match
      case None      => ZIO.succeed(AliasCatalog.empty)
      case Some(dir) =>
        AliasCatalog.files(dir).mapError(ProcessError.Catalog(_)).flatMap { catalog =>
          catalog.list.mapError(ProcessError.Catalog(_)).as(catalog)
        }

  private def sessionsOf(support: ContinuationSupport, state: Option[Path]): UIO[SessionIndex] =
    (support, state) match
      case (ContinuationSupport.Durable, Some(dir)) => SessionIndex.file(SessionFiles.file(dir))
      case (ContinuationSupport.ProcessLocal, _) | (ContinuationSupport.Durable, None) =>
        ZIO.succeed(SessionIndex.empty)

  private def assemble(
      config: ProcessConfig,
      harness: Harness,
      gate: MilestoneGate,
      github: SessionGh,
  ): ZIO[ModelCatalog & Scope, ProcessError, Prepared] =
    for
      key     <- loadKey(config)
      aliases <- openCatalog(config.state)
      catalog <- ZIO.service[ModelCatalog]
      index   <- sessionsOf(harness.capabilities.continuation, config.state)
      terret  <- Terret.make(
        harness,
        TerretConfig(
          config.policy,
          config.root,
          worktreeRoot = config.worktreeRoot,
          retireAfter = config.retireAfter,
        ),
        Hooks.identity,
        gate,
        catalog,
        config.budget.stall,
        config.budget.progress,
        index,
        config.journal,
      )
      surface <- ToolRuntime.make(config)
      gh      <- ZIO.service[Gh].provide(Gh.live(config.root.map(_.path), Some(config.worktreeRoot.path)))
      _       <- github.install(terret, gh, config.gh)
      _       <- terret.bindCloser(github.revokeSession)
      _       <- terret.armRetirement
      removalAccess = config.listen match
        case Listen.Stdio   => TerretMcp.RemovalAccess.TrustedStdio
        case _: Listen.Http => TerretMcp.RemovalAccess.RequireKey
      approvals <- ZIO.foreach(approvalOrigin(config)) { origin =>
        McpApprovalQueue.make(config.passkey.approvalTimeout, s"${origin.value}/watch")
      }
      authorization <- (classifier(config) >>> McpStepUpAuthorization.layer(
        config.passkey.mcpStepUp.policy,
        config.approvedReads,
        config.passkey.mcpStepUp.classifierTimeout,
      )).build.map(_.get[McpStepUpAuthorization])
      served <- ZIO
        .fromEither(
          TerretMcp.served(
            terret,
            config.version,
            config.events,
            key,
            surface,
            gh,
            config.gh,
            removalAccess = removalAccess,
            approvals = approvals,
            authorization = Some(authorization),
            aliases = aliases,
          )
        )
        .mapError(ProcessError.Mcp(_))
    yield Prepared(served, terret, key, approvals, aliases, catalog)

  private def classifier(config: ProcessConfig): ULayer[StepUpClassifier] =
    val settings = config.passkey.mcpStepUp
    if !settings.policy.enabled then StepUpClassifier.layer
    else
      settings.classifier match
        case McpStepUpSettings.Classifier.Disabled => StepUpClassifier.layer
        case McpStepUpSettings.Classifier.Rules    => StepUpClassifier.deterministicLayer
        case McpStepUpSettings.Classifier.Grok     =>
          ZLayer.scoped {
            Client.live.build.either.map { result =>
              val model = result match
                case Right(env) =>
                  val key = settings.classifierModel match
                    case None      => Right(None)
                    case Some(raw) => ModelKey.from(raw).map(Some(_))
                  key match
                    case Left(_) =>
                      (_: String, _: String) => ZIO.fail(StepUpClassifier.ModelError.Unavailable)
                    case Right(chosen) =>
                      val infer = GrokStepUpModel.live(config.grokConfig, chosen, env.get[Client])
                      (instructions: String, metadata: String) =>
                        infer(instructions, metadata).mapError {
                          case GrokStepUpModel.Error.Unavailable     => StepUpClassifier.ModelError.Unavailable
                          case GrokStepUpModel.Error.InvalidResponse => StepUpClassifier.ModelError.InvalidResponse
                        }
                case Left(_) => (_: String, _: String) => ZIO.fail(StepUpClassifier.ModelError.Unavailable)
              StepUpClassifier.withModel(model, settings.classifierTimeout)
            }
          }

  private def approvalOrigin(config: ProcessConfig): Option[WatchOrigin] =
    config.listen match
      case Listen.Http(_, _)
          if config.passkey.mcpStepUp.policy.enabled && config.watchAuth.listener(config.access).nonEmpty =>
        val policy        = config.passkey
        val accessOrigins =
          config.access.toList.flatMap(_ => policy.origins.toList.sorted.flatMap(WatchOrigin.from(_).toOption))
        (config.watchAuth.origin.toList ++ accessOrigins)
          .find(origin => policy.origins.contains(origin.value) && origin.acceptsRpId(policy.rpId))
      case Listen.Http(_, _) | Listen.Stdio => None

  /** Stdio with a source still reads it, so a world-readable file fails before the pipe opens. */
  private def loadKey(config: ProcessConfig): ZIO[Any, ProcessError, Option[EventsKey]] =
    ZIO.fromEither(KeyGate.ready(config.listen, config.key)).flatMap {
      case None         => ZIO.succeed(None)
      case Some(source) => SecretStore.load(source).mapBoth(ProcessError.Key(_), Some(_)).provide(Keychain.live)
    }

  private def publish(
      served: Served,
      terret: Terret,
      gate: MilestoneGate,
      config: ProcessConfig,
  ): ZIO[Scope, ProcessError, ZEnvironment[Gate]] =
    val layers =
      served.mcp.eventsLayer(
        SubscriptionStore.file(
          config.subscriptions.toString,
          config.events.ttl.maxSubscriptions,
        )
      ) ++
        WebhookTransport.live ++
        Milestones.live ++
        access(config) ++
        AuthLog.live ++
        stepUp(config)
    for
      skipped <- SubscriptionResume.prepare
        .provide(
          SubscriptionResume.layer,
          SubscriptionJournal.file(config.subscriptions),
        )
        .mapError(ProcessError.Subscriptions(_))
      _ <- ZIO.foreachDiscard(skipped) { row =>
        ZIO.consoleWith(_.printLineError(row.render)).ignore
      }
      env <- layers.build.mapError {
        case error: StoreError        => ProcessError.Subscriptions(error)
        case error: PasskeyStoreError => ProcessError.PasskeyStore(error)
        case error: Config.Error      => ProcessError.Config(error)
      }
      _ <- (MilestoneEvents.attach(gate, (id, line) => terret.rememberActivity(id, line)) *>
        served.publishCards.forkScoped *>
        Events.maintained *>
        EventKeep.renewed(config.events.default, EventKeep.pace(config.events.floor)))
        .provideSomeEnvironment[Scope](scope => env ++ scope)
    yield env

  private type Gate = Milestones & Events.Env & StepUp.Env & PasskeyEnrollment & AccessGate & AuthLog

  private def stepUp(config: ProcessConfig): ZLayer[Any, PasskeyStoreError, StepUp.Env & PasskeyEnrollment] =
    val policy = passkeyPolicy(config)
    val owner  = config.access.fold("")(_.owner.value.toLowerCase(java.util.Locale.ROOT))
    ZLayer.make[StepUp.Env & PasskeyEnrollment](
      Digest.live,
      P256.live,
      ChallengeStore.memory,
      PasskeyEnrollment.layer(policy, config.passkey.file, owner),
      ZLayer.fromFunction((enrollment: PasskeyEnrollment) => enrollment.store),
      Passkeys.verifier(policy),
    )

  private def passkeyPolicy(config: ProcessConfig): PasskeyPolicy =
    PasskeyPolicy(config.passkey.rpId, config.passkey.origins, config.passkey.userVerification)

  private def access(config: ProcessConfig): ULayer[AccessGate] =
    config.access match
      case None      => AccessGate.open
      case Some(cfg) =>
        ZLayer.succeed(AccessCerts.remote(cfg.team)) >>> AccessGate.layer(cfg.team, cfg.audience, cfg.owner)

  private final case class Prepared(
      served: Served,
      terret: Terret,
      key: Option[EventsKey],
      approvals: Option[McpApprovalQueue],
      aliases: AliasCatalog,
      known: ModelCatalog,
  )

  private final case class Running(app: Prepared, env: ZEnvironment[Gate])
end Process
