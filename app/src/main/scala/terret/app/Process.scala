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
import terret.session.SessionIndex
import terret.harness.Harness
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
  StepUpClassifier,
  TerretMcp,
}
import terret.milestone.{MilestoneGate, Milestones}
import zio.{Chunk, Scope, UIO, ULayer, ZIO, ZLayer}

object Process:
  def listen(
      config: ProcessConfig,
      gate: MilestoneGate,
  ): ZIO[Harness & ModelCatalog & Scope, ProcessError, Unit] =
    ZIO.serviceWithZIO[Harness](listen(config, _, gate))

  def listen(
      config: ProcessConfig,
      harness: Harness,
      gate: MilestoneGate,
  ): ZIO[ModelCatalog & Scope, ProcessError, Unit] =
    assemble(config, harness, gate).flatMap { prepared =>
      val body = config.listen match
        case Listen.Stdio =>
          prepared.served.mcp.stdio().mapError(ProcessError.Stdio(_))
        case Listen.Http(host, port) =>
          prepared.key match
            case None      => ZIO.fail(ProcessError.KeyMissing)
            case Some(key) =>
              http(
                prepared.served,
                prepared.terret,
                host,
                port,
                config,
                key,
                prepared.approvals,
              ) *> ZIO.never
      // Join the turn while this scope is still open. Joining a fiber forked into the
      // scope from that scope's finalizer waits forever.
      armed(prepared.served, prepared.terret, gate, config)(body)
        .ensuring(prepared.terret.shutdown)
    }

  /** Bind HTTP and leave the socket open until the scope closes. */
  def bind(
      config: ProcessConfig,
      harness: Harness,
  ): ZIO[ModelCatalog & Scope, ProcessError, Server] =
    config.listen match
      case Listen.Stdio            => ZIO.fail(ProcessError.Listen("stdio"))
      case Listen.Http(host, port) =>
        for
          gate     <- MilestoneGate.make
          prepared <- assemble(config, harness, gate)
          key      <- ZIO.fromEither(prepared.key.toRight(ProcessError.KeyMissing))
          server   <- armed(prepared.served, prepared.terret, gate, config)(
            http(prepared.served, prepared.terret, host, port, config, key, prepared.approvals)
          )
        yield server

  private def http(
      served: Served,
      terret: Terret,
      host: String,
      port: Int,
      config: ProcessConfig,
      key: EventsKey,
      approvals: Option[McpApprovalQueue],
  ): ZIO[Gate & Scope, ProcessError, Server] =
    for
      local <- bind(Ingress.local(served.routes, key), host, port)
      _     <- ZIO.foreachDiscard(config.watchAuth.listener(config.access)) { watchPort =>
        for
          streams    <- WatchStreams.make
          csrf       <- CsrfTokens.make
          steer      <- Steer.make(terret, Chunk.from(config.root))
          enrollment <- ZIO.service[PasskeyEnrollment]
          browser    <- browserLogin(config.watchAuth, enrollment)
          decisions  <- ZIO.foreach(approvals) { queue =>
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
            WatchRoutes.routes(terret, streams, steer, csrf, enrollment.state, approvals),
            enrollment.policy,
          ) ++ WatchEnrollment.routes(enrollment, csrf)
          watch = decisions.fold(routes)(controls => routes ++ controls.routes(streams, csrf))
          _ <- bind(
            Ingress.tunnel(served.routes, watch, WatchRoutes.assets, key, auth),
            AccessConfig.TunnelHost,
            watchPort,
          )
          _ <- ZIO.foreachDiscard(setup) { (origin, code) =>
            ZIO
              .consoleWith(
                _.printLineError(
                  s"Watch first passkey setup: open $origin/watch/login and enter this one-time code: $code"
                )
              )
              .ignore
          }
        yield ()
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

  private def sessionsOf(config: ProcessConfig): UIO[SessionIndex] =
    (config.harness, config.state) match
      case (ProcessHarness.Grok(_), Some(dir)) => SessionIndex.file(SessionFiles.file(dir))
      case _                                   => ZIO.succeed(SessionIndex.empty)

  private def assemble(
      config: ProcessConfig,
      harness: Harness,
      gate: MilestoneGate,
  ): ZIO[ModelCatalog & Scope, ProcessError, Prepared] =
    for
      key     <- loadKey(config)
      catalog <- ZIO.service[ModelCatalog]
      index   <- sessionsOf(config)
      terret  <- Terret.make(
        harness,
        TerretConfig(config.policy, config.root, worktreeRoot = config.worktreeRoot),
        Hooks.identity,
        gate,
        catalog,
        config.budget.stall,
        config.budget.progress,
        index,
      )
      surface <- ToolRuntime.make(config)
      gh      <- ZIO.service[Gh].provide(Gh.live(config.root.map(_.path), Some(config.worktreeRoot.path)))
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
          )
        )
        .mapError(ProcessError.Mcp(_))
    yield Prepared(served, terret, key, approvals)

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
                  val infer =
                    GrokStepUpModel.live(config.grokConfig, settings.classifierModel.map(ModelKey(_)), env.get[Client])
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

  /** The caller's scope owns the ring, the subscription file, the worker, and the accept loop. */
  private def armed[A](
      served: Served,
      terret: Terret,
      gate: MilestoneGate,
      config: ProcessConfig,
  )(body: ZIO[Gate & Scope, ProcessError, A]): ZIO[Scope, ProcessError, A] =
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
          OpenSessions.layer(terret),
          SubscriptionJournal.file(config.subscriptions),
        )
        .mapError(ProcessError.Subscriptions(_))
      _ <- ZIO.foreachDiscard(skipped) { row =>
        ZIO.consoleWith(_.printLineError(row.render)).ignore
      }
      env <- layers.build.mapError {
        case error: StoreError        => ProcessError.Subscriptions(error)
        case error: PasskeyStoreError => ProcessError.PasskeyStore(error)
      }
      scope <- ZIO.environment[Scope]
      value <-
        val open =
          for
            _ <- MilestoneEvents.attach(gate)
            _ <- served.publishCards.forkScoped
            _ <- Events.maintained
            _ <- EventKeep.renewed(config.events.default, EventKeep.pace(config.events.floor))
            a <- body
          yield a
        open.provideEnvironment(env ++ scope)
    yield value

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
  )
end Process
