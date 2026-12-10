package terret.app

import terret.dsh.DshHarness
import terret.grok.{GrokHarness, GrokHome, GrokModels, SandboxError, Spawner, SystemPerlProcessGroup}
import terret.harness.{Harness, ModelSelection}
import terret.mcp.{SessionGh, SessionGhGrants}
import terret.milestone.MilestoneGate
import terret.model.ModelCatalog
import terret.session.SessionGhPort
import zio.{ExitCode, Scope, UIO, ZIO, ZIOAppArgs, ZIOAppDefault, ZLayer}

import java.nio.file.Path

object Main extends ZIOAppDefault:
  def run =
    ZIOAppArgs.getArgs.flatMap { args =>
      Command.parse(args) match
        case Left(error)                                => report(error.render)
        case Right(Invocation(Command.Serve, config))   => serve(config)
        case Right(Invocation(Command.Restart, config)) => restart(config)
    }

  private def serve(configPath: Option[String]) =
    val served =
      for
        loaded <- ConfigFile.load(configPath)
        _      <- PidFile.write(loaded.service.pidFile).mapError(AppFailure.Service(_))
        gate   <- MilestoneGate.make
        state  <- ZIO
          .fromEither(SessionFiles.directory(loaded.process.state, loaded.service.pidFile))
          .mapError(AppFailure.Process(_))
        config = loaded.process.copy(
          subscriptions = Subscriptions.beside(loaded.service.pidFile),
          state = Some(state),
        )
        _ <- Process
          .listen(config, gate, loaded.tunnel)
          .provideSomeLayer(wired(config, state))
          .mapError {
            case error: ProcessError => AppFailure.Process(error)
            case error: SandboxError => AppFailure.Sandbox(error)
          }
      yield ()
    served.foldZIO(
      error => report(error.render),
      _ => ZIO.succeed(ExitCode.success),
    )

  private def restart(configPath: Option[String]) =
    val ran =
      for
        loaded <- ConfigFile.load(configPath)
        plan   <- ZIO
          .fromEither(Restart.plan(loaded.process.listen, loaded.service.budget))
          .mapError(AppFailure.Restart(_))
        _ <- Restart
          .run(plan)
          .provide(Supervisor.layer(loaded.service), Liveness.layer(loaded.service.pidFile), PortProbe.live)
          .mapError(AppFailure.Restart(_))
        _ <- ZIO.consoleWith(_.printLine(s"terret listening on ${plan.host}:${plan.port}")).ignore
      yield ()
    ran.foldZIO(
      error => report(error.render),
      _ => ZIO.succeed(ExitCode.success),
    )

  private def report(message: String): UIO[ExitCode] =
    // Returning ExitCode.failure is not enough: a recovered failure is a successful fiber, and the process
    // exits 0. launchd KeepAlive with SuccessfulExit=false then leaves it down. exit forces the status.
    ZIO.consoleWith(_.printLineError(message)).orDie *>
      exit(ExitCode.failure).as(ExitCode.failure)

  private def wired(
      config: ProcessConfig,
      state: Path,
  ): ZLayer[Scope, SandboxError, Harness & ModelCatalog & SessionGh] =
    config.harness match
      case ProcessHarness.Grok(grok) =>
        val spawner = SystemPerlProcessGroup.layer >>> Spawner.layer
        val github  = ZLayer.fromZIO(SessionGh.make)
        val adapter =
          (
            ZLayer.environment[Scope] ++ GrokHome.layer(config.grokConfig, state) ++ spawner ++ github
              .project[SessionGhPort](port => port)
          ) >>> GrokHarness.layer(
            grok,
            config.writeRoots,
            config.mcp,
            network = config.network,
            readRoots = config.readRoots,
            root = config.root,
            budget = config.budget,
            worktreeRoot = Some(config.worktreeRoot.path),
            sessionGhUrl = config.sessionGhUrl,
            closedPorts = config.closedPorts,
            gh = SessionGhGrants.sides(config.gh),
          )
        (adapter ++ github) >+> ZLayer.fromFunction((harness: Harness) =>
          harness.capabilities.model match
            case ModelSelection.Selectable  => GrokModels.read(config.grokConfig)
            case ModelSelection.DefaultOnly => ModelCatalog.empty
        )
      case ProcessHarness.Dsh(dsh) =>
        DshHarness.layer(dsh) ++ ZLayer.succeed(ModelCatalog.empty) ++ ZLayer.succeed(SessionGh.inactive)
end Main

enum AppFailure:
  case Process(error: ProcessError)
  case Service(error: ServiceError)
  case Restart(error: RestartFailure)
  case Sandbox(error: SandboxError)

  def render: String = this match
    case Process(error) => error.render
    case Service(error) => error.render
    case Restart(error) => error.render
    case Sandbox(error) => error.explain("shell")
end AppFailure
