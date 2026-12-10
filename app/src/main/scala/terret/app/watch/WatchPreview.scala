package terret.app.watch

import heddle.Server
import heddle.error.ServerError
import heddle.mcp.approval.{ChallengeStore, WebAuthnVerifier}
import heddle.oauth.passkey.{PasskeyPolicy, UserVerification}
import heddle.route.Routes
import heddle.server.Port
import terret.Terret
import terret.app.{AccessGate, AuthLog, Ingress, WatchOrigin}
import terret.catalog.{AliasCatalog, CatalogFault}
import terret.config.TerretConfig
import terret.hooks.Hooks
import terret.mcp.{EventsKey, HttpStepUp}
import terret.memory.{InMemory, Script}
import zio.{Chunk, Console, ZIO, ZIOAppDefault}

import java.io.IOException
import java.nio.file.{Files, Path}

/** Serves `/watch` on a spare loopback port with a scratch catalog, without a passkey. The live state directory is not
  * read. `./histos run app --main terret.app.watch.WatchPreview` prints the URL.
  */
object WatchPreview extends ZIOAppDefault:
  private val Origin = "https://watch.example"
  private val Busy   = Set(8080, 8081, 8091)

  enum Fault:
    case Port(value: Int)
    case Origin
    case Key
    case Crypto
    case Directory(error: IOException)
    case Catalog(fault: CatalogFault)
    case Bind(error: ServerError)

  def run =
    ZIO
      .scoped(serve)
      .provide(
        AccessGate.open,
        AuthLog.live,
        ChallengeStore.memory,
        WebAuthnVerifier.notConfigured,
      )

  private def serve =
    for
      dir      <- scratch
      aliases  <- AliasCatalog.files(dir).mapError(Fault.Catalog(_))
      memory   <- InMemory.make(Script.echo)
      terret   <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
      streams  <- WatchStreams.make
      csrf     <- CsrfTokens.make
      steer    <- Steer.make(terret, Chunk.empty)
      origin   <- ZIO.fromEither(WatchOrigin.from(Origin)).orElseFail(Fault.Origin)
      sessions <- WatchSessions.make.orElseFail(Fault.Crypto)
      login  = new BrowserLogin(origin, sessions, None, None, None)
      policy = PasskeyPolicy(origin.authority, Set(origin.value), UserVerification.Required)
      key   <- ZIO.fromOption(EventsKey.from("watch-preview")).orElseFail(Fault.Key)
      port  <- free
      bound <- ZIO.fromEither(Port.make(port)).orElseFail(Fault.Port(port))
      routes = Ingress.tunnel(
        Routes.empty,
        HttpStepUp.watch(
          WatchRoutes.routes(
            terret,
            streams,
            steer,
            csrf,
            aliases = aliases,
            aws = expired,
            bedrockConfig = ZIO.succeed(FixtureConfig),
          ),
          policy,
          Set(origin.value),
        ),
        WatchRoutes.assets,
        key,
        WatchAuth(false, Some(login), csrf, policy.origins),
      )
      _ <- Server
        .install(routes, Server.Config.default.copy(host = "127.0.0.1", port = bound))
        .mapError(Fault.Bind(_))
      _ <- Console.printLine(s"http://127.0.0.1:$port/watch")
      _ <- ZIO.never
    yield ()

  private val FixtureConfig =
    """[profile us-dev]
      |sso_session = us
      |sso_role_name = DefaultDevEngineeringAccess
      |region = us
      |[profile other]
      |sso_role_name = OtherRole
      |region = us-west-2
      |""".stripMargin

  private val expired: ModelDiscovery.AwsRun = new:
    def run(argv: List[String])   = ZIO.fail("aws login expired")
    def login(argv: List[String]) = ZIO.unit

  private def scratch =
    ZIO
      .attempt {
        val dir = Path.of("target/watch-preview").toAbsolutePath.normalize
        Files.createDirectories(dir)
        dir
      }
      .refineToOrDie[IOException]
      .mapError(Fault.Directory(_))

  private def free: ZIO[Any, Nothing, Int] =
    ZIO
      .attempt {
        val socket = new java.net.ServerSocket(0)
        val port   = socket.getLocalPort
        socket.close()
        port
      }
      .orDie
      .flatMap(port => if Busy.contains(port) then free else ZIO.succeed(port))
end WatchPreview
