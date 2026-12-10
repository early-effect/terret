package terret.grok

import heddle.server.Port
import heddle.ws.{WebSocket, WebSocketFrame}
import heddle.{Handler, HeaderName, Method, PathCodec, Route, Routes, Server}
import terret.harness.{ContinuationRef, HarnessFailure, HarnessFeature, ProtocolFault}
import terret.grok.AdapterFixture.{local, provider, publicId, trusted}
import terret.model.ModelKey
import terret.permission.SessionTools
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.durationInt
import zio.{Duration, Ref, Task, ZIO}

import java.io.{BufferedReader, InputStreamReader}
import java.net.{InetAddress, ServerSocket}
import java.nio.charset.StandardCharsets.US_ASCII
import java.nio.file.Path

object WsHarnessSpec extends ZIOSpecDefault:
  def spec = suite("WebSocket harness")(
    test("an unbound socket fails before connecting") {
      ZIO.scoped {
        for
          harness <- GrokHarness.make(
            GrokConfig.unbound,
            idle,
            AcpOpen.live(GrokConfig.unbound, idle),
            sandbox = ShellSandbox.missing,
            homes = noLocalHome,
          )
          root   <- ZIO.fromEither(Workspace.from("/work")).orDieWith(_ => new IllegalArgumentException("workspace"))
          failed <- harness.open(publicId, trusted(root)).flip
        yield assertTrue(failed == HarnessFailure.Protocol(ProtocolFault.Incomplete))
      }
    },
    test("open completes initialize and session/new and sends the bearer token") {
      val secret = "test-secret"
      ZIO.scoped {
        for
          auth   <- Ref.make(Option.empty[String])
          server <- Server.install(routes(auth), listen)
          port   <- server.port
          bind   <- ZIO
            .fromEither(AcpBind.make("127.0.0.1", port, secret))
            .orDieWith(_ => new IllegalArgumentException("bind"))
          config = GrokConfig.socket(bind)
          harness <- GrokHarness.make(
            config,
            idle,
            AcpOpen.live(config, idle),
            sandbox = ShellSandbox.missing,
            homes = noLocalHome,
          )
          root    <- ZIO.fromEither(Workspace.from("/work")).orDieWith(_ => new IllegalArgumentException("workspace"))
          session <- harness.open(publicId, trusted(root))
          remote  <- provider(session, config)
          seen    <- auth.get
        yield assertTrue(remote.session.value == "sess-1", seen.contains(s"Bearer $secret"))
      }
    },
    test("legacy attach requires explicit trust and a configured socket; current attach pins the endpoint") {
      ZIO.scoped {
        for
          bind  <- ZIO.fromEither(AcpBind.make("127.0.0.1", 9001, "test-secret"))
          moved <- ZIO.fromEither(AcpBind.make("127.0.0.1", 9002, "test-secret"))
          config = GrokConfig.socket(bind)
          harness   <- socketHarness(config)
          unrelated <- socketHarness(GrokConfig.socket(moved))
          unbound   <- socketHarness(GrokConfig.unbound)
          root      <- ZIO.fromEither(Workspace.from("/work"))
          legacy    <- ZIO.fromEither(ContinuationRef.from(harness.key, 0, """{"sessionId":"old-grok"}"""))
          accepted  <- harness.attach(publicId, trusted(root), legacy)
          remote    <- provider(accepted, config)
          current   <- ZIO.fromEither(remote.ref)
          wrongBind <- unrelated.attach(publicId, trusted(root), current).either
          absent    <- unbound.attach(publicId, trusted(root), legacy).either
          closed    <- harness.attach(publicId, local(root), legacy).either
          model     <- harness.attach(publicId, trusted(root).copy(model = Some(ModelKey("override"))), legacy).either
          tools     <- harness.attach(publicId, trusted(root).copy(tools = SessionTools.refused), legacy).either
        yield assertTrue(
          remote.session.value == "old-grok",
          !current.payload.contains("test-secret"),
          wrongBind == Left(HarnessFailure.BadResume),
          absent == Left(HarnessFailure.BadResume),
          closed == Left(HarnessFailure.Unsupported(HarnessFeature.RestrictedExecution)),
          model == Left(HarnessFailure.Unsupported(HarnessFeature.ModelSelection)),
          tools == Left(HarnessFailure.Unsupported(HarnessFeature.ToolSelection)),
        )
      }
    },
    test("interruption cancels an outstanding WebSocket upgrade and closes the local connection") {
      ZIO.scoped {
        for
          server <- ZIO.acquireRelease(ZIO.attemptBlocking {
            val socket = ServerSocket(0, 1, InetAddress.getByName("127.0.0.1"))
            socket.setSoTimeout(3000)
            socket
          })(socket => ZIO.attemptBlocking(socket.close()).ignore)
          bind       <- ZIO.fromEither(AcpBind.make("127.0.0.1", server.getLocalPort, "test-secret"))
          connecting <- ZIO.scoped(WsClient.connect(bind)).forkScoped
          peer       <- ZIO.acquireRelease(ZIO.attemptBlocking(server.accept()))(socket =>
            ZIO.attemptBlocking(socket.close()).ignore
          )
          input = BufferedReader(InputStreamReader(peer.getInputStream, US_ASCII))
          _ <- ZIO.attemptBlocking {
            peer.setSoTimeout(3000)
            Iterator.continually(Option(input.readLine())).takeWhile(_.exists(_.nonEmpty)).foreach(_ => ())
          }
          closing <- connecting.interrupt.forkScoped
          closed  <- closing.join
            .timeout(1.second)
            .flatMap { result =>
              val eof = ZIO.attemptBlocking(input.read()).either.map(_ == Right(-1))
              eof.when(result.exists(_.isInterrupted))
            }
            .ensuring(ZIO.attemptBlocking(server.close()).ignore *> ZIO.attemptBlocking(peer.close()).ignore)
          _ <- closing.join
        yield assertTrue(closed.contains(true))
      }
    },
    test("WebSocket close leaves EOF sticky for all readers and rejects writes") {
      ZIO.scoped {
        for
          auth   <- Ref.make(Option.empty[String])
          server <- Server.install(routes(auth), listen)
          port   <- server.port
          bind   <- ZIO.fromEither(AcpBind.make("127.0.0.1", port, "test-secret"))
          pipe   <- WsClient.connect(bind)
          _      <- pipe.close.zipPar(pipe.close)
          ended  <- ZIO.collectAllPar(List.fill(3)(pipe.read.timeout(1.second)))
          write  <- pipe.write(Json.Null).either
        yield assertTrue(
          ended.forall(_.contains(None)),
          write == Left(HarnessFailure.Protocol(ProtocolFault.Incomplete)),
        )
      }
    },
  ) @@ TestAspect.timeout(20.seconds) @@ TestAspect.withLiveClock

  private def socketHarness(config: GrokConfig) =
    GrokHarness.make(config, idle, AcpOpen.live(config, idle), sandbox = ShellSandbox.missing, homes = noLocalHome)

  private val noLocalHome: GrokHome = new:
    def reserve                          = ZIO.dieMessage("remote ACP must not reserve a local history")
    def resumable(history: java.util.UUID, session: GrokSessionId) =
      ZIO.dieMessage("remote ACP must not inspect local history")
    def remove(history: java.util.UUID) = ZIO.dieMessage("remote ACP must not remove a local Grok home")
    def open(history: java.util.UUID)   = ZIO.dieMessage("remote ACP must not open a local Grok home")

  private val idle: Spawner = new:
    def spawn(command: String, args: zio.Chunk[String], cwd: Workspace, home: Path) =
      ZIO.fail(SpawnError.Launch(LaunchError.StartFailed))

  private val listen: Server.Config =
    Server.Config.default.copy(
      host = "127.0.0.1",
      port = Port(0),
      http2 = false,
      gracefulShutdownTimeout = Duration.Zero,
    )

  private def routes(auth: Ref[Option[String]]): Routes[Any, Nothing] =
    val socket = Handler.websocket(script)
    Routes(
      Route.from(
        Method.GET,
        PathCodec.empty,
        (_, req) => auth.set(req.header(HeaderName.Authorization)) *> socket(req),
      )
    )

  private def script(ws: WebSocket): Task[Unit] =
    Ref.make(0).flatMap { answered =>
      ws.receive
        .mapZIO {
          case WebSocketFrame.Text(text) =>
            answered.get.flatMap { n =>
              idOf(text) match
                case Some(id) =>
                  ws.send(WebSocketFrame.Text(Wire.ok(id, result(n)).toJson)) *> answered.set(n + 1)
                case None => ZIO.unit
            }
          case _ => ZIO.unit
        }
        .takeUntilZIO(_ => answered.get.map(_ >= 2))
        .runDrain *> ZIO.never
    }

  private def result(n: Int): Json =
    if n == 0 then Json.Obj("protocolVersion" -> Json.Num(BigDecimal(1)))
    else Json.Obj("sessionId"                 -> Json.Str("sess-1"))

  private def idOf(text: String): Option[Json] =
    text.fromJson[Json] match
      case Right(json) => JsonFields.obj(json).flatMap(obj => JsonFields.field(obj, "id"))
      case Left(_)     => None
end WsHarnessSpec
