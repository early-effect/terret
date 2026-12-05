package terret.grok

import heddle.server.Port
import heddle.ws.{WebSocket, WebSocketFrame}
import heddle.{Handler, HeaderName, Method, PathCodec, Route, Routes, Server}
import terret.harness.{HarnessFailure, ProtocolFault}
import terret.permission.{Ceiling, PermissionPolicy}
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
          failed <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed).flip
        yield assertTrue(failed == HarnessFailure.Protocol(ProtocolFault.BindMissing))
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
          root <- ZIO.fromEither(Workspace.from("/work")).orDieWith(_ => new IllegalArgumentException("workspace"))
          id   <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed)
          seen <- auth.get
        yield assertTrue(id.value == "sess-1", seen.contains(s"Bearer $secret"))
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

  private val noLocalHome: GrokHome = new:
    def open(history: GrokHome.History) = ZIO.dieMessage("remote ACP must not open a local Grok home")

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
