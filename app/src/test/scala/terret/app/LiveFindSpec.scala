package terret.app

import heddle.{Api, Schema, Server}
import heddle.mcp.Mcp
import heddle.server.Port
import terret.find.{Embedder, Embedding, FindError, ModelHome, ModelId, ToolRef}
import terret.grok.{McpGrant, McpPolicy}
import terret.proc.WritableTmp
import terret.workspace.Workspace
import zio.{Chunk, Ref, ZIO, durationInt}
import zio.json.JsonCodec
import zio.test.*

import java.nio.file.Files

object LiveFindSpec extends ZIOSpecDefault:
  final case class Compile(project: String) derives Schema, JsonCodec

  private val tool  = "compile"
  private val name  = "build"
  private val query = "compile the Scala project"

  def spec =
    val tests = suite("native find through ToolRuntime")(
      test("two sequential finds reuse the open native embedder") {
        ZIO.scoped:
          for
            config  <- fixture
            surface <- ToolRuntime.make(config)
            first   <- surface.find(query, 1)
            second  <- surface.find(query, 1)
          yield assertTrue(compileHit(first.hits), compileHit(second.hits))
      },
      test("parallel cold finds and a warm find share a usable native embedder") {
        ZIO.scoped:
          for
            config  <- fixture
            surface <- ToolRuntime.make(config)
            cold    <- ZIO.foreachPar(Chunk(query, query))(surface.find(_, 1))
            warm    <- surface.find(query, 1)
          yield assertTrue(cold.map(_.hits).forall(compileHit), compileHit(warm.hits))
      },
    )
    val cached = ZIO
      .serviceWithZIO[ModelHome](_.files)
      .provide(ModelHome.live)
      .foldZIO(
        error => ZIO.logWarning(s"SKIP native find: $error").as(false),
        _ => ZIO.succeed(true),
      )
    val regressions = suite("find lifetime")(
      tests.whenZIO(cached) @@ TestAspect.tag("live-find"),
      test("a failed open releases immediately and the successful retry releases at server shutdown") {
        for
          opened  <- Ref.make(0)
          closed  <- Ref.make(0)
          checked <- ZIO.scoped:
            for
              config <- fixture
              open = ZIO
                .acquireRelease(opened.updateAndGet(_ + 1))(_ => closed.update(_ + 1))
                .flatMap:
                  case 1 => ZIO.fail(FindError.HomeUnavailable)
                  case _ => ZIO.succeed(fixedEmbedder)
              surface <- ToolRuntime.make(config, open)
              failed  <- surface.find(query, 1).either
              after   <- closed.get
              retried <- surface.find(query, 1)
              warm    <- surface.find(query, 1)
              before  <- closed.get
            yield assertTrue(
              failed == Left(FindError.HomeUnavailable),
              after == 1,
              before == 1,
              compileHit(retried.hits),
            ) && assertTrue(
              compileHit(warm.hits)
            )
          acquisitions <- opened.get
          releases     <- closed.get
        yield checked && assertTrue(acquisitions == 2, releases == 2)
      },
    )
    regressions @@ TestAspect.withLiveClock @@ TestAspect.timeout(90.seconds)

  private val fixedEmbedder: Embedder = new:
    private val vector             = Embedding(ModelId.bgeSmall, Chunk(1f))
    def embedQuery(text: String)   = ZIO.succeed(vector)
    def embedPassage(text: String) = ZIO.succeed(vector)

  private def compileHit(hits: Chunk[ToolRef]): Boolean =
    hits.size == 1 && hits.exists(ref => ref.tool.value == tool && ref.server.exists(_.value == name))

  private def fixture =
    for
      mcp <- ZIO.fromEither(
        Mcp
          .from(Api(name, "1"))
          .flatMap(_.tool[Compile]("compile", "compile the Scala project") { input =>
            ZIO.succeed(input.project)
          })
      )
      server <- Server.install(mcp.routes, Server.Config.default.copy(host = "127.0.0.1", port = Port(0)))
      port   <- server.port
      dir    <- ZIO.acquireRelease(
        ZIO.attemptBlocking(Files.createTempDirectory(WritableTmp.directory(), "terret-live-find"))
      )(path => ZIO.attemptBlocking(Files.deleteIfExists(path)).ignore)
      document = dir.resolve(".mcp.json")
      _ <- ZIO.acquireRelease(
        ZIO.attemptBlocking {
          Files.writeString(
            document,
            s"""{"mcpServers":{"$name":{"type":"http","url":"http://127.0.0.1:$port/mcp"}}}""",
          )
        }
      )(path => ZIO.attemptBlocking(Files.deleteIfExists(path)).ignore)
      root <- ZIO.fromEither(Workspace.from(dir.toString))
    yield ProcessConfig.local.copy(root = Some(root), mcp = McpPolicy(Chunk(McpGrant(name, None))))
end LiveFindSpec
