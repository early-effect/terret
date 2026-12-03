package terret.app

import terret.find.{CallError, Embedder, FindError, FindResult}
import terret.proc.WritableTmp
import terret.grok.{McpGrant, McpPolicy}
import terret.workspace.Workspace
import zio.{Chunk, Scope, ZIO}
import zio.test.*

import java.nio.file.Files

object ToolRuntimeSpec extends ZIOSpecDefault:
  def spec =
    WritableTmp.install()
    suite("tool runtime")(
      test("an empty grant returns NoGrants and does not open the embedder") {
        ZIO.scoped {
          for
            root <- ZIO.fromEither(Workspace.from("/work"))
            config = ProcessConfig.local.copy(root = Some(root))
            surface <- ToolRuntime.make(config, boom)
            found   <- surface.find("open a pull request", 1)
            denied  <- surface.call(Some("linear"), "list_issues", "{}").either
          yield assertTrue(
            found == FindResult.noGrants,
            notGranted(denied, "linear", "list_issues"),
          )
        }
      },
      test("a grant with no servers returns no hits and does not open the embedder") {
        ZIO.scoped {
          for
            dir <- ZIO.acquireRelease(
              ZIO.attemptBlocking(Files.createTempDirectory(WritableTmp.directory(), "terret-tools"))
            ) { path =>
              ZIO.attemptBlocking(Files.deleteIfExists(path)).ignore
            }
            root <- ZIO.fromEither(Workspace.from(dir.toString))
            granted = McpPolicy(Chunk(McpGrant("histos", None)))
            surface <- ToolRuntime.make(ProcessConfig.local.copy(root = Some(root), mcp = granted), boom)
            found   <- surface.find("open a pull request", 1)
          yield assertTrue(found == FindResult.empty)
        }
      },
      test("find skips ungranted definitions before connecting or opening the embedder") {
        withCatalog { (root, write) =>
          for
            _ <- write("""{"mcpServers":{"ungranted":{"type":"sse","url":"https://unused.invalid"}}}""")
            policy = McpPolicy(Chunk(McpGrant("absent", None)))
            surface <- ToolRuntime.make(ProcessConfig.local.copy(root = Some(root), mcp = policy), boom)
            found   <- surface.find("issue", 1)
          yield assertTrue(found == FindResult.empty)
        }
      },
      test("edited catalog definitions lose scoped approval eligibility for find and call") {
        withCatalog { (root, write) =>
          val original = """{"mcpServers":{"granted":{"type":"sse","url":"https://unused.invalid"}}}"""
          val policy   = terret.mcp.McpStepUpPolicy(enabled = true, autoAllowReads = true)
          val config   = ProcessConfig.local.copy(
            root = Some(root),
            mcp = McpPolicy(Chunk(McpGrant("granted", None))),
            passkey = PasskeySettings.closed.copy(mcpStepUp = McpStepUpSettings(policy = policy)),
          )
          for
            _       <- write(original)
            surface <- ToolRuntime.make(config, boom)
            call    <- surface.prepareCall(Some("granted"), "read", "{}")
            find    <- surface.prepareFind("read", 1)
            _       <- write(original.replace("unused.invalid", "changed.invalid"))
            edited  <- surface.prepareCall(Some("granted"), "read", "{}")
            query   <- surface.prepareFind("read", 1)
          yield assertTrue(
            call.pinnedDefinition,
            find.readOnly,
            !edited.pinnedDefinition,
            !query.readOnly,
          ) && assertTrue(
            call.definition != edited.definition,
            find.definition != query.definition,
          )
        }
      },
      test("a prepared call uses its captured server definition after the catalog changes") {
        withCatalog { (root, write) =>
          for
            _ <- write("""{"mcpServers":{"granted":{"type":"sse","url":"https://unused.invalid"}}}""")
            policy = McpPolicy(Chunk(McpGrant("granted", None)))
            surface <- ToolRuntime.make(ProcessConfig.local.copy(root = Some(root), mcp = policy), boom)
            ready   <- surface.prepareCall(Some("granted"), "read", "{}")
            actual  <- ZIO.attemptBlocking(root.path.toRealPath())
            _       <- write("""{"mcpServers":{}}""")
            result  <- ready.run.either
            fresh   <- surface.call(Some("granted"), "read", "{}").either
          yield assertTrue(
            ready.root.exists(_.path == actual),
            ready.definition.nonEmpty,
            result == Left(CallError.Unavailable("sse")),
            fresh == Left(CallError.UnknownServer(ready.server)),
          )
        }
      },
    )

  private def withCatalog[E, A](
      use: (Workspace, String => ZIO[Any, Throwable, Unit]) => ZIO[Scope, E, A]
  ): ZIO[Any, Throwable | E | terret.workspace.WorkspaceError, A] =
    ZIO.scoped {
      for
        dir <- ZIO.acquireRelease(
          ZIO.attemptBlocking(Files.createTempDirectory(WritableTmp.directory(), "terret-tools"))
        ) { path =>
          ZIO.attemptBlocking {
            Files.deleteIfExists(path.resolve(".mcp.json"))
            Files.deleteIfExists(path)
          }.ignore
        }
        root   <- ZIO.fromEither(Workspace.from(dir.toString))
        result <- use(root, text => ZIO.attemptBlocking(Files.writeString(dir.resolve(".mcp.json"), text)).unit)
      yield result
    }

  /** Dies if a find or a call opens the model. The short-circuit must not reach it. */
  private val boom: ZIO[Scope, FindError, Embedder] =
    ZIO.dieMessage("embedder opened")

  private def notGranted(error: Either[CallError, String], server: String, tool: String): Boolean =
    error match
      case Left(CallError.NotGranted(got, id)) => got.value == server && id.value == tool
      case _                                   => false
end ToolRuntimeSpec
