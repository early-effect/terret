package terret.app.watch

import heddle.http.Request
import terret.Terret
import terret.app.AuthLog
import terret.config.TerretConfig
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.workspace.Workspace
import zio.test.*
import zio.{Chunk, Scope, ZIO, ZLayer}

import java.nio.file.{Files, Path}

object WorkspaceChoicesSpec extends ZIOSpecDefault:
  def spec = suite("workspace choices")(
    test("the open form lists the root and its directories") {
      ZIO.scoped {
        for
          dir     <- scratch
          histos  <- ZIO.attempt(Files.createDirectory(dir.resolve("histos"))).orDie
          _       <- ZIO.attempt(Files.createDirectories(dir.resolve(".hidden"))).orDie
          _       <- ZIO.attempt(Files.writeString(dir.resolve("notes.txt"), "no")).orDie
          root    <- ZIO.fromEither(Workspace.from(dir.toString)).orElseFail("workspace")
          found   <- WorkspaceChoices.list(Chunk(root))
          memory  <- InMemory.make(Script.echo)
          terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
          streams <- WatchStreams.make
          csrf    <- CsrfTokens.make
          steer   <- Steer.make(terret, Chunk(root))
          routes = WatchRoutes.routes(terret, streams, steer, csrf, workspaces = Chunk(root))
          page <- routes(Request.get("/watch"))
            .provide(AuthLog.live, viewer)
            .map(_.body.text.getOrElse(""))
          label = Option(dir.getFileName).map(_.toString).getOrElse(dir.toString)
        yield assertTrue(
          found == Chunk(WorkspaceChoice(dir.toString, label), WorkspaceChoice(histos.toString, "histos")),
          page.contains(s"""data-combo-option="${histos}""""),
          page.contains(">histos<"),
          !page.contains("notes.txt"),
          !page.contains(".hidden"),
        )
      }
    },
    test("a missing root stays selectable") {
      val raw = "/no/such/terret-workspace"
      for
        root  <- ZIO.fromEither(Workspace.from(raw)).orElseFail("workspace")
        found <- WorkspaceChoices.list(Chunk(root))
      yield assertTrue(found == Chunk(WorkspaceChoice(raw, "terret-workspace")))
    },
  )

  private val viewer = ZLayer.succeed[WatchViewer](WatchViewer.Access("workspace-picker"))

  private def scratch: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(
      ZIO.attempt {
        val root = Path.of("target").toAbsolutePath
        Files.createDirectories(root)
        Files.createTempDirectory(root, "workspace-choices")
      }.orDie
    )(dir => ZIO.attempt(remove(dir)).ignore)

  private def remove(dir: Path): Unit =
    if Files.isDirectory(dir) then
      val children = Files.list(dir)
      try children.forEach(child => remove(child))
      finally children.close()
    Files.deleteIfExists(dir)
    ()
end WorkspaceChoicesSpec
