package terret.grok

import terret.permission.{Ceiling, Permission, PermissionPolicy}
import terret.proc.DirTree
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, Scope, ZIO}

import java.nio.file.{Files, Path}

object RootConfinementSpec extends ZIOSpecDefault:
  def spec = suite("root confinement")(
    test("file reads refuse a symlink target whose parent traversal escapes after another link") {
      for
        dir   <- scratch
        paths <- ZIO.attemptBlocking {
          val work    = Files.createDirectory(dir.resolve("work"))
          val home    = Files.createDirectory(dir.resolve("home"))
          val deep    = Files.createDirectories(dir.resolve("outside/deep"))
          val safe    = Files.createDirectory(dir.resolve("outside/safe"))
          val outside = Files.writeString(safe.resolve("note"), "outside")
          val local   = Files.createDirectory(work.resolve("safe"))
          Files.writeString(local.resolve("note"), "inside")
          Files.createSymbolicLink(work.resolve("hop"), deep)
          val alias = Files.createSymbolicLink(work.resolve("alias"), Path.of("hop/../safe"))
          (work, home, alias.resolve("note"), outside)
        }.orDie
        (work, home, requested, outside) = paths
        workspace <- ZIO.fromEither(Workspace.from(work.toString))
        real      <- ZIO.attemptBlocking(requested.toRealPath()).orDie
        roots     <- RootPaths.resolve(requested)
        ceiling = Ceiling(Set(Permission.ReadWorkspace))
        answer <- PermissionChoice.decide(
          PermissionPolicy.Clamp(ceiling),
          ceiling,
          workspace,
          Chunk.empty,
          Chunk.empty,
          read(requested),
          FileRoots.live,
          home = home,
          sandbox = ShellSandbox.missing,
        )
      yield assertTrue(
        real == outside,
        roots.resolved.text == real.toString,
        answer == PermissionAnswer.Refused(
          "reject-once",
          "read-note",
          s"read reads $requested, outside the workspace; grant it in terret.readRoots",
        ),
      )
    }
  )

  private def read(path: Path): Json =
    Json.Obj(
      "toolCall" -> Json.Obj(
        "toolCallId" -> Json.Str("read-note"),
        "kind"       -> Json.Str("read"),
        "locations"  -> Json.Arr(Json.Obj("path" -> Json.Str(path.toString))),
      ),
      "options" -> Json.Arr(
        Json.Obj("optionId" -> Json.Str("allow-once"), "kind"  -> Json.Str("allow_once")),
        Json.Obj("optionId" -> Json.Str("reject-once"), "kind" -> Json.Str("reject_once")),
      ),
    )

  private def scratch: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(
      ZIO.attemptBlocking {
        val base = Path.of("target").toAbsolutePath
        Files.createDirectories(base)
        Files.createTempDirectory(base, "root-confinement").toRealPath()
      }.orDie
    )(path => ZIO.attemptBlocking(DirTree.remove(path)).orDie)
end RootConfinementSpec
