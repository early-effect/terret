package terret.session

import terret.model.ModelKey
import terret.permission.{Ceiling, Permission, SessionTools, ToolGrant}
import terret.workspace.Workspace
import zio.test.*
import zio.{Chunk, Scope, ZIO}

import java.nio.charset.StandardCharsets
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}
import java.util.UUID

object SessionIndexSpec extends ZIOSpecDefault:
  def spec = suite("session index")(
    test("the file is mode 0600 and round-trips the respawn facts") {
      ZIO.scoped {
        for
          root <- ZIO.fromEither(Workspace.from("/work")).orDieWith(_ => new IllegalArgumentException("workspace"))
          row = SessionRow(
            SessionId("terret-1"),
            root,
            Ceiling(Set(Permission.ReadWorkspace, Permission.RunCommands)),
            Some(ModelKey("grok-4.7")),
            SessionTools.Chosen(Chunk(ToolGrant("histos", Some(Set("version"))))),
            Some(UUID.fromString("22222222-2222-2222-2222-222222222222")),
          )
          dir <- scratch
          state = dir.resolve("state")
          path  = state.resolve(SessionIndex.FileName)
          index    <- SessionIndex.file(path)
          _        <- index.save(row)
          reopened <- SessionIndex.file(path)
          got      <- reopened.get(row.session)
          text     <- ZIO.attempt(Files.readString(path, StandardCharsets.UTF_8)).orDie
          mode     <- ZIO.attempt(Files.getPosixFilePermissions(path)).orDie
          dirMode  <- ZIO.attempt(Files.getPosixFilePermissions(state)).orDie
        yield assertTrue(
          got == Some(row),
          mode == PosixFilePermissions.fromString("rw-------"),
          dirMode == PosixFilePermissions.fromString("rwx------"),
          text.contains("\"narrowed\":true"),
          text.contains("\"histos\""),
          !text.contains("\"prompt\""),
          !text.contains("\"secret\""),
          !text.contains("\"token\""),
        )
      }
    },
    test("a missing file is empty and a bad file is malformed") {
      ZIO.scoped {
        for
          dir     <- scratch
          missing <- SessionIndex.file(dir.resolve("absent.json"))
          empty   <- missing.get(SessionId("none"))
          path = dir.resolve(SessionIndex.FileName)
          _      <- ZIO.attempt(Files.writeString(path, "{")).orDie
          broken <- SessionIndex.file(path)
          failed <- broken.get(SessionId("none")).either
        yield assertTrue(empty.isEmpty, failed == Left(SessionIndexError.Malformed))
      }
    },
    test("a bad row is skipped and a good row still loads") {
      ZIO.scoped {
        for
          root <- ZIO.fromEither(Workspace.from("/work")).orDieWith(_ => new IllegalArgumentException("workspace"))
          good = SessionRow(
            SessionId("terret-1"),
            root,
            Ceiling.closed,
            None,
            SessionTools.Unset,
          )
          dir <- scratch
          path = dir.resolve(SessionIndex.FileName)
          _ <- ZIO
            .attempt(
              Files.writeString(
                path,
                """{"sessions":[{"session":"","workspace":"/work","allow":[],"model":null,"tools":{"grants":[],"narrowed":false}},{"session":"terret-1","workspace":"/work","allow":["ReadWorkspace"],"model":null,"tools":{"grants":[],"narrowed":false}},{"session":"terret-1","workspace":"/work","allow":["ReadWorkspace"],"model":null,"tools":{"grants":[],"narrowed":false}}]}""",
                StandardCharsets.UTF_8,
              )
            )
            .orDie
          index <- SessionIndex.file(path)
          got   <- index.get(good.session)
          log   <- ZTestLogger.logOutput
        yield assertTrue(
          got == Some(good),
          log.map(_.message()) == Chunk("skipped session row: Session", "skipped session row: Duplicate"),
        )
      }
    },
  )

  private def scratch: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(
      ZIO.attempt {
        val root = Path.of("target")
        Files.createDirectories(root)
        Files.createTempDirectory(root, "session-index")
      }.orDie
    )(dir => ZIO.attempt(remove(dir)).ignore)

  private def remove(dir: Path): Unit =
    if Files.isDirectory(dir) then
      val children = Files.list(dir)
      try children.forEach(child => remove(child))
      finally children.close()
    Files.deleteIfExists(dir)
    ()
end SessionIndexSpec
