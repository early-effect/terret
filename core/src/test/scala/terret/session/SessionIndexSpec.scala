package terret.session

import terret.model.ModelKey
import terret.permission.{Ceiling, Permission}
import terret.workspace.Workspace
import zio.test.*
import zio.{Scope, ZIO}

import java.nio.charset.StandardCharsets
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}

object SessionIndexSpec extends ZIOSpecDefault:
  def spec = suite("session index")(
    test("the file is mode 0600 and round-trips the respawn facts") {
      ZIO.scoped {
        for
          root <- ZIO.fromEither(Workspace.from("/work")).orDieWith(_ => new IllegalArgumentException("workspace"))
          row = SessionRow(
            SessionId("terret-1"),
            SessionId("grok-1"),
            root,
            Ceiling(Set(Permission.ReadWorkspace, Permission.RunCommands)),
            Some(ModelKey("grok-4.7")),
          )
          dir <- scratch
          path = dir.resolve(SessionIndex.FileName)
          index <- SessionIndex.file(path)
          _     <- index.save(row)
          got   <- index.get(row.session)
          by    <- index.byGrok(row.grok)
          text  <- ZIO.attempt(Files.readString(path, StandardCharsets.UTF_8)).orDie
          mode  <- ZIO.attempt(Files.getPosixFilePermissions(path)).orDie
        yield assertTrue(
          got == Some(row),
          by == Some(row),
          mode == PosixFilePermissions.fromString("rw-------"),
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
