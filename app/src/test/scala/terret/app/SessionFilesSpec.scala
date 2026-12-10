package terret.app

import zio.test.*

import java.nio.file.Path

object SessionFilesSpec extends ZIOSpecDefault:
  def spec = suite("session files")(
    test("the state directory is absolute, and subscriptions live in it") {
      val dir = Path.of("/var/terret")
      assertTrue(
        SessionFiles.directory(None) == Right(SessionFiles.defaultDirectory.normalize),
        SessionFiles.directory(Some(dir)) == Right(dir),
        SessionFiles.directory(Some(Path.of("relative"))) == Left(ProcessError.State),
        SessionFiles.file(dir) == dir.resolve("sessions.json"),
        Subscriptions.in(dir) == dir.resolve("subscriptions.json"),
        Subscriptions.file == Subscriptions.in(SessionFiles.defaultDirectory),
      )
    }
  )
