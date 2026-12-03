package terret.app

import zio.test.*

import java.nio.file.Path

object SessionFilesSpec extends ZIOSpecDefault:
  def spec = suite("session files")(
    test("the state directory is absolute, or the pid file's directory") {
      val pid = Path.of("/var/terret/server.pid")
      assertTrue(
        SessionFiles.directory(None, pid) == Right(Path.of("/var/terret")),
        SessionFiles.directory(Some(Path.of("/var/state")), pid) == Right(Path.of("/var/state")),
        SessionFiles.directory(Some(Path.of("relative")), pid) == Left(ProcessError.State),
        SessionFiles.directory(None, Path.of("server.pid")) == Left(ProcessError.State),
      ) && assertTrue(
        SessionFiles.file(Path.of("/var/state")) == Path.of("/var/state/sessions.json")
      )
    }
  )
