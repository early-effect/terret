package terret.app

import zio.test.*

import java.nio.file.Path

object SessionFilesSpec extends ZIOSpecDefault:
  def spec = suite("session files")(
    test("the state directory is the configured path, or the pid file's directory") {
      val pid = Path.of("/var/terret/server.pid")
      assertTrue(
        SessionFiles.directory(None, pid) == Path.of("/var/terret"),
        SessionFiles.directory(Some(Path.of("/var/state")), pid) == Path.of("/var/state"),
        SessionFiles.file(Path.of("/var/state")) == Path.of("/var/state/sessions.json"),
      )
    }
  )
