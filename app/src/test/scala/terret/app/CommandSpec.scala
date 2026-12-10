package terret.app

import zio.Chunk
import zio.test.*

object CommandSpec extends ZIOSpecDefault:
  def spec = suite("command")(
    test("no arguments serves, and restart is not a command") {
      assertTrue(
        Command.parse(Chunk.empty) == Right(Invocation(Command.Serve, None)),
        Command.parse(Chunk("--config", "/etc/terret.conf")) == Right(
          Invocation(Command.Serve, Some("/etc/terret.conf"))
        ),
        Command.parse(Chunk("restart")) == Left(CommandError.Unknown("restart")),
        Command.parse(Chunk("nope")) == Left(CommandError.Unknown("nope")),
        Command.parse(Chunk("--config")) == Left(CommandError.ConfigMissing),
        Command.parse(Chunk("--config", "a", "--config", "b")) == Left(CommandError.ConfigRepeated),
      )
    }
  )
