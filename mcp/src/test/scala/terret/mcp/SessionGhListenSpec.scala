package terret.mcp

import zio.test.*
import zio.{ConfigProvider, ZIO}

object SessionGhListenSpec extends ZIOSpecDefault:
  def spec = suite("session GitHub listen port")(
    test("a port is 1 to 65535 and is not the main listener") {
      assertTrue(
        SessionGhListen.from(9) == Right(SessionGhListen(9)),
        SessionGhListen.from(0) == Left(SessionGhListenError.Port(0)),
        SessionGhListen.from(65536) == Left(SessionGhListenError.Port(65536)),
        SessionGhListen.distinct(SessionGhListen(8091), Some(8080)) == Right(SessionGhListen(8091)),
        SessionGhListen.distinct(SessionGhListen(8080), Some(8080)) == Left(SessionGhListenError.SamePort(8080)),
        SessionGhListen.distinct(SessionGhListen(8080), None) == Right(SessionGhListen(8080)),
        SessionGhListen(8091).url == "http://127.0.0.1:8091/mcp",
      )
    },
    test("zio config accepts one port and fails closed on a bad one") {
      for
        present <- load(Map("sessionGh.port" -> "9"))
        zero    <- load(Map("sessionGh.port" -> "0")).either
        wide    <- load(Map("sessionGh.port" -> "65536")).either
        word    <- load(Map("sessionGh.port" -> "nope")).either
        missing <- load(Map.empty).either
      yield assertTrue(
        present == SessionGhListen(9),
        failed(zero).exists(_.contains("1 to 65535")),
        failed(wide).exists(_.contains("65536")),
        word.isLeft,
        missing.isLeft,
      )
    },
  )

  private def load(values: Map[String, String]) =
    ZIO.config(SessionGhListen.config).withConfigProvider(ConfigProvider.fromMap(values))

  private def failed(result: Either[zio.Config.Error, SessionGhListen]): Option[String] =
    result.left.toOption.map(_.toString)
end SessionGhListenSpec
