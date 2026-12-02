package terret.grok

import zio.{Duration, durationInt}
import zio.test.*

object GrokConfigSpec extends ZIOSpecDefault:
  def spec = suite("GrokConfig")(
    test("command, host, secret, and port are checked") {
      assertTrue(
        GrokConfig.make("", GrokTransport.Cli, GrokApproval.Ask, None) == Left(GrokConfigError.EmptyCommand),
        AcpBind.make("", 1, "s") == Left(GrokConfigError.EmptyHost),
        AcpBind.make("127.0.0.1", 1, "") == Left(GrokConfigError.EmptySecret),
        AcpBind.make("127.0.0.1", 0, "s") == Left(GrokConfigError.PortOutOfRange(0)),
        GrokConfig.unbound.bind.isEmpty,
      )
    },
    test("the Grok idle timeout is positive and representable by a finite ZIO sleep") {
      assertTrue(
        GrokConfig.stdio.idleTimeout.duration == 15.minutes,
        GrokIdleTimeout.from(1.nanos).map(_.duration) == Right(1.nanos),
        GrokIdleTimeout.from(Duration.Zero) == Left(GrokIdleTimeout.Error.InvalidDuration),
        GrokIdleTimeout.from(Duration.fromSeconds(-1)) == Left(GrokIdleTimeout.Error.InvalidDuration),
        GrokIdleTimeout.from(Duration.Infinity) == Left(GrokIdleTimeout.Error.InvalidDuration),
        GrokIdleTimeout.from(Duration.fromSeconds(10000000000L)) == Left(GrokIdleTimeout.Error.InvalidDuration),
      )
    },
  )
