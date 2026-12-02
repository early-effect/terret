package terret.grok

import zio.{Config, Duration, durationInt}

import scala.util.control.NonFatal

enum GrokTransport:
  case Cli
  case AcpStdio
  case AcpWebSocket

enum GrokApproval:
  case Ask
  case Always

final case class AcpBind private (host: String, port: Int, secret: String)

object AcpBind:
  def make(host: String, port: Int, secret: String): Either[GrokConfigError, AcpBind] =
    if host.isEmpty then Left(GrokConfigError.EmptyHost)
    else if secret.isEmpty then Left(GrokConfigError.EmptySecret)
    else if port < 1 || port > 65535 then Left(GrokConfigError.PortOutOfRange(port))
    else Right(AcpBind(host, port, secret))

/** How long a local ACP stdio generation may stay alive without work. */
final case class GrokIdleTimeout private (duration: Duration)

object GrokIdleTimeout:
  enum Error:
    case InvalidDuration

  val default: GrokIdleTimeout = GrokIdleTimeout(15.minutes)

  def from(duration: Duration): Either[Error, GrokIdleTimeout] =
    if duration.isNegative || duration.isZero || duration.compareTo(Duration.Infinity) >= 0 then
      Left(Error.InvalidDuration)
    else Right(GrokIdleTimeout(duration))

  /** `grok.idleTimeout`, read under `terret` by the application. For example, `30 seconds`. */
  val config: Config[GrokIdleTimeout] =
    // Read text before parsing so a bad override cannot fall back to the file provider.
    Config.string
      .mapOrFail(raw =>
        parse(raw).left.map(_ => Config.Error.InvalidData(message = "expected a positive finite duration"))
      )
      .nested("idleTimeout")
      .nested("grok")
      .withDefault(default)

  private def parse(raw: String): Either[Error, GrokIdleTimeout] =
    try Config.Duration.parse(raw.trim).left.map(_ => Error.InvalidDuration).flatMap(from)
    catch case NonFatal(_) => Left(Error.InvalidDuration)
end GrokIdleTimeout

final case class GrokConfig private (
    command: String,
    transport: GrokTransport,
    approval: GrokApproval,
    bind: Option[AcpBind],
    idleTimeout: GrokIdleTimeout = GrokIdleTimeout.default,
):
  def withApproval(next: GrokApproval): GrokConfig = copy(approval = next)

  def withIdleTimeout(next: GrokIdleTimeout): GrokConfig = copy(idleTimeout = next)
end GrokConfig

object GrokConfig:
  val cli: GrokConfig   = GrokConfig("grok", GrokTransport.Cli, GrokApproval.Ask, None)
  val stdio: GrokConfig = GrokConfig("grok", GrokTransport.AcpStdio, GrokApproval.Ask, None)

  def socket(bind: AcpBind): GrokConfig =
    GrokConfig("grok", GrokTransport.AcpWebSocket, GrokApproval.Ask, Some(bind))

  val unbound: GrokConfig = GrokConfig("grok", GrokTransport.AcpWebSocket, GrokApproval.Ask, None)

  def make(
      command: String,
      transport: GrokTransport,
      approval: GrokApproval,
      bind: Option[AcpBind],
      idleTimeout: GrokIdleTimeout = GrokIdleTimeout.default,
  ): Either[GrokConfigError, GrokConfig] =
    if command.isEmpty then Left(GrokConfigError.EmptyCommand)
    else Right(GrokConfig(command, transport, approval, bind, idleTimeout))
end GrokConfig

enum GrokConfigError:
  case EmptyCommand
  case EmptyHost
  case EmptySecret
  case PortOutOfRange(port: Int)
