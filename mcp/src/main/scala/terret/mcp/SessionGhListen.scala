package terret.mcp

import zio.Config

/** Loopback port for the session GitHub HTTP server. The host is not configurable. */
final case class SessionGhListen(port: Int):
  def url: String = s"http://127.0.0.1:$port/mcp"

enum SessionGhListenError:
  case Port(value: Int)
  case SamePort(value: Int)

  def message: String = this match
    case Port(value)     => s"terret.sessionGh.port is 1 to 65535, got $value"
    case SamePort(value) =>
      s"terret.sessionGh.port $value is the main listener, and the session GitHub listener needs its own port"
end SessionGhListenError

object SessionGhListen:
  def from(port: Int): Either[SessionGhListenError, SessionGhListen] =
    if port < 1 || port > 65535 then Left(SessionGhListenError.Port(port))
    else Right(SessionGhListen(port))

  /** `main` is the process listen port when that listen is HTTP. */
  def distinct(listen: SessionGhListen, main: Option[Int]): Either[SessionGhListenError, SessionGhListen] =
    main match
      case Some(port) if port == listen.port => Left(SessionGhListenError.SamePort(port))
      case _                                 => Right(listen)

  val config: Config[SessionGhListen] =
    Config.int("port").nested("sessionGh").mapOrFail { port =>
      from(port).left.map(error => Config.Error.InvalidData(message = error.message))
    }
end SessionGhListen
