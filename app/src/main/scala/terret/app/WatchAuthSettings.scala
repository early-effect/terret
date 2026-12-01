package terret.app

import java.net.URI
import java.util.Locale
import scala.util.Try
import zio.Config
import zio.Config.Secret

private[app] final case class GithubWatchAuth(clientId: String, clientSecret: Secret, owner: String)

enum WatchAuthError:
  case Origin, NativePolicy, GithubIncomplete, GithubOwner
  case Port(value: Int)
  case SamePort(value: Int)

  def render: String = this match
    case Origin       => "terret.watch.origin must be the browser origin (HTTPS or loopback HTTP)"
    case NativePolicy =>
      "native watch login needs terret.watch.origin in terret.passkey.origins, a matching terret.passkey.rpId, and a persistent terret.passkey.file"
    case GithubIncomplete => "terret.githubAuth requires clientId, clientSecret, and owner"
    case GithubOwner      => "terret.githubAuth.owner must be a GitHub username"
    case Port(value)      => s"terret.watch.port is 1 to 65535, got $value"
    case SamePort(value)  => s"terret.watch.port $value is already the local listener port"
end WatchAuthError

private[app] final class WatchOrigin private (
    val value: String,
    val authority: String,
    host: String,
    val secure: Boolean,
):
  def callback: String                   = s"$value/watch/github/callback"
  def acceptsRpId(rpId: String): Boolean = host == rpId || host.endsWith(s".$rpId")

private[app] object WatchOrigin:
  def from(raw: String): Either[WatchAuthError, WatchOrigin] =
    Try(URI(raw)).toOption
      .flatMap { uri =>
        val secure = uri.getScheme == "https"
        val port   = uri.getPort
        Option(uri.getHost).flatMap { host =>
          val loopback  = Set("localhost", "127.0.0.1", "[::1]").contains(host)
          val authority = if port == -1 then host else s"$host:$port"
          val canonical = s"${uri.getScheme}://$authority"
          Option.when(
            (secure || (uri.getScheme == "http" && loopback)) && port != 0 && port <= 65535 &&
              port != (if secure then 443 else 80) && raw == canonical && raw == raw.toLowerCase(Locale.ROOT)
          )(new WatchOrigin(raw, authority, host, secure))
        }
      }
      .toRight(WatchAuthError.Origin)

final case class WatchAuthSettings private[app] (
    private[app] val origin: Option[WatchOrigin],
    private[app] val native: Boolean,
    private[app] val github: Option[GithubWatchAuth],
    private[app] val port: Option[Int],
):
  private[app] def listener(access: Option[AccessConfig]): Option[Int] =
    Option.when(native || github.nonEmpty || access.nonEmpty)(
      port.orElse(access.map(_.port)).getOrElse(AccessConfig.TunnelPort)
    )

  private[app] def validatePort(local: Listen, access: Option[AccessConfig]): Either[WatchAuthError, Unit] =
    port.orElse(listener(access)) match
      case Some(value) if value < 1 || value > 65535 => Left(WatchAuthError.Port(value))
      case Some(value)                               =>
        local match
          case Listen.Http(_, localPort) if localPort == value => Left(WatchAuthError.SamePort(value))
          case Listen.Http(_, _) | Listen.Stdio                => Right(())
      case None => Right(())
end WatchAuthSettings

object WatchAuthSettings:
  val disabled: WatchAuthSettings = WatchAuthSettings(None, false, None, None)

  final case class Raw(
      origin: Option[String] = None,
      native: Boolean = false,
      port: Option[Int] = None,
      clientId: Option[String] = None,
      clientSecret: Option[Secret] = None,
      owner: Option[String] = None,
  )

  private final case class WatchRaw(origin: Option[String], native: Boolean, port: Option[Int])
  private final case class GithubRaw(id: Option[String], secret: Option[Secret], owner: Option[String])

  private[app] val raw: Config[Raw] =
    val watch = (Config.string("origin").optional ++ Config.boolean("nativePasskey").withDefault(false) ++
      Config.int("port").optional).nested("watch").map(WatchRaw.apply)
    val github = (Config.string("clientId").optional ++ Config.secret("clientSecret").optional ++
      Config.string("owner").optional).nested("githubAuth").map(GithubRaw.apply)
    (watch ++ github).map { (watch, github) =>
      Raw(watch.origin, watch.native, watch.port, github.id, github.secret, github.owner)
    }

  private[app] def decode(raw: Raw, passkey: PasskeySettings): Either[WatchAuthError, WatchAuthSettings] =
    for
      github <- (raw.clientId, raw.clientSecret, raw.owner) match
        case (None, None, None)                                                                 => Right(None)
        case (Some(id), Some(secret), Some(owner)) if id.trim.nonEmpty && secret.value.nonEmpty =>
          val login = owner.trim.toLowerCase(Locale.ROOT)
          Either.cond(
            login.matches("[a-z0-9](?:[a-z0-9-]{0,37}[a-z0-9])?"),
            Some(GithubWatchAuth(id.trim, secret, login)),
            WatchAuthError.GithubOwner,
          )
        case _ => Left(WatchAuthError.GithubIncomplete)
      origin <- raw.origin match
        case Some(value)                           => WatchOrigin.from(value.trim).map(Some(_))
        case None if raw.native || github.nonEmpty => Left(WatchAuthError.Origin)
        case None                                  => Right(None)
      _ <- Either.cond(
        !raw.native || (passkey.file.nonEmpty && origin
          .exists(o => passkey.origins(o.value) && o.acceptsRpId(passkey.rpId))),
        (),
        WatchAuthError.NativePolicy,
      )
    yield WatchAuthSettings(origin, raw.native, github, raw.port)
end WatchAuthSettings
