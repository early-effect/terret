package terret.catalog

import zio.{durationLong, IO, Ref, Semaphore, UIO, ZIO}

import java.time.Instant
import scala.collection.immutable.VectorMap

/** A bearer for one completion. `TimedOut` is the browser wait ending. */
enum MintFault:
  case Unavailable, Malformed, Failed, TimedOut

/** Runs an alias's auth plug.
  *
  * A provider command is a [[TokenCommand]]. The process command inherits the process environment and its standard
  * error, and its standard output is only `{"access_token","expires_in"}`. The Bedrock helper opens a browser from that
  * environment when SSO is expired. `refresh` sets `GROK_AUTH_EXPIRED`, which that helper treats as a forced login. The
  * completion waits up to the provider's timeout while the browser is open, then interrupts the command.
  *
  * {{{
  * mint.bearer(ThinkerAuth.Provider(AuthProviderName("bedrock-sso")), refresh = false)
  * }}}
  */
trait BearerMint:
  def bearer(auth: ThinkerAuth, refresh: Boolean): IO[MintFault, Option[Secret]]

object BearerMint:
  /** The env var Grok's token helpers already understand. A refresh is a new login, not the cached bearer. */
  val Expired: String = "GROK_AUTH_EXPIRED"

  private val MarginSeconds = 300L

  def live(catalog: AliasCatalog): UIO[BearerMint] =
    live(catalog, TokenCommand.process)

  def live(catalog: AliasCatalog, command: TokenCommand): UIO[BearerMint] =
    for
      lock  <- Semaphore.make(1)
      cache <- Ref.make(VectorMap.empty[AuthProviderName, Cached])
    yield Live(catalog, command, lock, cache)

  private final case class Cached(secret: Secret, until: Instant)

  private final class Live(
      catalog: AliasCatalog,
      command: TokenCommand,
      lock: Semaphore,
      cache: Ref[VectorMap[AuthProviderName, Cached]],
  ) extends BearerMint:
    def bearer(auth: ThinkerAuth, refresh: Boolean): IO[MintFault, Option[Secret]] = auth match
      case ThinkerAuth.None         => ZIO.succeed(None)
      case ThinkerAuth.Secret(name) =>
        catalog.readCredential(name).mapError(fromCatalog).flatMap {
          case Some(secret) => ZIO.succeed(Some(secret))
          case None         => ZIO.fail(MintFault.Unavailable)
        }
      case ThinkerAuth.Env(name) =>
        zio.System.env(name.value).mapError(_ => MintFault.Unavailable).flatMap {
          case Some(raw) => ZIO.fromEither(Secret.from(raw)).mapBoth(_ => MintFault.Malformed, Some(_))
          case None      => ZIO.fail(MintFault.Unavailable)
        }
      case ThinkerAuth.Provider(name) => lock.withPermit(providerBearer(name, refresh))

    private def providerBearer(name: AuthProviderName, refresh: Boolean): IO[MintFault, Option[Secret]] =
      ZIO.clockWith(_.instant).flatMap { now =>
        cache.get.flatMap { saved =>
          saved.get(name).filter(item => !refresh && item.until.isAfter(now)) match
            case Some(item) => ZIO.succeed(Some(item.secret))
            case None       =>
              catalog.readProvider(name).mapError(fromCatalog).flatMap {
                case None           => ZIO.fail(MintFault.Unavailable)
                case Some(provider) =>
                  run(provider, refresh).flatMap { (secret, ttl) =>
                    val until = cacheUntil(now, ttl, provider.tokenTtlSecs)
                    cache.update(_.updated(name, Cached(secret, until))).as(Some(secret))
                  }
              }
        }
      }

    private def run(provider: AuthProvider, refresh: Boolean): IO[MintFault, (Secret, Long)] =
      command.run(provider, refresh).timeoutFail(MintFault.TimedOut)(provider.timeoutSecs.value.seconds)

    private def cacheUntil(now: Instant, expiresIn: Long, cap: Option[TokenTtl]): Instant =
      val life = cap.fold(expiresIn)(ttl => math.min(expiresIn, ttl.value))
      val kept = life - MarginSeconds
      if kept <= 0 then now else now.plusSeconds(kept)
  end Live

  private def fromCatalog(fault: CatalogFault): MintFault = fault match
    case CatalogFault.Malformed                                                    => MintFault.Malformed
    case CatalogFault.Unreadable | CatalogFault.Unwritable | CatalogFault.Rejected => MintFault.Unavailable
end BearerMint
