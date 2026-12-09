package terret.catalog

import zio.json.*
import zio.{IO, Ref, Semaphore, UIO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant
import java.util.concurrent.TimeUnit
import scala.collection.immutable.VectorMap

/** A bearer for one completion. `TimedOut` is the browser wait ending. */
enum MintFault:
  case Unavailable, Malformed, Failed, TimedOut

/** Runs an alias's auth plug.
  *
  * A provider command inherits the process environment and its standard error, and its standard output is only
  * `{"access_token","expires_in"}`. The Bedrock helper opens a browser from that environment when SSO is expired.
  * `refresh` sets `GROK_AUTH_EXPIRED`, which that helper treats as a forced login. The completion waits up to the
  * provider's timeout while the browser is open.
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
  private val MaxOutput     = 256 * 1024
  private val StopWait      = 1L

  def live(catalog: AliasCatalog): UIO[BearerMint] =
    for
      lock  <- Semaphore.make(1)
      cache <- Ref.make(VectorMap.empty[AuthProviderName, Cached])
    yield Live(catalog, lock, cache)

  private final case class Cached(secret: Secret, until: Instant)

  private final case class Minted(access_token: String, expires_in: Long) derives JsonCodec

  private final class Live(
      catalog: AliasCatalog,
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
      ZIO.scoped {
        ZIO.acquireRelease(start(provider, refresh))(stop).flatMap { process =>
          ZIO
            .attemptBlockingInterrupt(finish(process, provider.timeoutSecs))
            .refineOrDie(failed)
            .flatMap(ZIO.fromEither)
        }
      }

    private def finish(process: Process, timeoutSecs: Long): Either[MintFault, (Secret, Long)] =
      val done = process.waitFor(timeoutSecs, TimeUnit.SECONDS)
      if !done then
        halt(process)
        Left(MintFault.TimedOut)
      else if process.exitValue() != 0 then Left(MintFault.Failed)
      else readCapped(process).flatMap(decode)

    private def start(provider: AuthProvider, refresh: Boolean): IO[MintFault, Process] =
      ZIO
        .attemptBlocking {
          val builder = new ProcessBuilder((provider.command.value +: provider.args.toList)*)
          builder.redirectError(ProcessBuilder.Redirect.INHERIT)
          builder.redirectInput(ProcessBuilder.Redirect.INHERIT)
          val env = builder.environment()
          if refresh then env.put(Expired, "1") else env.remove(Expired)
          builder.start()
        }
        .refineOrDie(failed)

    private def stop(process: Process): UIO[Unit] =
      ZIO.attemptBlocking {
        halt(process)
        process.waitFor(StopWait, TimeUnit.SECONDS)
        ()
      }.ignore

    /** The helper may have spawned the browser login. Killing only the shell would leave that child running. */
    private def halt(process: Process): Unit =
      val handle = process.toHandle()
      handle.descendants().forEach(child => child.destroyForcibly())
      handle.destroyForcibly()

    private def readCapped(process: Process): Either[MintFault, String] =
      val bytes = process.getInputStream.readNBytes(MaxOutput + 1)
      if bytes.length > MaxOutput then
        halt(process)
        Left(MintFault.Malformed)
      else Right(new String(bytes, UTF_8))

    private def decode(text: String): Either[MintFault, (Secret, Long)] =
      text.trim.fromJson[Minted].left.map(_ => MintFault.Malformed).flatMap { minted =>
        if minted.expires_in <= 0 then Left(MintFault.Malformed)
        else
          Secret.from(minted.access_token).left.map(_ => MintFault.Malformed).map(secret => (secret, minted.expires_in))
      }

    private def cacheUntil(now: Instant, expiresIn: Long, cap: Option[Long]): Instant =
      val life = cap.fold(expiresIn)(math.min(expiresIn, _))
      val kept = life - MarginSeconds
      if kept <= 0 then now else now.plusSeconds(kept)

    private val failed: PartialFunction[Throwable, MintFault] =
      case _: IOException | _: SecurityException | _: InterruptedException => MintFault.Failed
  end Live

  private def fromCatalog(fault: CatalogFault): MintFault = fault match
    case CatalogFault.Malformed                                                    => MintFault.Malformed
    case CatalogFault.Unreadable | CatalogFault.Unwritable | CatalogFault.Rejected => MintFault.Unavailable
end BearerMint
