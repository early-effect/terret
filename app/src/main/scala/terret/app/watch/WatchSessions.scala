package terret.app.watch

import heddle.http.{Request, Response}
import zio.{Clock, IO, Promise, Random, Ref, UIO, ZIO, durationInt, durationLong}

import java.nio.charset.StandardCharsets.UTF_8
import java.security.{MessageDigest, SecureRandom}
import java.util.Base64
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec

enum WatchCryptoError:
  case Unavailable

private[app] enum WatchViewer(val id: String):
  case Access(actor: String)         extends WatchViewer(actor)
  case Session(active: WatchSession) extends WatchViewer(active.viewer)
  case Bootstrap(actor: String)      extends WatchViewer(actor)

  def signedIn: Boolean = this match
    case Access(_) | Session(_) => true
    case Bootstrap(_)           => false
end WatchViewer

private[app] final case class WatchSession private[watch] (
    key: String,
    viewer: String,
    expires: Long,
    revoked: Promise[Nothing, Unit],
):
  def ended: UIO[Unit] =
    Clock
      .currentTime(java.util.concurrent.TimeUnit.SECONDS)
      .flatMap(now => ZIO.sleep(math.max(0L, expires - now).seconds).raceFirst(revoked.await))

private[watch] object WatchSecrets:
  private val random          = new SecureRandom()
  private val encoder         = Base64.getUrlEncoder.withoutPadding()
  val challengeRandom: Random = Random.RandomScala(new scala.util.Random(random))

  def bytes: UIO[Array[Byte]] = ZIO.succeed {
    val value = new Array[Byte](32)
    random.nextBytes(value)
    value
  }

  def token: UIO[String]                         = bytes.map(encoder.encodeToString)
  def encode(value: Array[Byte]): String         = encoder.encodeToString(value)
  def same(left: String, right: String): Boolean = MessageDigest.isEqual(left.getBytes(UTF_8), right.getBytes(UTF_8))
  def randomToken(value: String): Boolean        = value.length == 43 && value.matches("[A-Za-z0-9_-]+")
end WatchSecrets

private[watch] object WatchCookie:
  val Session   = "terret_watch_session"
  val Login     = "terret_watch_login"
  val Github    = "terret_watch_github"
  val Bootstrap = "terret_watch_bootstrap"

  private def wire(name: String, secure: Boolean): String = if secure then s"__Host-$name" else name

  def read(request: Request, name: String, secure: Boolean): Option[String] =
    request.cookies.filter(_.name == wire(name, secure)).toList match
      case cookie :: Nil => Some(cookie.value)
      case _             => None

  def set(response: Response, name: String, value: String, maxAge: Long, secure: Boolean): Response =
    val sameSite    = if name == Github then "Lax" else "Strict"
    val (path, tls) = if secure then ("/", "; Secure") else ("/watch", "")
    response.addHeader(
      "Set-Cookie",
      s"${wire(name, secure)}=$value; Path=$path; Max-Age=$maxAge; HttpOnly; SameSite=$sameSite$tls",
    )
end WatchCookie

private[app] final class WatchSessions private (
    sign: String => IO[WatchCryptoError, String],
    rows: Ref[Map[String, WatchSession]],
):
  import WatchSessions.*

  def issue(viewer: String): IO[WatchCryptoError, Option[(String, WatchSession)]] =
    for
      now   <- Clock.currentTime(java.util.concurrent.TimeUnit.SECONDS)
      nonce <- WatchSecrets.token
      ended <- Promise.make[Nothing, Unit]
      expires = now + Lifetime.toSeconds
      key     = s"$nonce.$expires.$viewer"
      session = WatchSession(key, viewer, expires, ended)
      mac   <- sign(key)
      added <- rows.modify { current =>
        val live = current.filter((_, active) => active.expires > now)
        if live.size >= Capacity then (None, live)
        else (Some(s"$key.$mac" -> session), live.updated(key, session))
      }
    yield added

  def verify(raw: String): UIO[Option[WatchSession]] =
    if raw.length > 256 then ZIO.none
    else
      val split = raw.lastIndexOf('.')
      if split <= 0 then ZIO.none
      else
        val key      = raw.take(split)
        val supplied = raw.drop(split + 1)
        for
          signed <- sign(key).option
          now    <- Clock.currentTime(java.util.concurrent.TimeUnit.SECONDS)
          found  <- rows.get.map(_.get(key).filter(_.expires > now))
        yield found.filter(_ => signed.exists(WatchSecrets.same(_, supplied)))

  def revoke(session: WatchSession): UIO[Unit] =
    (rows.update(_ - session.key) *> session.revoked.succeed(())).uninterruptible.unit
end WatchSessions

private[app] object WatchSessions:
  val Lifetime          = 8.hours
  private val Capacity  = 256
  private val Algorithm = "HmacSHA256"

  def make: IO[WatchCryptoError, WatchSessions] =
    for
      raw <- WatchSecrets.bytes
      key  = new SecretKeySpec(raw, Algorithm)
      sign = (value: String) =>
        ZIO
          .attempt {
            val mac = Mac.getInstance(Algorithm)
            mac.init(key)
            WatchSecrets.encode(mac.doFinal(value.getBytes(UTF_8)))
          }
          .mapError(_ => WatchCryptoError.Unavailable)
      _    <- sign("")
      rows <- Ref.make(Map.empty[String, WatchSession])
    yield WatchSessions(sign, rows)
end WatchSessions
