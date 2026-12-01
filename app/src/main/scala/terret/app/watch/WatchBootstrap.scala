package terret.app.watch

import zio.{Clock, Ref, UIO, ZIO, durationInt}

private[app] final class WatchBootstrap private (enrollment: PasskeyEnrollment, state: Ref[WatchBootstrap.State]):
  import WatchBootstrap.*

  private[watch] def exchange(presented: String): UIO[Option[String]] =
    enrollment.state.flatMap {
      case EnrollmentState.Empty =>
        for
          token   <- WatchSecrets.token
          now     <- Clock.currentTime(java.util.concurrent.TimeUnit.SECONDS)
          granted <- state.modify {
            case State.Open(code) if WatchSecrets.same(code, presented) =>
              (Some(token), State.Claimed(token, now + Lifetime.toSeconds))
            case current => (None, current)
          }
        yield granted
      case EnrollmentState.Enrolled | EnrollmentState.Disabled => ZIO.none
    }

  private[watch] def available: UIO[Boolean] = enrollment.state.zipWith(state.get) {
    case (EnrollmentState.Empty, State.Open(_)) => true
    case _                                      => false
  }

  private[watch] def viewer(raw: Option[String]): UIO[Option[WatchViewer.Bootstrap]] =
    for
      enrolled <- enrollment.state
      current  <- state.get
      now      <- Clock.currentTime(java.util.concurrent.TimeUnit.SECONDS)
    yield (enrolled, current) match
      case (EnrollmentState.Empty, State.Claimed(token, expires))
          if expires > now && raw.exists(WatchSecrets.same(token, _)) =>
        Some(WatchViewer.Bootstrap("bootstrap"))
      case _ => None
end WatchBootstrap

private[app] object WatchBootstrap:
  private enum State:
    case Open(code: String)
    case Claimed(token: String, expires: Long)

  private[watch] val Lifetime = 10.minutes

  def start(enrollment: PasskeyEnrollment): UIO[Option[(WatchBootstrap, String)]] =
    enrollment.state.flatMap {
      case EnrollmentState.Empty =>
        for
          code  <- WatchSecrets.token
          state <- Ref.make[State](State.Open(code))
        yield Some(WatchBootstrap(enrollment, state) -> code)
      case EnrollmentState.Disabled | EnrollmentState.Enrolled => ZIO.none
    }
end WatchBootstrap
