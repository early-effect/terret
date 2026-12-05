package terret.session

import zio.{Config, Duration, durationInt}

import scala.util.control.NonFatal

/** How long a session with no run, resume, or gh call may sit before it is retired.
  *
  * `off` disables the sweep. Any other value is a positive finite duration. A missing key uses `default`. An invalid
  * value fails startup.
  */
enum RetireAfter:
  case Off
  case After(duration: Duration)

object RetireAfter:
  enum Error:
    case Invalid

  val DefaultWait: Duration = 7.days
  val default: RetireAfter  = After(DefaultWait)
  val invalid               = "expected off or a positive finite duration"

  def parse(raw: String): Either[Error, RetireAfter] =
    val text = raw.trim
    if text.equalsIgnoreCase("off") then Right(Off)
    else
      try
        Config.Duration.parse(text) match
          case Left(_)         => Left(Error.Invalid)
          case Right(duration) =>
            if duration.isPositive && duration.compareTo(Duration.Infinity) < 0 then Right(After(duration))
            else Left(Error.Invalid)
      catch case NonFatal(_) => Left(Error.Invalid)

  /** `sessions.retireAfter`, read under `terret`. For example, `7 days` or `off`. */
  val config: Config[RetireAfter] =
    Config.string
      .mapOrFail(raw => parse(raw).left.map(_ => Config.Error.InvalidData(message = invalid)))
      .nested("retireAfter")
      .nested("sessions")
      .withDefault(default)
end RetireAfter
