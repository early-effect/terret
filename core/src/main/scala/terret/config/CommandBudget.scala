package terret.config

import zio.{Duration, durationInt}

/** How long one command may run, how long a turn may sit without new output, and how often a running turn may report
  * progress.
  *
  * All three are positive. `command` is `terret.command.timeout`. `stall` is `terret.command.stall`. `progress` is
  * `terret.command.progress`.
  */
final case class CommandBudget(
    command: Duration,
    stall: Duration,
    progress: Duration = CommandBudget.progressDefault,
)

object CommandBudget:
  val commandDefault: Duration  = 15.minutes
  val stallDefault: Duration    = 10.minutes
  val progressDefault: Duration = 5.minutes
  val default: CommandBudget    = CommandBudget(commandDefault, stallDefault, progressDefault)

  def from(
      command: Duration,
      stall: Duration,
      progress: Duration,
  ): Either[CommandBudgetError, CommandBudget] =
    bounded("command.timeout", command, Duration.fromNanos(1)).flatMap { timeout =>
      bounded("command.stall", stall, 1.millis).flatMap { quiet =>
        bounded("command.progress", progress, 1.millis).map(pace => CommandBudget(timeout, quiet, pace))
      }
    }

  /** Whole days, hours, minutes, or seconds. One unit, so a refusal can name the cap. */
  def render(duration: Duration): String =
    val seconds       = duration.toSeconds
    val (count, unit) =
      if seconds >= 86400 && seconds % 86400 == 0 then (seconds / 86400, "day")
      else if seconds >= 3600 && seconds % 3600 == 0 then (seconds / 3600, "hour")
      else if seconds >= 60 && seconds % 60 == 0 then (seconds / 60, "minute")
      else (seconds, "second")
    val name = if count == 1 then unit else unit + "s"
    s"$count $name"

  private def bounded(name: String, value: Duration, min: Duration): Either[CommandBudgetError, Duration] =
    if value.isZero || value.isNegative then Left(CommandBudgetError.NonPositive(name))
    else if value.compareTo(min) < 0 then Left(CommandBudgetError.SubMillisecond(name))
    else if value.compareTo(Duration.Infinity) >= 0 then Left(CommandBudgetError.Oversized(name))
    else Right(value)
end CommandBudget

enum CommandBudgetError:
  case NonPositive(name: String)
  case SubMillisecond(name: String)
  case Oversized(name: String)

  def render: String =
    this match
      case NonPositive(name)    => s"$name must be positive"
      case SubMillisecond(name) => s"$name must be at least one millisecond"
      case Oversized(name)      => s"$name must be finite and shorter than Long.MaxValue nanoseconds"
end CommandBudgetError
