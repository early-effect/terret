package terret

import terret.config.CommandBudget
import terret.error.TerretError
import terret.event.Event
import zio.stream.ZStream
import zio.{Duration, Ref, ZIO}

import java.time.Instant

/** Emits `Event.Stalled` when a turn's output is quiet for `quiet`.
  *
  * The stall side ends when the turn stream ends. A stall does not move the quiet deadline.
  */
object TurnStall:
  def summary(quiet: Duration): String =
    s"turn output has not changed for ${CommandBudget.render(quiet)}"

  def attach[R](events: ZStream[R, TerretError, Event], quiet: Duration): ZStream[R, TerretError, Event] =
    ZStream.unwrap {
      for
        now  <- ZIO.clockWith(_.instant)
        last <- Ref.make(now)
      yield
        val marked = events.tap {
          case Event.Stalled(_, _) => ZIO.unit
          case _                   => ZIO.clockWith(_.instant).flatMap(last.set)
        }
        marked.mergeHaltLeft(ZStream.repeatZIO(due(last, quiet)))
    }

  private def due(last: Ref[Instant], quiet: Duration): ZIO[Any, Nothing, Event.Stalled] =
    last.get.flatMap { seen =>
      ZIO.clockWith(_.instant).flatMap { now =>
        val wait = remaining(seen, now, quiet)
        ZIO.sleep(wait) *> last.get.flatMap { still =>
          if still != seen then due(last, quiet)
          else
            ZIO.clockWith(_.instant).flatMap { at =>
              last.set(at).as(Event.Stalled(summary(quiet), at))
            }
        }
      }
    }

  private def remaining(seen: Instant, now: Instant, quiet: Duration): Duration =
    val elapsed = now.toEpochMilli - seen.toEpochMilli
    val left    = quiet.toMillis - elapsed
    if left <= 0 then Duration.Zero else Duration.fromMillis(left)
end TurnStall
