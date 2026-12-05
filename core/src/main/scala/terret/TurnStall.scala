package terret

import terret.config.CommandBudget
import terret.error.TerretError
import terret.event.{Event, ToolCall}
import zio.json.ast.Json
import zio.stream.ZStream
import zio.{Duration, Ref, UIO, ZIO}

import java.time.Instant

/** Emits `Event.Stalled` when a turn's output is quiet for `quiet`.
  *
  * The stall side ends when the turn stream ends. A stall does not move the quiet deadline, and a quiet stretch emits
  * it once. A live terminal command emits none: the command timeout is the limit on that command.
  */
object TurnStall:
  private val RepeatCap = 1

  private val TerminalNames = Set(
    "run_terminal_command",
    "run_terminal_cmd",
    "bash",
    "shell",
    "sh",
    "execute",
  )

  def summary(quiet: Duration): String =
    s"turn output has not changed for ${CommandBudget.render(quiet)}"

  def attach[R](
      events: ZStream[R, TerretError, Event],
      quiet: Duration,
      notice: Event.Stalled => UIO[Unit] = _ => ZIO.unit,
  ): ZStream[R, TerretError, Event] =
    ZStream.unwrap {
      for
        now     <- ZIO.clockWith(_.instant)
        last    <- Ref.make(now)
        live    <- Ref.make(Set.empty[String])
        repeats <- Ref.make(0)
      yield
        val marked = events.tap {
          case Event.Stalled(_, _)                       => ZIO.unit
          case Event.ToolStarted(call) if terminal(call) =>
            live.update(_ + call.id.value) *> touch(last, repeats)
          case Event.ToolUpdated(call) if finished(call.input) =>
            live.update(_ - call.id.value) *> touch(last, repeats)
          case _ => touch(last, repeats)
        }
        marked.mergeHaltLeft(ZStream.repeatZIO(due(last, live, repeats, quiet)).tap(notice))
    }

  private def touch(last: Ref[Instant], repeats: Ref[Int]): ZIO[Any, Nothing, Unit] =
    ZIO.clockWith(_.instant).flatMap(last.set) *> repeats.set(0)

  private def due(
      last: Ref[Instant],
      live: Ref[Set[String]],
      repeats: Ref[Int],
      quiet: Duration,
  ): ZIO[Any, Nothing, Event.Stalled] =
    last.get.flatMap { seen =>
      ZIO.clockWith(_.instant).flatMap { now =>
        val wait = remaining(seen, now, quiet)
        ZIO.sleep(wait) *> last.get.flatMap { still =>
          if still != seen then due(last, live, repeats, quiet)
          else
            live.get.flatMap { running =>
              if running.nonEmpty then ZIO.sleep(quiet) *> due(last, live, repeats, quiet)
              else
                repeats.get.flatMap { sent =>
                  if sent >= RepeatCap then ZIO.sleep(quiet) *> due(last, live, repeats, quiet)
                  else
                    repeats.set(sent + 1) *>
                      ZIO.clockWith(_.instant).map { at =>
                        Event.Stalled(summary(quiet), at)
                      }
                }
            }
        }
      }
    }

  private def terminal(call: ToolCall): Boolean =
    val name = call.name.value.trim.toLowerCase
    TerminalNames.contains(name) || name.startsWith("execute ")

  private def finished(json: Json): Boolean =
    json match
      case obj: Json.Obj =>
        obj.fields.exists {
          case ("exit_code" | "exitCode", Json.Num(_))     => true
          case ("status", Json.Str(value)) if ended(value) => true
          case (_, child)                                  => finished(child)
        }
      case Json.Arr(values) => values.exists(finished)
      case _                => false

  private def ended(status: String): Boolean =
    status.equalsIgnoreCase("completed") ||
      status.equalsIgnoreCase("failed") ||
      status.equalsIgnoreCase("error") ||
      status.equalsIgnoreCase("ok")

  private def remaining(seen: Instant, now: Instant, quiet: Duration): Duration =
    val elapsed = now.toEpochMilli - seen.toEpochMilli
    val left    = quiet.toMillis - elapsed
    if left <= 0 then Duration.Zero else Duration.fromMillis(left)
end TurnStall
