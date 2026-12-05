package terret

import terret.error.TerretError
import terret.event.{Event, ToolCall}
import terret.redact.Redact
import zio.json.ast.Json
import zio.stream.ZStream
import zio.{Duration, Ref, UIO, ZIO}

import java.time.Instant

/** Emits `Event.Progress` at most once per `interval` while tool calls are happening.
  *
  * The text names those calls. A command shows its program and its subcommand. Notes from one window are dropped after
  * that window emits, so a later window does not repeat them. The text does not include file contents or command
  * output. A quiet window emits nothing. A progress event does not by itself keep the next window active.
  */
object TurnProgress:
  private val ArgLimit = 80
  private val Kept     = 8
  private val Shown    = 4
  private val Args     = List("path", "file_path", "target_file", "command")

  def phrase(call: ToolCall): String =
    val name = call.name.value
    val body = argument(call.input).fold(name) { value =>
      name match
        case "read_file" | "read"   => s"reading $value"
        case "run_terminal_command" =>
          val shown = commandHead(value)
          if shown.isEmpty then name else s"ran $shown"
        case other => s"$other $value"
    }
    Redact.text(clip(body))

  def attach[R](
      events: ZStream[R, TerretError, Event],
      interval: Duration,
      notice: Event.Progress => UIO[Unit] = _ => ZIO.unit,
  ): ZStream[R, TerretError, Event] =
    ZStream.unwrap {
      for
        now    <- ZIO.clockWith(_.instant)
        last   <- Ref.make(now)
        notes  <- Ref.make(List.empty[String])
        active <- Ref.make(false)
      yield
        val marked = events.tap {
          case Event.ToolStarted(call) =>
            notes.update(remember(phrase(call), _)) *> active.set(true)
          case Event.ToolUpdated(_) => active.set(true)
          case _                    => ZIO.unit
        }
        marked.mergeHaltLeft(ZStream.repeatZIO(due(last, notes, active, interval)).tap(notice))
    }

  private def remember(phrase: String, notes: List[String]): List[String] =
    val next = phrase :: notes
    if next.length <= Kept then next else next.take(Kept)

  private def due(
      last: Ref[Instant],
      notes: Ref[List[String]],
      active: Ref[Boolean],
      interval: Duration,
  ): ZIO[Any, Nothing, Event.Progress] =
    last.get.flatMap { seen =>
      ZIO.clockWith(_.instant).flatMap { now =>
        val wait = remaining(seen, now, interval)
        ZIO.sleep(wait) *> active.getAndSet(false).flatMap { happened =>
          ZIO.clockWith(_.instant).flatMap { at =>
            last.set(at) *> {
              if !happened then due(last, notes, active, interval)
              else
                notes.modify(found => (found, Nil)).flatMap { found =>
                  if found.nonEmpty then ZIO.succeed(Event.Progress(summary(found), at))
                  else due(last, notes, active, interval)
                }
            }
          }
        }
      }
    }

  private def summary(notes: List[String]): String =
    clip(notes.reverse.takeRight(Shown).mkString(", "))

  private def argument(json: Json): Option[String] =
    json match
      case obj: Json.Obj =>
        Args.collectFirst(Function.unlift(key => text(obj, key))).map(oneLine)
      case _ => None

  private def text(obj: Json.Obj, name: String): Option[String] =
    obj.fields.collectFirst { case (key, Json.Str(value)) if key == name && value.nonEmpty => value }

  /** The program and the subcommand. The rest of the command line stays out of the notice. */
  private def commandHead(raw: String): String =
    val line = raw.indexOf('\n') match
      case -1  => raw
      case cut => raw.substring(0, cut)
    line.trim.split("\\s+").toList.filter(_.nonEmpty).take(2).mkString(" ")

  private def oneLine(raw: String): String =
    val line = raw.indexOf('\n') match
      case -1  => raw
      case cut => raw.substring(0, cut)
    val trimmed = line.trim
    if trimmed.length <= ArgLimit then trimmed else trimmed.take(ArgLimit)

  private def clip(text: String): String =
    if text.length <= 160 then text else text.take(160)

  private def remaining(seen: Instant, now: Instant, interval: Duration): Duration =
    val elapsed = now.toEpochMilli - seen.toEpochMilli
    val left    = interval.toMillis - elapsed
    if left <= 0 then Duration.Zero else Duration.fromMillis(left)
end TurnProgress
