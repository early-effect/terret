package terret.activity

import terret.event.{Event, PlanStep, ToolCall}
import zio.json.ast.Json
import zio.Chunk

import java.time.Instant

/** One fact on the live view. A repeated tool frame that adds no output is absent. */
enum ActivityKind:
  case ToolStarted
  case ToolFinished
  case Output
  case TestLine
  case Plan
  case Message
  case Refused

final case class ActivityNote(
    kind: ActivityKind,
    call: Option[String],
    name: Option[String],
    status: Option[String],
    text: String,
)

/** One activity fact the watch page can place in a tree. `parent` is `turn:<epoch>` or the tool call id. */
final case class ActivityEvent(
    id: String,
    parent: String,
    kind: ActivityKind,
    call: Option[String],
    name: Option[String],
    status: Option[String],
    text: String,
    at: Instant,
)

/** Output already emitted for each tool call, so the next frame can be a suffix. */
final case class ActivityMemory(calls: Map[String, ActivityMemory.Call], plan: String, message: String)

object ActivityMemory:
  final case class Call(name: String, output: String, status: String, finished: Boolean, tests: Set[String])

  val empty: ActivityMemory = ActivityMemory(Map.empty, "", "")

  def call(name: String): Call = Call(name, "", "started", false, Set.empty)
end ActivityMemory

/** Fold ACP tool frames into deltas. A frame that repeats the output so far emits nothing. */
object Activity:
  def observe(events: Chunk[Event]): Chunk[ActivityNote] =
    events
      .foldLeft((ActivityMemory.empty, Chunk.empty[ActivityNote])) { case ((memory, acc), event) =>
        val (next, notes) = step(memory, event)
        (next, acc ++ notes)
      }
      ._2

  /** `id` is the call id for a tool start, and `<index>:<nth>` otherwise. A tool start hangs under the turn. Output, a
    * test line, and a finish hang under the call.
    */
  def place(index: Long, turn: Long, at: Instant, notes: Chunk[ActivityNote]): Chunk[ActivityEvent] =
    notes.zipWithIndex.map { (note, nth) =>
      val underCall = note.kind match
        case ActivityKind.Output | ActivityKind.TestLine | ActivityKind.ToolFinished | ActivityKind.Refused => true
        case ActivityKind.ToolStarted | ActivityKind.Plan | ActivityKind.Message                            => false
      val parent = if underCall then note.call.getOrElse(turnId(turn)) else turnId(turn)
      val id     = if note.kind == ActivityKind.ToolStarted then note.call.getOrElse(s"$index:$nth") else s"$index:$nth"
      ActivityEvent(id, parent, note.kind, note.call, note.name, note.status, note.text, at)
    }

  def turnId(turn: Long): String = s"turn:$turn"

  /** The journal keeps the cumulative frame, because the next suffix is computed from it. The frame on the wire is the
    * new output only. A frame that adds none is absent.
    */
  def wireUpdate(event: Event.ToolUpdated, notes: Chunk[ActivityNote]): Option[Event.ToolUpdated] =
    notes.collectFirst { case note if note.kind == ActivityKind.Output => note.text }.map { delta =>
      event.copy(call = event.call.copy(input = replaceOutput(event.call.input, delta)))
    }

  /** Newest line a session card can show. Tool output and test lines are skipped. The text is the first non-empty line,
    * clipped at 160 characters.
    */
  def line(notes: Chunk[ActivityNote]): Option[String] =
    notes.reverseIterator.collectFirst(Function.unlift(candidate))

  def step(memory: ActivityMemory, event: Event): (ActivityMemory, Chunk[ActivityNote]) =
    event match
      case Event.ToolStarted(call)                             => started(memory, call)
      case Event.ToolUpdated(call)                             => updated(memory, call)
      case Event.Assistant(text)                               => message(memory, text)
      case Event.Thought(text)                                 => message(memory, text)
      case Event.Plan(steps)                                   => plan(memory, steps)
      case Event.Refused(call, name, reason)                   => refused(memory, call, name, reason)
      case Event.SandboxDenied(call, operation, path, command) =>
        refused(memory, call, command, s"Sandbox refused $operation of $path")
      case Event.TurnFinished(_)                           => (memory, Chunk.empty)
      case Event.SteerQueued(_, _, text, _)                => noted(memory, "SteerQueued", text)
      case Event.SteerSent(_, text, _)                     => noted(memory, "SteerSent", text)
      case Event.TurnCancelled(actor, _)                   => noted(memory, "TurnCancelled", actor)
      case Event.SessionResumed(actor, _)                  => noted(memory, "SessionResumed", actor)
      case Event.SessionOpened(actor, workspace, model, _) =>
        val shown = model.fold(workspace)(name => s"$workspace $name")
        noted(memory, "SessionOpened", s"$actor $shown")
      case Event.Pushed(branch, sha)  => noted(memory, "Push", s"$branch $sha")
      case Event.Stalled(summary, _)  => noted(memory, "Stalled", summary)
      case Event.Progress(summary, _) => noted(memory, "Progress", summary)

  private def started(memory: ActivityMemory, call: ToolCall): (ActivityMemory, Chunk[ActivityNote]) =
    val name = call.name.value
    val note = ActivityNote(ActivityKind.ToolStarted, Some(call.id.value), Some(name), Some("started"), name)
    val kept = memory.calls.updated(call.id.value, ActivityMemory.call(name))
    (memory.copy(calls = kept), Chunk(note))

  private def updated(memory: ActivityMemory, call: ToolCall): (ActivityMemory, Chunk[ActivityNote]) =
    val id              = call.id.value
    val previous        = memory.calls.getOrElse(id, ActivityMemory.call(call.name.value))
    val name            = if previous.name.nonEmpty then previous.name else call.name.value
    val status          = statusOf(call.input).getOrElse(previous.status)
    val (delta, stored) = change(previous.output, textOf(call.input))
    val output          =
      if delta.isEmpty then Chunk.empty
      else Chunk(ActivityNote(ActivityKind.Output, Some(id), Some(name), Some(status), delta))
    val lines  = freshTests(previous.tests, delta)
    val tests  = lines.map(line => ActivityNote(ActivityKind.TestLine, Some(id), Some(name), Some(status), line))
    val done   = previous.finished || finishedOf(call.input)
    val finish =
      if done && !previous.finished then
        Chunk(ActivityNote(ActivityKind.ToolFinished, Some(id), Some(name), Some(status), name))
      else Chunk.empty
    val next = previous.copy(
      name = name,
      output = stored,
      status = status,
      finished = done,
      tests = previous.tests ++ lines,
    )
    (memory.copy(calls = memory.calls.updated(id, next)), output ++ tests ++ finish)

  private def refused(
      memory: ActivityMemory,
      call: String,
      name: String,
      reason: String,
  ): (ActivityMemory, Chunk[ActivityNote]) =
    val note = ActivityNote(
      ActivityKind.Refused,
      Option.when(call.nonEmpty)(call),
      Option.when(name.nonEmpty)(name),
      Some("refused"),
      reason,
    )
    (memory, Chunk(note))

  private def noted(
      memory: ActivityMemory,
      kind: String,
      text: String,
  ): (ActivityMemory, Chunk[ActivityNote]) =
    (memory, Chunk(ActivityNote(ActivityKind.Message, None, Some(kind), Some(kind), clip(text))))

  private def message(memory: ActivityMemory, text: String): (ActivityMemory, Chunk[ActivityNote]) =
    val (delta, stored) = prose(memory.message, text)
    if delta.isEmpty then (memory, Chunk.empty)
    else (memory.copy(message = stored), Chunk(ActivityNote(ActivityKind.Message, None, None, None, delta)))

  private def plan(memory: ActivityMemory, steps: Chunk[PlanStep]): (ActivityMemory, Chunk[ActivityNote]) =
    val text            = steps.map(_.text).mkString("\n")
    val (delta, stored) = prose(memory.plan, text)
    if delta.isEmpty then (memory, Chunk.empty)
    else (memory.copy(plan = stored), Chunk(ActivityNote(ActivityKind.Plan, None, None, None, delta)))

  private def candidate(note: ActivityNote): Option[String] =
    note.kind match
      case ActivityKind.Output | ActivityKind.TestLine => None
      case ActivityKind.ToolStarted | ActivityKind.ToolFinished | ActivityKind.Plan | ActivityKind.Message |
          ActivityKind.Refused =>
        val text = firstLine(note.text)
        Option.when(text.nonEmpty)(clip(text))

  private def firstLine(text: String): String =
    text.split("\n", -1).iterator.map(_.trim).find(_.nonEmpty).getOrElse("")

  private def clip(text: String): String =
    if text.length <= 160 then text else text.take(160)

  /** A longer frame that starts with the stored output contributes the suffix. An equal frame contributes nothing. */
  private def change(previous: String, current: String): (String, String) =
    if current.isEmpty || current == previous then ("", previous)
    else if previous.nonEmpty && current.startsWith(previous) then (current.substring(previous.length), current)
    else (current, current)

  /** Independent chunks append. A cumulative frame that starts with what we stored contributes the suffix. */
  private def prose(previous: String, current: String): (String, String) =
    if current.isEmpty || current == previous then ("", previous)
    else if previous.nonEmpty && current.startsWith(previous) then (current.substring(previous.length), current)
    else (current, if previous.isEmpty then current else previous + current)

  private def freshTests(seen: Set[String], delta: String): Chunk[String] =
    if delta.isEmpty then Chunk.empty
    else
      Chunk.fromArray(delta.split("\n", -1)).map(_.trim).filter { line =>
        line.nonEmpty && !seen.contains(line) && (line.contains("tests passed") || line.contains("tests failed"))
      }

  private def textOf(json: Json): String =
    json match
      case Json.Str(text) => text
      case obj: Json.Obj  =>
        direct(obj).orElse(nestedText(obj)).getOrElse("")
      case Json.Arr(values) =>
        values.foldLeft("") { (acc, value) =>
          val found = textOf(value)
          if found.nonEmpty then found else acc
        }
      case _ => ""

  private def direct(obj: Json.Obj): Option[String] =
    field(obj, "output")
      .orElse(field(obj, "stdout"))
      .orElse(field(obj, "stderr"))
      .orElse(field(obj, "output_for_prompt"))

  private def nestedText(obj: Json.Obj): Option[String] =
    obj.fields.foldLeft(Option.empty[String]) { case (acc, (_, child)) =>
      val found = textOf(child)
      if found.nonEmpty then Some(found) else acc
    }

  private def field(obj: Json.Obj, name: String): Option[String] =
    obj.fields.collectFirst { case (key, Json.Str(text)) if key == name && text.nonEmpty => text }

  private def statusOf(json: Json): Option[String] =
    json match
      case obj: Json.Obj =>
        field(obj, "status").orElse(exitStatus(obj)).orElse {
          obj.fields.foldLeft(Option.empty[String]) { case (acc, (_, child)) =>
            statusOf(child).orElse(acc)
          }
        }
      case Json.Arr(values) => values.foldLeft(Option.empty[String])((acc, value) => statusOf(value).orElse(acc))
      case _                => None

  private def exitStatus(obj: Json.Obj): Option[String] =
    obj.fields.collectFirst { case ("exit_code", Json.Num(number)) =>
      if number.compareTo(java.math.BigDecimal.ZERO) == 0 then "ok" else "failed"
    }

  private def finishedOf(json: Json): Boolean =
    json match
      case obj: Json.Obj =>
        obj.fields.exists {
          case ("exit_code", Json.Num(_))                     => true
          case ("status", Json.Str(value)) if terminal(value) => true
          case (_, child)                                     => finishedOf(child)
        }
      case Json.Arr(values) => values.exists(finishedOf)
      case _                => false

  private def replaceOutput(json: Json, delta: String): Json =
    json match
      case Json.Str(_)                        => Json.Str(delta)
      case obj: Json.Obj if outputFields(obj) =>
        Json.Obj(obj.fields.map { (key, value) =>
          value match
            case Json.Str(_) if streamField(key) => (key, Json.Str(delta))
            case _                               => (key, value)
        })
      case obj: Json.Obj =>
        Json.Obj(obj.fields.map((key, value) => (key, replaceOutput(value, delta))))
      case Json.Arr(values) => Json.Arr(values.map(value => replaceOutput(value, delta)))
      case other            => other

  private def outputFields(obj: Json.Obj): Boolean =
    obj.fields.exists((key, _) => streamField(key))

  private def streamField(name: String): Boolean =
    name match
      case "output" | "stdout" | "stderr" | "output_for_prompt" => true
      case _                                                    => false

  private def terminal(status: String): Boolean =
    status.equalsIgnoreCase("completed") ||
      status.equalsIgnoreCase("failed") ||
      status.equalsIgnoreCase("error") ||
      status.equalsIgnoreCase("ok")
end Activity
