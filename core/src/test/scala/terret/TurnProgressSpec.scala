package terret

import terret.config.CommandBudget
import terret.event.{CallId, Event, ToolCall, ToolName}
import terret.milestone.{MilestoneKind, Milestones, Notice}
import zio.json.ast.Json
import zio.stream.ZStream
import zio.test.{TestClock, *}
import zio.{durationInt, Chunk, ZIO}

import java.time.Instant

object TurnProgressSpec extends ZIOSpecDefault:
  private val interval = CommandBudget.progressDefault

  def spec = suite("TurnProgress")(
    test("a progress summary names the call and not the file") {
      val read = started(
        ToolName("read_file"),
        "path"    -> "NOTES.md",
        "content" -> "secret file body",
      )
      val ran = started(
        ToolName("run_terminal_command"),
        "command" -> "echo ghp_abcdefghijklmnopqrstuvwxyz",
        "output"  -> "secret file body",
      )
      val longCommand =
        "./histos test grok --only terret.grok.PermissionChoiceSpec " + ("a" * 80)
      val long = started(
        ToolName("run_terminal_command"),
        "command" -> longCommand,
      )
      assertTrue(
        TurnProgress.phrase(read.call) == "reading NOTES.md",
        !TurnProgress.phrase(read.call).contains("secret"),
        TurnProgress.phrase(ran.call) == "ran echo [redacted]",
        !TurnProgress.phrase(ran.call).contains("ghp_"),
        !TurnProgress.phrase(ran.call).contains("secret file body"),
        TurnProgress.phrase(long.call) == "ran ./histos test",
        !TurnProgress.phrase(long.call).contains("--only"),
        !TurnProgress.phrase(long.call).contains("PermissionChoiceSpec"),
      )
    },
    test("progress waits out the interval, then one summary covers the window") {
      val read = started(ToolName("read_file"), "path" -> "NOTES.md", "content" -> "secret file body")
      val ran  = started(ToolName("run_terminal_command"), "command" -> "./histos test", "output" -> "secret file body")
      val events = ZStream.succeed(read) ++ ZStream.succeed(ran) ++ ZStream.never
      for
        fiber <- TurnProgress.attach(events, interval).take(3).runCollect.fork
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(4.minutes)
        early <- fiber.poll
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(1.minute)
        rows  <- fiber.join
      yield assertTrue(
        early.isEmpty,
        rows.length == 3,
        rows.headOption.contains(read),
        rows.lift(1).contains(ran),
        rows.lastOption match
          case Some(Event.Progress(text, at)) =>
            text == "reading NOTES.md, ran ./histos test" &&
            !text.contains("secret") &&
            at == Instant.EPOCH.plusMillis(interval.toMillis)
          case _ => false,
      )
    },
    test("a quiet window emits nothing, and the next active window emits again") {
      val ran    = started(ToolName("run_terminal_command"), "command" -> "./histos test")
      val events = ZStream.fromZIO(ZIO.sleep(6.minutes) *> ZIO.succeed(ran)) ++ ZStream.never
      for
        fiber <- TurnProgress.attach(events, interval).take(2).runCollect.fork
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(interval)
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(1.minute)
        early <- fiber.poll
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(4.minutes)
        rows  <- fiber.join
      yield assertTrue(
        early.isEmpty,
        rows.length == 2,
        rows.headOption.contains(ran),
        rows.lastOption match
          case Some(Event.Progress(text, _)) => text == "ran ./histos test"
          case _                             => false,
      )
    },
    test("a later window names the new call and not the earlier one") {
      val read = started(ToolName("read_file"), "path" -> "NOTES.md")
      val ran  = started(
        ToolName("run_terminal_command"),
        "command" -> "./histos test grok --only terret.grok.PermissionChoiceSpec",
      )
      val events =
        ZStream.succeed(read) ++
          ZStream.fromZIO(
            ZIO.sleep(zio.Duration.fromMillis(interval.toMillis + 1.minute.toMillis)) *> ZIO.succeed(ran)
          ) ++
          ZStream.never
      for
        fiber <- TurnProgress.attach(events, interval).take(4).runCollect.fork
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(interval)
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(1.minute)
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(4.minutes)
        rows  <- fiber.join
      yield assertTrue(
        rows.length == 4,
        rows.headOption.contains(read),
        rows.lift(1) match
          case Some(Event.Progress(text, _)) => text == "reading NOTES.md"
          case _                             => false,
        rows.lift(2).contains(ran),
        rows.lastOption match
          case Some(Event.Progress(text, _)) =>
            text == "ran ./histos test" && !text.contains("NOTES") && !text.contains("--only")
          case _ => false,
      )
    },
    test("progress is a milestone keyed by its time") {
      val summary = "reading NOTES.md, ran ./histos test"
      assertTrue(
        Milestones.classify(Event.Progress(summary, Instant.EPOCH)) ==
          Chunk(Notice(MilestoneKind.Progress, summary, "progress:0"))
      )
    },
  )

  private def started(name: ToolName, fields: (String, String)*): Event.ToolStarted =
    val json = Json.Obj(fields.map((key, value) => key -> Json.Str(value))*)
    Event.ToolStarted(ToolCall(CallId("c1"), name, json))
end TurnProgressSpec
