package terret

import terret.config.CommandBudget
import terret.event.{CallId, Event, ToolCall, ToolName}
import terret.milestone.{MilestoneKind, Milestones, Notice}
import zio.json.ast.Json
import zio.stream.ZStream
import zio.test.{TestClock, *}
import zio.{Chunk, durationInt, Ref, ZIO}

import java.time.Instant

object TurnStallSpec extends ZIOSpecDefault:
  def spec = suite("TurnStall")(
    test("silence for the stall window emits one stalled event") {
      val quiet = CommandBudget.stallDefault
      for
        fiber <- TurnStall.attach(ZStream.never, quiet).take(1).runCollect.fork
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(quiet)
        rows  <- fiber.join
      yield assertTrue(
        rows.length == 1,
        rows.headOption.contains(Event.Stalled(TurnStall.summary(quiet), quietFromEpoch(quiet))),
      )
    },
    test("output moves the quiet deadline") {
      val quiet  = 10.minutes
      val events =
        ZStream.fromZIO(ZIO.sleep(1.minute) *> ZIO.succeed(Event.Assistant("hi"))) ++ ZStream.never
      for
        fiber <- TurnStall.attach(events, quiet).take(2).runCollect.fork
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.length >= 2)
        _     <- TestClock.adjust(1.minute)
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(8.minutes)
        early <- fiber.poll
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(1.minute)
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(1.minute)
        rows  <- fiber.join
      yield assertTrue(
        early.isEmpty,
        rows.length == 2,
        rows.headOption.contains(Event.Assistant("hi")),
        rows.lastOption match
          case Some(Event.Stalled(text, _)) => text == TurnStall.summary(quiet)
          case _                            => false,
      )
    },
    test("a live terminal command does not stall") {
      val quiet   = 10.minutes
      val started = Event.ToolStarted(command("c1", "Execute `./histos test`"))
      val events  = ZStream.succeed(started) ++ ZStream.never
      for
        fiber <- TurnStall.attach(events, quiet).take(2).runCollect.fork
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(quiet)
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(quiet)
        early <- fiber.poll
        _     <- fiber.interrupt
      yield assertTrue(early.isEmpty)
    },
    test("a finished terminal command stalls once the output goes quiet") {
      val quiet    = 10.minutes
      val started  = Event.ToolStarted(command("c1", "run_terminal_command"))
      val finished = Event.ToolUpdated(
        ToolCall(
          CallId("c1"),
          ToolName("run_terminal_command"),
          Json.Obj("status" -> Json.Str("completed"), "output" -> Json.Str("hi")),
        )
      )
      val events = ZStream.succeed(started) ++ ZStream.succeed(finished) ++ ZStream.never
      for
        fiber <- TurnStall.attach(events, quiet).take(3).runCollect.fork
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(quiet)
        rows  <- fiber.join
      yield assertTrue(
        rows.length == 3,
        rows.headOption.contains(started),
        rows.lift(1).contains(finished),
        rows.lastOption match
          case Some(Event.Stalled(text, _)) => text == TurnStall.summary(quiet)
          case _                            => false,
      )
    },
    test("a stall does not repeat until output moves the deadline") {
      val quiet = 10.minutes
      for
        seen  <- Ref.make(Chunk.empty[Event])
        fiber <- TurnStall.attach(ZStream.never, quiet).tap(event => seen.update(_ :+ event)).take(3).runCollect.fork
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(quiet)
        _     <- (ZIO.yieldNow *> seen.get).repeatUntil(_.nonEmpty)
        _     <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
        _     <- TestClock.adjust(quiet)
        _     <- TestClock.adjust(quiet)
        got   <- seen.get
        _     <- fiber.interrupt
      yield assertTrue(
        got.length == 1,
        got.headOption match
          case Some(Event.Stalled(text, _)) => text == TurnStall.summary(quiet)
          case _                            => false,
      )
    },
    test("a stall is a milestone keyed by its time") {
      val summary = "turn output has not changed for 10 minutes"
      assertTrue(
        Milestones.classify(Event.Stalled(summary, Instant.EPOCH)) ==
          Chunk(Notice(MilestoneKind.Stalled, summary, "stalled:0"))
      )
    },
  )

  private def quietFromEpoch(quiet: zio.Duration): Instant =
    Instant.EPOCH.plusMillis(quiet.toMillis)

  private inline def command(inline id: String, inline name: String): ToolCall =
    ToolCall(CallId(id), ToolName(name), Json.Obj("command" -> Json.Str("./histos test")))
end TurnStallSpec
