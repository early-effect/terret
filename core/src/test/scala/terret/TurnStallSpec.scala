package terret

import terret.config.CommandBudget
import terret.event.Event
import terret.milestone.{MilestoneKind, Milestones, Notice}
import zio.stream.ZStream
import zio.test.{TestClock, *}
import zio.{Chunk, durationInt, ZIO}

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
end TurnStallSpec
