package terret.grok

import terret.event.Event
import zio.{Clock, Ref, UIO, ZIO}

/** Helpers of one session. `cancel` records each one still running as cancelled. */
private[grok] final class Helpers private (running: Ref[Map[String, Helpers.Live]]):
  def adopt(callId: String, seat: Confinement, note: Event => UIO[Unit]): UIO[Unit] =
    running.update { current =>
      if current.contains(callId) then current else current.updated(callId, Helpers.Live(seat, note))
    }

  def seat(callId: String): UIO[Option[Confinement]] =
    running.get.map(_.get(callId).map(_.seat))

  def clear: UIO[Unit] = running.set(Map.empty)

  def cancel: UIO[Unit] =
    running.modify(rows => (rows, Map.empty)).flatMap { rows =>
      ZIO.foreachDiscard(rows) { (callId, live) =>
        Clock.instant.flatMap(at => live.note(Event.Progress(s"helper $callId cancelled", at)))
      }
    }
end Helpers

private[grok] object Helpers:
  final case class Live(seat: Confinement, note: Event => UIO[Unit])

  def make: UIO[Helpers] =
    Ref.make(Map.empty[String, Live]).map(Helpers(_))
end Helpers
