package terret.transcript

import terret.event.Event
import terret.milestone.MilestoneSink
import terret.session.SessionId
import zio.stream.ZStream
import zio.{Chunk, Clock, Hub, Ref, Scope, Semaphore, UIO, ZIO}

import java.time.Instant

final case class Entry(index: Long, event: Event, turn: Long = 0L, at: Instant = Instant.EPOCH)

/** `cursor` is the tail of the retained log, even when no events match the request. */
final case class Page(events: Chunk[Entry], cursor: Option[Long])

/** A scoped session journal. Writers and followers are tied to this instance, even after retirement. */
final class Journal private (
    id: SessionId,
    retained: Ref[Chunk[Entry]],
    hub: Hub[Entry],
    writes: Semaphore,
    sink: MilestoneSink,
    bound: JournalBound,
):
  def append(event: Event, epoch: Long = 0L): UIO[Unit] = commit(event, epoch)(ZIO.unit)

  private[terret] def commit(event: Event, epoch: Long)(beforePublish: UIO[Unit]): UIO[Unit] =
    writes.withPermit {
      (for
        at    <- Clock.instant
        entry <- retained.modify { entries =>
          val entry = Entry(entries.lastOption.fold(0L)(_.index + 1L), event, epoch, at)
          val kept  = entries :+ entry
          (entry, kept.drop(math.max(0, kept.length - bound.limit)))
        }
        _ <- sink.appended(id, entry).ensuring(beforePublish *> hub.publish(entry).unit)
      yield ()).uninterruptible
    }

  def page(after: Option[Long]): UIO[Page] = retained.get.map(Journal.pageOf(_, after))

  /** Subscribe before taking the snapshot so concurrent appends can be deduplicated by their index. */
  def follow(after: Option[Long]): ZStream[Any, Nothing, Entry] =
    ZStream.unwrapScoped {
      for
        queue <- hub.subscribe
        page  <- writes.withPermit(this.page(after))
      yield ZStream.fromChunk(page.events) ++ ZStream.fromQueue(queue).filter { entry =>
        page.cursor.forall(_ < entry.index)
      }
    }
end Journal

object Journal:
  def make(
      id: SessionId,
      sink: MilestoneSink = MilestoneSink.discard,
      bound: JournalBound = JournalBound.default,
  ): ZIO[Scope, Nothing, Journal] =
    for
      retained <- Ref.make(Chunk.empty[Entry])
      hub      <- ZIO.acquireRelease(Hub.unbounded[Entry])(_.shutdown)
      writes   <- Semaphore.make(1)
    yield Journal(id, retained, hub, writes, sink, bound)

  private def pageOf(entries: Chunk[Entry], after: Option[Long]): Page =
    val end    = entries.lastOption.map(_.index)
    val offset = (entries.headOption, after) match
      case (Some(first), Some(index)) if index >= first.index =>
        (math.min(index - first.index, entries.length.toLong - 1L) + 1L).toInt
      case _ => 0
    Page(entries.drop(offset), end)
end Journal
