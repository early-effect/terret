package terret.transcript

import terret.event.Event
import terret.session.SessionId
import zio.test.*
import zio.{Chunk, Clock, Exit, Promise, Scope, ZIO, durationInt}

object JournalSpec extends ZIOSpecDefault:
  private val id = SessionId("session")

  def spec = suite("Journal")(
    test("a scoped follower replays and then receives each append once") {
      ZIO.scoped {
        for
          journal <- Journal.make(id)
          _       <- ZIO.foreachDiscard(0 until 5)(n => journal.append(say(n)))
          seen    <- Promise.make[Nothing, Unit]
          read    <- journal
            .follow(None)
            .tap(entry => seen.succeed(()).when(entry.index == 4L))
            .take(40)
            .runCollect
            .forkScoped
          _   <- seen.await
          _   <- ZIO.foreachDiscard(5 until 40)(n => journal.append(say(n)))
          got <- read.join
        yield assertTrue(
          got.map(_.index) == Chunk.fromIterable(0L until 40L),
          got.map(_.event) == Chunk.fromIterable((0 until 40).map(say)),
        )
      }
    },
    test("closing one follower leaves the journal and its other followers running") {
      ZIO.scoped {
        for
          journal <- Journal.make(id)
          first   <- journal.follow(None).take(2).runCollect.forkScoped
          second  <- journal.follow(None).runDrain.forkScoped
          _       <- journal.append(say(0)) *> journal.append(say(1))
          seen    <- first.join
          _       <- second.interrupt
          _       <- journal.append(say(2))
          page    <- journal.page(None)
          tail    <- journal.follow(Some(1)).take(1).runCollect
        yield assertTrue(
          seen.map(_.index) == Chunk(0L, 1L),
          page.events.map(_.event) == Chunk(say(0), say(1), say(2)),
          page.cursor.contains(2L),
          tail.map(fact) == Chunk((2L, 0L, say(2))),
        )
      }
    },
    test("retained pages and replay keep exclusive absolute cursors through eviction") {
      ZIO.scoped {
        val first = 16
        val end   = first + JournalBound.default.limit - 1
        val all   = Chunk.fromIterable(first to end).map(n => (n.toLong, 0L, say(n)))
        val last  = Some(end.toLong)
        for
          journal <- Journal.make(id)
          empty   <- journal.page(None)
          _       <- ZIO.foreachDiscard(0 to end)(n => journal.append(say(n)))
          full    <- journal.page(None)
          evicted <- journal.page(Some(first.toLong - 1L))
          start   <- journal.page(Some(first.toLong))
          suffix  <- journal.page(Some(end.toLong - 2L))
          next    <- journal.page(last)
          ahead   <- journal.page(Some(Long.MaxValue))
          replay  <- journal.follow(Some(end.toLong - 2L)).take(2).runCollect
          _       <- journal.append(say(end + 1))
          grown   <- journal.page(ahead.cursor)
        yield assertTrue(
          empty == Page(Chunk.empty, None),
          full.events.map(fact) == all,
          full.cursor == last,
          evicted == full,
          start.events.map(fact) == all.drop(1),
          suffix.events.map(fact) == all.takeRight(2),
          next == Page(Chunk.empty, last),
          ahead == next,
          replay.map(fact) == all.takeRight(2),
          grown.events.map(fact) == Chunk((end.toLong + 1L, 0L, say(end + 1))),
          grown.cursor.contains(end.toLong + 1L),
        )
      }
    },
    test("closing a journal ends its subscribers and cannot write into a replacement") {
      ZIO.scoped {
        for
          owner       <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
          old         <- owner.extend(Journal.make(id))
          replacement <- Journal.make(id)
          _           <- old.append(say(0), 4L)
          read        <- Promise.make[Nothing, Unit]
          follower    <- old.follow(None).tap(_ => read.succeed(())).runCollect.forkScoped
          _           <- read.await
          _           <- owner.close(Exit.unit)
          oldEvents   <- follower.await
          _           <- replacement.append(say(1), 5L)
          page        <- replacement.page(None)
        yield assertTrue(oldEvents.isSuccess, page.events.map(fact) == Chunk((0L, 5L, say(1))))
      }
    },
    test("an entry records the exact turn and append time") {
      ZIO.scoped {
        for
          journal <- Journal.make(id)
          before  <- Clock.instant
          _       <- journal.append(say(0), 4L)
          after   <- Clock.instant
          page    <- journal.page(None)
        yield assertTrue(
          page.events.exists(entry =>
            entry.index == 0L && entry.turn == 4L &&
              !entry.at.isBefore(before) && !entry.at.isAfter(after)
          )
        )
      }
    },
  ) @@ TestAspect.timeout(10.seconds)

  private def fact(entry: Entry): (Long, Long, Event) = (entry.index, entry.turn, entry.event)
  private def say(n: Int): Event                      = Event.Assistant(n.toString)
end JournalSpec
