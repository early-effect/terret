package terret

import terret.config.TerretConfig
import terret.model.ModelCatalog
import terret.error.TerretError
import terret.event.{CallId, Event, ToolCall, ToolName, TurnOutcome}
import terret.harness.*
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.permission.{Ceiling, Permission, PermissionPolicy, SessionTools, ToolGrant}
import terret.prompt.Prompt
import terret.session.{
  CheckpointReceipt,
  RetireAfter,
  Session,
  SessionClosure,
  SessionId,
  SessionIndex,
  SessionIndexError,
  SessionRow,
  SessionState,
  TurnRef,
}
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.stream.ZStream
import zio.test.*
import zio.{Chunk, Exit, IO, Promise, Ref, Scope, UIO, ZIO, ZLayer}
import zio.durationInt

import java.nio.file.{Files, Path}

object TerretSpec extends ZIOSpecDefault:
  private val readCall = ToolCall(CallId("c1"), ToolName("read"), Json.Str("body"))

  private val idleConfig =
    TerretConfig.closed.copy(retireAfter = RetireAfter.After(2.minutes))

  def spec = suite("Terret")(
    test("run records the turn, export matches, and resume does not prompt again") {
      ZIO.scoped {
        for
          calls                     <- Ref.make(0)
          (memory, terret, session) <- opened(counting(calls))
          streamed                  <- terret.run(session.id, Prompt("hello")).runCollect
          exported                  <- terret.transcript(session.id)
          replayed                  <- terret.resume(session.id).runCollect
          seen                      <- calls.get
          cancelled                 <- memory.cancelled
          held                      <- terret.list
        yield assertTrue(
          held.map(_.id) == Chunk(session.id),
          streamed == Chunk(
            Event.Assistant("hello"),
            Event.ToolStarted(readCall),
            Event.TurnFinished(TurnOutcome.Completed),
          ),
          exported.events == streamed,
          replayed == streamed,
          seen == 1,
          cancelled.isEmpty,
        )
      }
    },
    test("generated and provider progress are each retained once during a detached turn") {
      ZIO.scoped {
        for
          entered <- Promise.make[Nothing, Unit]
          release <- Promise.make[Nothing, Unit]
          instant <- zio.Clock.instant
          provider = Event.Progress("provider", instant)
          script   = Script { (_, _) =>
            ZStream(Event.ToolStarted(readCall), provider) ++
              ZStream.fromZIO(entered.succeed(()) *> release.await).drain ++
              ZStream(Event.TurnFinished(TurnOutcome.Completed))
          }
          memory  <- InMemory.make(script)
          terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity, stall = 2.seconds, progress = 1.second)
          root    <- workspace("/work")
          session <- terret.open(root)
          _       <- terret.start(session.id, Prompt("park"))
          _       <- entered.await
          _       <- TestClock.adjust(2.seconds)
          page    <- terret.page(session.id, None)
          _       <- release.succeed(())
          _       <- awaitEnded(terret, session.id)
          events = page.events.map(_.event)
        yield assertTrue(
          events.count(_ == provider) == 1,
          events.count(_.isInstanceOf[Event.Stalled]) == 1,
          events.count(_.isInstanceOf[Event.Progress]) == 2,
        )
      }
    } @@ TestAspect.timeout(5.seconds),
    test("a second run while the first is open is busy") {
      ZIO.scoped {
        for
          entered              <- Promise.make[Nothing, Unit]
          release              <- Promise.make[Nothing, Unit]
          (_, terret, session) <- opened(holding(entered, release))
          decision             <- ZIO.scoped {
            terret.run(session.id, Prompt("stay")).runDrain.forkScoped.flatMap { fiber =>
              entered.await *>
                terret.run(session.id, Prompt("no")).runDrain.flip.flatMap { error =>
                  release.succeed(()) *> fiber.join.as(error)
                }
            }
          }
        yield assertTrue(decision == TerretError.Busy(session.id))
      }
    },
    test("interrupting a run cancels the harness") {
      ZIO.scoped {
        for
          entered                   <- Promise.make[Nothing, Unit]
          release                   <- Promise.make[Nothing, Unit]
          (memory, terret, session) <- opened(holding(entered, release))
          _                         <- ZIO.scoped {
            terret.run(session.id, Prompt("stay")).runDrain.forkScoped.flatMap { fiber =>
              entered.await *> fiber.interrupt
            }
          }
          cancelled <- memory.cancelled
        yield assertTrue(cancelled.contains(session.id))
      }
    },
    test("a second start while the first is open is busy") {
      ZIO.scoped {
        for
          entered              <- Promise.make[Nothing, Unit]
          release              <- Promise.make[Nothing, Unit]
          (_, terret, session) <- opened(holding(entered, release))
          _                    <- terret.start(session.id, Prompt("stay"))
          _                    <- entered.await
          busy                 <- terret.start(session.id, Prompt("no")).flip
          _                    <- release.succeed(())
        yield assertTrue(busy == TerretError.Busy(session.id))
      }
    },
    test("interrupting the caller of start does not cancel the harness") {
      ZIO.scoped {
        for
          entered                   <- Promise.make[Nothing, Unit]
          release                   <- Promise.make[Nothing, Unit]
          (memory, terret, session) <- opened(holding(entered, release))
          _                         <- terret.start(session.id, Prompt("stay")).fork.flatMap { fiber =>
            entered.await *> fiber.interrupt
          }
          mid   <- memory.cancelled
          _     <- release.succeed(())
          ended <- terret
            .status(session.id)
            .repeatUntil(_.state == SessionState.Settled(TurnOutcome.Completed))
          log <- terret.transcript(session.id)
        yield assertTrue(
          mid.isEmpty,
          ended.state == SessionState.Settled(TurnOutcome.Completed),
          log.events == Chunk(Event.TurnFinished(TurnOutcome.Completed)),
        )
      }
    },
    test("closing Terret's scope cancels a started turn") {
      for
        entered <- Promise.make[Nothing, Unit]
        release <- Promise.make[Nothing, Unit]
        memory  <- InMemory.make(holding(entered, release))
        id      <- ZIO.scoped {
          for
            terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
            root    <- workspace("/work")
            session <- terret.open(root)
            _       <- terret.start(session.id, Prompt("stay"))
            _       <- entered.await
          yield session.id
        }
        cancelled <- memory.cancelled
      yield assertTrue(cancelled.contains(id))
    },
    test("a hook rewrites the prompt and sees each event") {
      ZIO.scoped {
        for
          seen     <- Ref.make[Option[Prompt]](None)
          recorded <- Ref.make[Chunk[Event]](Chunk.empty)
          hooks = Hooks(
            (_, prompt) => ZIO.succeed(Prompt(prompt.text.toUpperCase)),
            (_, event) => recorded.update(_ :+ event),
          )
          script = Script { (_, prompt) =>
            ZStream.fromZIO(seen.set(Some(prompt))).drain ++
              ZStream(Event.Assistant(prompt.text), Event.TurnFinished(TurnOutcome.Completed))
          }
          (_, terret, session) <- opened(script, hooks = hooks)
          _                    <- terret.run(session.id, Prompt("hello")).runDrain
          prompt               <- seen.get
          events               <- recorded.get
        yield assertTrue(
          prompt.contains(Prompt("HELLO")),
          events == Chunk(Event.Assistant("HELLO"), Event.TurnFinished(TurnOutcome.Completed)),
        )
      }
    },
    test("a rejected hook does not cancel, and a later run still starts") {
      ZIO.scoped {
        for
          root   <- workspace("/work")
          memory <- InMemory.make(Script.echo)
          once   <- Ref.make(false)
          hooks = Hooks(
            (_, prompt) =>
              once
                .modify {
                  case false => (Left(TerretError.UnknownSession(SessionId("hook"))), true)
                  case true  => (Right(prompt), true)
                }
                .flatMap(ZIO.fromEither),
            (_, _) => ZIO.unit,
          )
          terret    <- Terret.make(memory, TerretConfig.closed, hooks)
          session   <- terret.open(root)
          rejected  <- terret.run(session.id, Prompt("no")).runDrain.flip
          cancelled <- memory.cancelled
          streamed  <- terret.run(session.id, Prompt("yes")).runCollect
        yield assertTrue(
          rejected == TerretError.UnknownSession(SessionId("hook")),
          cancelled.isEmpty,
          streamed == Chunk(Event.Assistant("yes"), Event.TurnFinished(TurnOutcome.Completed)),
        )
      }
    },
    test("a harness failure ends the turn, and a later start still runs") {
      ZIO.scoped {
        for
          once <- Ref.make(false)
          script = Script { (_, prompt) =>
            ZStream.unwrap(
              once.modify {
                case false => (ZStream.fail(HarnessFailure.Exited(7)), true)
                case true  =>
                  (ZStream(Event.Assistant(prompt.text), Event.TurnFinished(TurnOutcome.Completed)), true)
              }
            )
          }
          (memory, terret, session) <- opened(script)
          _                         <- terret.start(session.id, Prompt("no"))
          ended                     <- terret
            .status(session.id)
            .repeatUntil(_.state == SessionState.Settled(TurnOutcome.Failed(HarnessFailure.Exited(7))))
          cancelled <- memory.cancelled
          _         <- terret.start(session.id, Prompt("yes"))
          done      <- terret
            .status(session.id)
            .repeatUntil(_.state == SessionState.Settled(TurnOutcome.Completed))
          log <- terret.transcript(session.id)
        yield assertTrue(
          ended.state == SessionState.Settled(TurnOutcome.Failed(HarnessFailure.Exited(7))),
          cancelled.isEmpty,
          done.state == SessionState.Settled(TurnOutcome.Completed),
          log.events == Chunk(
            Event.TurnFinished(TurnOutcome.Failed(HarnessFailure.Exited(7))),
            Event.Assistant("yes"),
            Event.TurnFinished(TurnOutcome.Completed),
          ),
        )
      }
    },
    test("a rejected hook on start does not cancel, and a later start still runs") {
      ZIO.scoped {
        for
          root   <- workspace("/work")
          memory <- InMemory.make(Script.echo)
          once   <- Ref.make(false)
          hooks = Hooks(
            (_, prompt) =>
              once
                .modify {
                  case false => (Left(TerretError.UnknownSession(SessionId("hook"))), true)
                  case true  => (Right(prompt), true)
                }
                .flatMap(ZIO.fromEither),
            (_, _) => ZIO.unit,
          )
          terret    <- Terret.make(memory, TerretConfig.closed, hooks)
          session   <- terret.open(root)
          rejected  <- terret.start(session.id, Prompt("no")).flip
          after     <- terret.status(session.id)
          cancelled <- memory.cancelled
          _         <- terret.start(session.id, Prompt("yes"))
          ended     <- terret.status(session.id).repeatUntil(_.state == SessionState.Settled(TurnOutcome.Completed))
          log       <- terret.transcript(session.id)
        yield assertTrue(
          rejected == TerretError.UnknownSession(SessionId("hook")),
          after.state == SessionState.Open,
          cancelled.isEmpty,
          ended.state == SessionState.Settled(TurnOutcome.Completed),
          log.events == Chunk(Event.Assistant("yes"), Event.TurnFinished(TurnOutcome.Completed)),
        )
      }
    },
    test("a defect preparing start releases the reservation") {
      ZIO.scoped {
        for
          next <- Ref.make(true)
          hooks = Hooks(
            (_, prompt) =>
              next.getAndSet(false).flatMap {
                case true  => ZIO.die(new IllegalStateException("prepare fixture"))
                case false => ZIO.succeed(prompt)
              },
            (_, _) => ZIO.unit,
          )
          (_, terret, session) <- opened(Script.echo, hooks = hooks)
          failed               <- terret.start(session.id, Prompt("defect")).exit
          after                <- terret.status(session.id)
          events               <- terret.run(session.id, Prompt("next")).runCollect.either
        yield assertTrue(
          failed.causeOption.exists(_.defects.nonEmpty),
          after.state == SessionState.Open,
          events == Right(Chunk(Event.Assistant("next"), Event.TurnFinished(TurnOutcome.Completed))),
        )
      }
    },
    test("cancel during preparation prevents the old prompt from reaching the adapter") {
      ZIO.scoped {
        for
          preparing <- Promise.make[Nothing, Unit]
          release   <- Promise.make[Nothing, Unit]
          sent      <- Ref.make(Chunk.empty[Prompt])
          hooks  = Hooks((_, prompt) => (preparing.succeed(()) *> release.await).as(prompt), (_, _) => ZIO.unit)
          script = Script { (id, prompt) =>
            ZStream.fromZIO(sent.update(_ :+ prompt)).drain ++ Script.echo.onPrompt(id, prompt)
          }
          (_, terret, session) <- opened(script, hooks = hooks)
          starting             <- terret.start(session.id, Prompt("stale")).forkScoped
          _                    <- ZIO.addFinalizer(release.succeed(()))
          _                    <- preparing.await
          _                    <- terret.cancel(session.id)
          _                    <- release.succeed(())
          _                    <- starting.await
          _                    <- TestClock.adjust(0.seconds)
          _                    <- terret.run(session.id, Prompt("next")).runDrain
          prompts              <- sent.get
        yield assertTrue(prompts == Chunk(Prompt("next")))
      }
    },
    test("cancel stops the open turn") {
      ZIO.scoped {
        for
          entered                   <- Promise.make[Nothing, Unit]
          release                   <- Promise.make[Nothing, Unit]
          (memory, terret, session) <- opened(holding(entered, release))
          _                         <- ZIO.scoped {
            terret.run(session.id, Prompt("stay")).runDrain.forkScoped.flatMap { fiber =>
              entered.await *> terret.cancel(session.id) *> fiber.await
            }
          }
          cancelled <- memory.cancelled
        yield assertTrue(cancelled.contains(session.id))
      }
    },
    test("open under the closed policy drops every permission except read") {
      ZIO.scoped {
        for
          (memory, _, session) <- opened(Script.echo)
          applied              <- memory.applied(session.id)
        yield assertTrue(
          session.effective.allow == Set(Permission.ReadWorkspace),
          session.dropped == Set(
            Permission.WriteWorkspace,
            Permission.RunCommands,
            Permission.Network,
            Permission.SpawnSubagents,
            Permission.GitHubRead,
            Permission.GitHubWrite,
          ),
          session.state == SessionState.Open,
          applied.ceiling == Ceiling.closed,
          applied.policy == PermissionPolicy.Closed,
        )
      }
    },
    test("open rejects a workspace outside the configured root") {
      ZIO.scoped {
        for
          root     <- workspace("/tmp/terret-root")
          outside  <- workspace("/tmp/other")
          memory   <- InMemory.make(Script.echo)
          terret   <- Terret.make(memory, TerretConfig(PermissionPolicy.Closed, Some(root)), Hooks.identity)
          rejected <- terret.open(outside).flip
        yield assertTrue(rejected == TerretError.WorkspaceDenied(outside, root))
      }
    },
    test("an unknown session fails before the harness") {
      ZIO.scoped {
        for
          memory <- InMemory.make(Script.echo)
          terret <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
          missing = SessionId("missing")
          rejected  <- terret.transcript(missing).flip
          cancelled <- memory.cancelled
        yield assertTrue(rejected == TerretError.UnknownSession(missing), cancelled.isEmpty)
      }
    },
    test("cancel flushes an open text run onto an attached follow") {
      ZIO.scoped {
        for
          entered                   <- Promise.make[Nothing, Unit]
          release                   <- Promise.make[Nothing, Unit]
          (memory, terret, session) <- opened(held(entered, release))
          followed                  <- terret.follow(session.id, None).take(2).runCollect.fork
          _                         <- terret.start(session.id, Prompt("held"))
          _                         <- entered.await
          _                         <- terret.cancel(session.id)
          got                       <- followed.join
          page                      <- terret.page(session.id, None)
          cancelled                 <- memory.cancelled
        yield assertTrue(
          got.map(entry => (entry.index, entry.turn, entry.event)) == Chunk(
            (0L, 1L, Event.Assistant("held")),
            (1L, 1L, Event.TurnFinished(TurnOutcome.Cancelled)),
          ),
          page.events == got,
          page.cursor.contains(1L),
          cancelled.contains(session.id),
        )
      }
    } @@ TestAspect.timeout(10.seconds) @@ TestAspect.withLiveClock,
    test("closing a follow does not cancel the turn") {
      ZIO.scoped {
        for
          entered                   <- Promise.make[Nothing, Unit]
          release                   <- Promise.make[Nothing, Unit]
          (memory, terret, session) <- opened(holding(entered, release))
          _                         <- terret.start(session.id, Prompt("stay"))
          _                         <- entered.await
          _                         <- ZIO.scoped(terret.follow(session.id, None).runDrain.forkScoped)
          mid                       <- memory.cancelled
          _                         <- release.succeed(())
          ended                     <- awaitEnded(terret, session.id)
          cancelled                 <- memory.cancelled
          log                       <- terret.transcript(session.id)
        yield assertTrue(
          mid.isEmpty,
          ended.state == SessionState.Settled(TurnOutcome.Completed),
          cancelled.isEmpty,
          log.events == Chunk(Event.TurnFinished(TurnOutcome.Completed)),
        )
      }
    } @@ TestAspect.timeout(10.seconds) @@ TestAspect.withLiveClock,
    test("shutdown cancels a started turn and closes the harness") {
      ZIO.scoped {
        for
          entered                   <- Promise.make[Nothing, Unit]
          release                   <- Promise.make[Nothing, Unit]
          (memory, terret, session) <- opened(holding(entered, release))
          _                         <- terret.start(session.id, Prompt("stay"))
          _                         <- entered.await
          _                         <- terret.shutdown
          cancelled                 <- memory.cancelled
          status                    <- terret.status(session.id)
        yield assertTrue(
          cancelled.contains(session.id),
          status.state == SessionState.Settled(TurnOutcome.Cancelled),
        )
      }
    },
    test("the layer opens a session under the closed policy") {
      def program =
        for
          root    <- workspace("/work")
          terret  <- ZIO.service[Terret]
          session <- terret.open(root)
        yield assertTrue(session.effective == Ceiling.closed, session.state == SessionState.Open)
      program.provide(
        Terret.layer,
        InMemory.layer(Script.echo),
        ZLayer.succeed(TerretConfig.closed),
        Hooks.layer,
        ModelCatalog.emptyLayer,
      )
    },
    test("a restart runs the stored session, and resume reopens that id") {
      val tools = SessionTools.Chosen(Chunk(ToolGrant("histos", Some(Set("version")))))
      ZIO.scoped {
        for
          dir       <- scratch
          index     <- SessionIndex.file(dir.resolve(SessionIndex.FileName))
          memory    <- InMemory.make(Script.echo)
          terret    <- Terret.make(memory, TerretConfig.closed, Hooks.identity, index = index)
          root      <- workspace("/work")
          session   <- terret.open(root, Ceiling.all, tools = tools)
          stored    <- index.get(session.id)
          blank     <- terret.open(root, resume = Some(" ")).either
          unknown   <- terret.open(root, resume = Some("not-in-the-index")).either
          again     <- InMemory.make(Script.echo)
          restarted <- Terret.make(again, TerretConfig.closed, Hooks.identity, index = index)
          ran       <- restarted.start(session.id, Prompt("continue"))
          seen      <- again.applied(session.id)
          reopened  <- restarted.open(root, resume = Some(session.id.value))
          missing   <- restarted.start(SessionId("missing"), Prompt("no")).either
          other     <- workspace("/other")
          moved     <- InMemory.make(Script.echo)
          confined  <- Terret.make(
            moved,
            TerretConfig(PermissionPolicy.Closed, Some(other)),
            Hooks.identity,
            index = index,
          )
          denied <- confined.start(session.id, Prompt("no")).either
        yield assertTrue(
          stored.exists(row =>
            row.session == session.id && row.workspace == root && row.allow == Ceiling.closed && row.tools == tools
          ),
          blank == Left(TerretError.BadResume),
          unknown == Left(TerretError.BadResume),
          ran.id == session.id,
          seen.workspace == root,
          seen.ceiling == Ceiling.closed,
          seen.tools == tools,
          reopened.id == session.id,
          missing == Left(TerretError.UnknownSession(SessionId("missing"))),
          denied == Left(TerretError.WorkspaceDenied(root, other)),
        )
      }
    },
    test("discard removes a settled session and refuses a running turn") {
      ZIO.scoped {
        for
          dir       <- scratch
          index     <- SessionIndex.file(dir.resolve(SessionIndex.FileName))
          entered   <- Promise.make[Nothing, Unit]
          release   <- Promise.make[Nothing, Unit]
          memory    <- InMemory.make(holding(entered, release))
          terret    <- Terret.make(memory, TerretConfig.closed, Hooks.identity, index = index)
          root      <- workspace("/work")
          running   <- terret.open(root)
          _         <- terret.start(running.id, Prompt("stay"))
          _         <- entered.await
          busy      <- terret.discard(running.id).either
          during    <- terret.list
          _         <- release.succeed(())
          _         <- terret.status(running.id).repeatUntil(_.state == SessionState.Settled(TurnOutcome.Completed))
          _         <- terret.discard(running.id)
          gone      <- index.get(running.id)
          listed    <- terret.list
          again     <- InMemory.make(Script.echo)
          restarted <- Terret.make(again, TerretConfig.closed, Hooks.identity, index = index)
          refused   <- restarted.open(root, resume = Some(running.id.value)).either
        yield assertTrue(
          busy == Left(TerretError.Busy(running.id)),
          during.exists(_.id == running.id),
          gone.isEmpty,
          listed.isEmpty,
          refused == Left(TerretError.BadResume),
        )
      }
    },
    test("close stays closed across restart and releases the continuation once") {
      ZIO.scoped {
        for
          dir      <- scratch
          root     <- workspace("/work")
          opens    <- Ref.make(Chunk.empty[SessionId])
          attaches <- Ref.make(Chunk.empty[SessionId])
          releases <- Ref.make(Chunk.empty[SavedContinuation])
          path    = dir.resolve(SessionIndex.FileName)
          adapter = Learned(HarnessKey("learned"), opens, attaches, releases = releases)
          id <- ZIO.scoped {
            for
              index   <- SessionIndex.file(path)
              terret  <- Terret.make(adapter, TerretConfig.closed, Hooks.identity, index = index)
              session <- terret.open(root)
              _       <- terret.run(session.id, Prompt("learn")).runDrain
              _       <- terret.close(session.id)
            yield session.id
          }
          index   <- SessionIndex.file(path)
          row     <- index.get(id)
          resumed <- ZIO.scoped {
            for
              terret  <- Terret.make(adapter, TerretConfig.closed, Hooks.identity, index = index)
              status  <- terret.status(id)
              refused <- terret.open(root, resume = Some(id.value)).either
              ran     <- terret.run(id, Prompt("again")).runCollect.either
            yield (status, refused, ran)
          }
          (status, refused, ran) = resumed
          seen     <- releases.get
          attached <- attaches.get
        yield assertTrue(
          row.flatMap(_.closure).contains(SessionClosure.Shutdown),
          status.closure.contains(SessionClosure.Shutdown),
          refused == Left(TerretError.SessionClosed(id, SessionClosure.Shutdown)),
          ran == Left(TerretError.SessionClosed(id, SessionClosure.Shutdown)),
          attached.isEmpty,
          seen.nonEmpty,
        )
      }
    },
    test("a late provider checkpoint continues after restart without exposing its provider id") {
      ZIO.scoped {
        for
          dir      <- scratch
          root     <- workspace("/work")
          opens    <- Ref.make(Chunk.empty[SessionId])
          attaches <- Ref.make(Chunk.empty[SessionId])
          path = dir.resolve(SessionIndex.FileName)
          releases <- Ref.make(Chunk.empty[SavedContinuation])
          adapter = Learned(HarnessKey("learned"), opens, attaches, releases = releases)
          original <- ZIO.scoped {
            for
              index   <- SessionIndex.file(path)
              terret  <- Terret.make(adapter, TerretConfig.closed, Hooks.identity, index = index)
              session <- terret.open(root)
              events  <- terret.run(session.id, Prompt("learn")).runCollect
            yield (session.id, events)
          }
          (id, events) = original
          index <- SessionIndex.file(path)
          other <- Terret.make(
            adapter.copy(key = HarnessKey("other")),
            TerretConfig.closed,
            Hooks.identity,
            index = index,
          )
          mismatch <- other.start(id, Prompt("no")).either
          resumed  <- ZIO.scoped {
            for
              terret    <- Terret.make(adapter, TerretConfig.closed, Hooks.identity, index = index)
              status    <- terret.status(id)
              page      <- terret.page(id, None)
              before    <- attaches.get
              continued <- terret.run(id, Prompt("continue")).runCollect
            yield (status, page, before, continued)
          }
          (status, page, before, continued) = resumed
          opened   <- opens.get
          attached <- attaches.get
        yield assertTrue(
          events == Chunk(Event.Assistant("first"), Event.TurnFinished(TurnOutcome.Completed)),
          id.value != Learned.PrivateId,
          mismatch == Left(TerretError.BadResume),
          status.id == id,
          page.events.isEmpty,
          before.isEmpty,
          continued == Chunk(Event.Assistant("continued"), Event.TurnFinished(TurnOutcome.Completed)),
          opened == Chunk(id),
          attached == Chunk(id),
        )
      }
    },
    test("a successor stays busy until the previous turn scope has closed") {
      ZIO.scoped {
        for
          closing  <- Promise.make[Nothing, Unit]
          release  <- Promise.make[Nothing, Unit]
          opened   <- Ref.make(Chunk.empty[SessionId])
          attached <- Ref.make(Chunk.empty[SessionId])
          root     <- workspace("/work")
          recorded <- Ref.make(Chunk.empty[SavedContinuation])
          adapter = Learned(
            HarnessKey("learned"),
            opened,
            attached,
            closing.succeed(()) *> release.await,
            recorded,
          )
          terret  <- Terret.make(adapter, TerretConfig.closed, Hooks.identity)
          session <- terret.open(root)
          _       <- ZIO.addFinalizer(release.succeed(()))
          _       <- terret.start(session.id, Prompt("learn"))
          _       <- closing.await
          busy    <- terret.start(session.id, Prompt("next")).either
          _       <- release.succeed(())
          _       <- awaitEnded(terret, session.id)
          _       <- terret.run(session.id, Prompt("next")).runDrain
          page    <- terret.page(session.id, None)
        yield assertTrue(busy == Left(TerretError.Busy(session.id)), page.events.map(_.turn) == Chunk(1L, 1L, 2L, 2L))
      }
    },
    test("interrupting admission before commit releases the provisional binding") {
      ZIO.scoped {
        for
          staging <- Promise.make[Nothing, SessionId]
          memory  <- InMemory.make(Script.echo)
          index = new SessionIndex:
            def publish(row: SessionRow)(onCommit: CheckpointReceipt => UIO[Unit]): IO[SessionIndexError, Unit] =
              staging.succeed(row.session) *> ZIO.never
            export SessionIndex.empty.{checkpoint, drop, end, forget, get}
          terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity, index = index)
          root    <- workspace("/work")
          attempt <- terret.open(root).forkScoped
          id      <- staging.await
          failed  <- attempt.interrupt
          bound   <- memory.applied(id).either
          listed  <- terret.list
        yield assertTrue(failed.isInterrupted, bound == Left(HarnessFailure.UnknownSession(id)), listed.isEmpty)
      }
    },
    test("the last interrupted waiter releases a provisional cold attach and a retry can continue") {
      ZIO.scoped {
        for
          dir      <- scratch
          root     <- workspace("/work")
          opens    <- Ref.make(Chunk.empty[SessionId])
          attaches <- Ref.make(Chunk.empty[SessionId])
          entered  <- Promise.make[Nothing, Unit]
          released <- Promise.make[Nothing, Unit]
          recorded <- Ref.make(Chunk.empty[SavedContinuation])
          adapter = Learned(HarnessKey("learned"), opens, attaches, releases = recorded)
          first <- Ref.make(true)
          parked = new Harness:
            export adapter.{key, capabilities, open, release}
            override def attach(id: SessionId, request: SessionRequest, ref: ContinuationRef) =
              ZIO.ifZIO(first.getAndSet(false))(
                ZIO.acquireRelease(entered.succeed(()))(_ => released.succeed(())) *> ZIO.never,
                adapter.attach(id, request, ref),
              )
          index <- SessionIndex.file(dir.resolve(SessionIndex.FileName))
          ref   <- ZIO.fromEither(ContinuationRef.from(adapter.key, 1, Learned.PrivateId))
          id = SessionId("cold-retry")
          _ <- index.save(SessionRow(id, root, Ceiling.closed, None, SessionTools.Unset, SavedContinuation.Saved(ref)))
          terret      <- Terret.make(parked, TerretConfig.closed, Hooks.identity, index = index)
          request     <- terret.start(id, Prompt("park")).forkScoped
          _           <- entered.await
          interrupted <- request.interrupt
          _           <- released.await
          result      <- terret.run(id, Prompt("next")).runCollect
        yield assertTrue(
          interrupted.isInterrupted,
          result == Chunk(Event.Assistant("continued"), Event.TurnFinished(TurnOutcome.Completed)),
        )
      }
    } @@ TestAspect.timeout(5.seconds),
    test("closing the service ends passive followers and seals admission") {
      ZIO.scoped {
        for
          owner   <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
          memory  <- InMemory.make(Script.echo)
          terret  <- owner.extend(Terret.make(memory, TerretConfig.closed, Hooks.identity))
          root    <- workspace("/work")
          session <- terret.open(root)
          _       <- terret.note(session.id, Event.Assistant("first"))
          read    <- Promise.make[Nothing, Unit]
          follow  <- terret.follow(session.id, None).tap(_ => read.succeed(())).runCollect.forkScoped
          _       <- read.await
          _       <- owner.close(Exit.unit).zipPar(terret.shutdown)
          events  <- follow.join
          refused <- terret.open(root).either
        yield assertTrue(events.map(_.event) == Chunk(Event.Assistant("first")), refused == Left(TerretError.Closed))
      }
    },
    test("close revokes the bearer and refuses later work, and status stays readable") {
      ZIO.scoped {
        for
          (_, terret, session) <- opened(Script.echo)
          revoked              <- Ref.make(Chunk.empty[SessionId])
          _                    <- terret.bindCloser(id => revoked.update(_ :+ id))
          _                    <- terret.run(session.id, Prompt("hello")).runDrain
          (closed, reason)     <- terret.close(session.id)
          again                <- terret.run(session.id, Prompt("no")).runDrain.either
          resumed              <- terret.resume(session.id).runDrain.either
          status               <- terret.status(session.id)
          exported             <- terret.transcript(session.id)
          seen                 <- revoked.get
        yield assertTrue(
          reason == SessionClosure.Shutdown,
          closed.closure.contains(reason),
          again == Left(TerretError.SessionClosed(session.id, SessionClosure.Shutdown)),
          resumed == Left(TerretError.SessionClosed(session.id, SessionClosure.Shutdown)),
          status.closure.contains(SessionClosure.Shutdown),
          exported.events.nonEmpty,
          seen == Chunk(session.id),
        )
      }
    },
    test("retireAfter retires an idle session and leaves a running turn") {
      ZIO.scoped {
        for
          entered              <- Promise.make[Nothing, Unit]
          release              <- Promise.make[Nothing, Unit]
          (_, terret, running) <- opened(holding(entered, release), idleConfig)
          root                 <- workspace("/work")
          idle                 <- terret.open(root)
          revoked              <- Ref.make(Chunk.empty[SessionId])
          _                    <- terret.bindCloser(id => revoked.update(_ :+ id))
          _                    <- terret.start(running.id, Prompt("stay"))
          _                    <- entered.await
          _                    <- terret.armRetirement
          _                    <- TestClock.adjust(1.minute)
          mid                  <- terret.status(idle.id)
          _                    <- TestClock.adjust(1.minute)
          retired              <- terret.status(idle.id)
          still                <- terret.status(running.id)
          seen                 <- revoked.get
          _                    <- release.succeed(())
        yield assertTrue(
          mid.closure.isEmpty,
          retired.closure.contains(SessionClosure.Retired),
          still.closure.isEmpty,
          seen == Chunk(idle.id),
        )
      }
    },
    test("open runs to settled") {
      ZIO.scoped {
        for
          entered              <- Promise.make[Nothing, Unit]
          release              <- Promise.make[Nothing, Unit]
          (_, terret, session) <- opened(holding(entered, release))
          open                 <- terret.status(session.id)
          _                    <- terret.start(session.id, Prompt("stay"))
          _                    <- entered.await
          running              <- terret.status(session.id)
          _                    <- release.succeed(())
          settled              <- awaitEnded(terret, session.id)
        yield assertTrue(
          open.state == SessionState.Open,
          running.state == SessionState.Running,
          running.id == session.id,
          settled.state == SessionState.Settled(TurnOutcome.Completed),
        )
      }
    },
    test("a settled session runs again on the same id, epoch, and grants") {
      ZIO.scoped {
        for
          (_, terret, session) <- opened(Script.echo, hooks = Hooks.identity)
          grants = session.effective
          tools  = session.tools
          _       <- terret.run(session.id, Prompt("one")).runDrain
          first   <- terret.status(session.id)
          running <- terret.start(session.id, Prompt("two"))
          second  <- awaitEnded(terret, session.id)
          page    <- terret.page(session.id, None)
        yield assertTrue(
          first.state == SessionState.Settled(TurnOutcome.Completed),
          first.effective == grants,
          first.tools == tools,
          running.id == session.id,
          running.state == SessionState.Running,
          running.effective == grants,
          second.id == session.id,
          second.effective == grants,
          second.tools == tools,
          second.state == SessionState.Settled(TurnOutcome.Completed),
          page.events.map(_.turn) == Chunk(1L, 1L, 2L, 2L),
        )
      }
    },
    test("retireAfter counts from the last settle, and a later run is retired") {
      ZIO.scoped {
        for
          entered <- Promise.make[Nothing, Unit]
          release <- Promise.make[Nothing, Unit]
          memory  <- InMemory.make(settleOrHold(entered, release))
          terret  <- Terret.make(memory, idleConfig, Hooks.identity)
          root    <- workspace("/work")
          idle    <- terret.open(root)
          running <- terret.open(root)
          _       <- terret.armRetirement
          _       <- TestClock.adjust(1.minute)
          _       <- terret.run(idle.id, Prompt("done")).runDrain
          settled <- terret.status(idle.id)
          _       <- terret.start(running.id, Prompt("stay"))
          _       <- entered.await
          _       <- TestClock.adjust(1.minute)
          spared  <- terret.status(idle.id)
          still   <- terret.status(running.id)
          _       <- TestClock.adjust(1.minute)
          retired <- terret.status(idle.id)
          refused <- terret.run(idle.id, Prompt("again")).runDrain.either
          live    <- terret.status(running.id)
          _       <- release.succeed(())
        yield assertTrue(
          settled.state == SessionState.Settled(TurnOutcome.Completed),
          settled.closure.isEmpty,
          spared.closure.isEmpty,
          still.state == SessionState.Running,
          still.closure.isEmpty,
          retired.closure.contains(SessionClosure.Retired),
          refused == Left(TerretError.SessionClosed(idle.id, SessionClosure.Retired)),
          live.closure.isEmpty,
        )
      }
    },
    test("a restart runs a settled session, and resume reopens that id") {
      val tools = SessionTools.Chosen(Chunk(ToolGrant("histos", Some(Set("version")))))
      ZIO.scoped {
        for
          dir       <- scratch
          index     <- SessionIndex.file(dir.resolve(SessionIndex.FileName))
          memory    <- InMemory.make(Script.echo)
          terret    <- Terret.make(memory, TerretConfig.closed, Hooks.identity, index = index)
          root      <- workspace("/work")
          session   <- terret.open(root, Ceiling.all, tools = tools)
          _         <- terret.run(session.id, Prompt("first")).runDrain
          settled   <- terret.status(session.id)
          again     <- InMemory.make(Script.echo)
          restarted <- Terret.make(again, TerretConfig.closed, Hooks.identity, index = index)
          quiet     <- restarted.status(session.id)
          ran       <- restarted.start(session.id, Prompt("continue"))
          reopened  <- restarted.open(root, resume = Some(session.id.value))
        yield assertTrue(
          settled.state == SessionState.Settled(TurnOutcome.Completed),
          quiet.id == session.id,
          quiet.state == SessionState.Open,
          quiet.effective == session.effective,
          quiet.tools == tools,
          ran.id == session.id,
          reopened.id == session.id,
        )
      }
    },
    test("run, settle, run, settle, then close") {
      ZIO.scoped {
        for
          (_, terret, session) <- opened(Script.echo)
          _                    <- terret.run(session.id, Prompt("one")).runDrain
          first                <- terret.status(session.id)
          _                    <- terret.run(session.id, Prompt("two")).runDrain
          second               <- terret.status(session.id)
          (closed, reason)     <- terret.close(session.id)
          refused              <- terret.run(session.id, Prompt("three")).runDrain.either
        yield assertTrue(
          first.state == SessionState.Settled(TurnOutcome.Completed),
          second.state == SessionState.Settled(TurnOutcome.Completed),
          second.id == session.id,
          reason == SessionClosure.Shutdown,
          closed.closure.contains(SessionClosure.Shutdown),
          refused == Left(TerretError.SessionClosed(session.id, SessionClosure.Shutdown)),
        )
      }
    },
    test("resume refreshes the idle clock") {
      ZIO.scoped {
        for
          (_, terret, session) <- opened(Script.echo, idleConfig)
          _                    <- terret.armRetirement
          _                    <- TestClock.adjust(1.minute)
          _                    <- terret.resume(session.id).runDrain
          _                    <- TestClock.adjust(1.minute)
          status               <- terret.status(session.id)
        yield assertTrue(status.closure.isEmpty)
      }
    },
  )

  private final case class Learned(
      key: HarnessKey,
      opens: Ref[Chunk[SessionId]],
      attaches: Ref[Chunk[SessionId]],
      closeFirst: UIO[Unit] = ZIO.unit,
      releases: Ref[Chunk[SavedContinuation]],
  ) extends Harness:
    val capabilities = HarnessCapabilities(
      ExecutionSupport.Restricted,
      ModelSelection.DefaultOnly,
      ToolSelection.DefaultsOnly,
      ContinuationSupport.Durable,
      ReplaySupport.RetainedOnly,
    )

    def release(ref: ContinuationRef): UIO[Unit] =
      releases.update(_ :+ SavedContinuation.Saved(ref))

    def open(id: SessionId, request: SessionRequest): ZIO[Scope, HarnessFailure, HarnessSession] =
      opens.update(_ :+ id).as(binding(SavedContinuation.Pending, "first"))

    override def attach(
        id: SessionId,
        request: SessionRequest,
        ref: ContinuationRef,
    ): ZIO[Scope, HarnessFailure, HarnessSession] =
      if ref.harness == key && ref.payload == Learned.PrivateId then
        attaches.update(_ :+ id).as(binding(SavedContinuation.Saved(ref), "continued"))
      else ZIO.fail(HarnessFailure.BadResume)

    private def binding(saved: SavedContinuation, label: String): HarnessSession = new:
      def model              = None
      def continuation       = saved
      def release: UIO[Unit] = releases.update(_ :+ saved)
      def prepare(ref: TurnRef, prompt: Prompt, output: TurnOutput): ZIO[Scope, HarnessFailure, HarnessTurn] =
        ZIO.addFinalizer(closeFirst.when(ref.epoch == 1L)).as {
          new HarnessTurn:
            def stop                                 = ZIO.unit
            def run: IO[TurnFailure, HarnessOutcome] =
              val remember = ZIO
                .fromEither(ContinuationRef.from(key, 1, Learned.PrivateId))
                .orElseFail(TurnFailure.Adapter(HarnessFailure.BadResume))
                .flatMap(output.checkpoint)
              remember.when(prompt.text == "learn") *> output.emit(Event.Assistant(label)).as(HarnessOutcome.Completed)
        }
  end Learned

  private object Learned:
    val PrivateId = "conversation/branch/top"

  private def scratch: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(
      ZIO.attempt {
        val root = Path.of("target")
        Files.createDirectories(root)
        Files.createTempDirectory(root, "terret-sessions")
      }.orDie
    )(dir => ZIO.attempt(remove(dir)).ignore)

  private def remove(dir: Path): Unit =
    if Files.isDirectory(dir) then
      val children = Files.list(dir)
      try children.forEach(child => remove(child))
      finally children.close()
    Files.deleteIfExists(dir)
    ()

  private def workspace(raw: String) =
    ZIO.fromEither(Workspace.from(raw).left.map(TerretError.WorkspaceInvalid(_)))

  private def opened(
      script: Script,
      config: TerretConfig = TerretConfig.closed,
      hooks: Hooks = Hooks.identity,
  ): ZIO[Scope, TerretError, (InMemory, Terret, Session)] =
    for
      memory  <- InMemory.make(script)
      terret  <- Terret.make(memory, config, hooks)
      root    <- workspace("/work")
      session <- terret.open(root)
    yield (memory, terret, session)

  private def counting(calls: Ref[Int]): Script =
    Script { (_, prompt) =>
      ZStream.fromZIO(calls.update(_ + 1)).drain ++
        ZStream(
          Event.Assistant(prompt.text),
          Event.ToolStarted(readCall),
          Event.TurnFinished(TurnOutcome.Completed),
        )
    }

  private def settleOrHold(entered: Promise[Nothing, Unit], release: Promise[Nothing, Unit]): Script =
    Script { (_, prompt) =>
      if prompt.text == "stay" then
        ZStream.fromZIO(entered.succeed(())).drain ++
          ZStream.fromZIO(release.await).drain ++
          ZStream.succeed(Event.TurnFinished(TurnOutcome.Completed))
      else ZStream(Event.Assistant(prompt.text), Event.TurnFinished(TurnOutcome.Completed))
    }

  private def holding(entered: Promise[Nothing, Unit], release: Promise[Nothing, Unit]): Script =
    Script { (_, _) =>
      ZStream.fromZIO(entered.succeed(())).drain ++
        ZStream.fromZIO(release.await).drain ++
        ZStream.succeed(Event.TurnFinished(TurnOutcome.Completed))
    }

  private def held(entered: Promise[Nothing, Unit], release: Promise[Nothing, Unit]): Script =
    Script { (_, prompt) =>
      ZStream(Event.Assistant(prompt.text)) ++
        ZStream.fromZIO(entered.succeed(()) *> release.await).drain
    }

  private def awaitEnded(terret: Terret, id: SessionId): ZIO[Any, TerretError, Session] =
    terret.status(id).flatMap { session =>
      session.state match
        case SessionState.Settled(_) => ZIO.succeed(session)
        case _                       => ZIO.yieldNow *> awaitEnded(terret, id)
    }
end TerretSpec
