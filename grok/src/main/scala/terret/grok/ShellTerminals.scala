package terret.grok

import terret.config.CommandBudget
import zio.{Chunk, Exit, IO, Ref, Scope, UIO, ZIO}

final case class TerminalView(output: String, truncated: Boolean, exit: Option[Int])

final case class TerminalRead(view: TerminalView, fresh: Chunk[FreshDenial])

/** What `terminal/wait_for_exit` tells the model. A timeout is a result, so the turn continues. */
enum TerminalWait:
  case Exited(code: Int, fresh: Chunk[FreshDenial])
  case TimedOut(fresh: Chunk[FreshDenial])

/** Live terminals for one harness. `shutdown` kills every one still running.
  *
  * Each command gets a denial tag. Denials for that tag are appended when the command exits non-zero. The log never
  * fails the command.
  */
final class ShellTerminals private (
    sandbox: ShellSandbox,
    log: SandboxLog,
    parent: Scope,
    ids: Ref[Int],
    live: Ref[Map[String, ShellTerminals.Running]],
    budget: CommandBudget,
):
  def create(argv: Chunk[String], bounds: ShellBounds, limit: Int, command: String): IO[SandboxError, String] =
    ZIO.uninterruptibleMask { restore =>
      for
        id  <- ids.modify(n => (s"t$n", n + 1))
        tag <- DenialTag.mint(id).flatMap {
          case Some(minted) => ZIO.succeed(minted)
          case None         => ZIO.fail(SandboxError.Rejected)
        }
        child   <- Scope.make
        _       <- parent.addFinalizer(child.close(Exit.unit))
        feed    <- child.extend(log.listen(tag))
        handle  <- restore(sandbox.start(argv, bounds, limit, tag)).tapError(_ => child.close(Exit.unit))
        sent    <- Ref.make(0)
        stopped <- Ref.make(false)
        shown = if command.length <= ShellTerminals.CommandCap then command else command.take(ShellTerminals.CommandCap)
        running = ShellTerminals.Running(handle, feed, shown, child, id, sent, stopped)
        _ <- live.update(_.updated(id, running))
        // The mask above is uninterruptible, and a fork copies that status. Scope close would then
        // wait out the cap. The timer stays interruptible, and a command that already exited is left alone.
        stop = ZIO.sleep(budget.command) *> handle.snapshot.flatMap { (_, _, code) =>
          if code.isDefined then ZIO.unit else stopped.set(true) *> handle.kill
        }
        _ <- child.extend(restore(stop.forkScoped))
      yield id
    }

  def output(id: String): IO[SandboxError, TerminalRead] =
    running(id).flatMap(read)

  def wait(id: String): IO[SandboxError, TerminalWait] =
    running(id).flatMap { found =>
      found.handle.awaitExit.flatMap { code =>
        found.stopped.get.flatMap { stopped =>
          fresh(found, Some(code)).map { rows =>
            if stopped then TerminalWait.TimedOut(rows) else TerminalWait.Exited(code, rows)
          }
        }
      }
    }

  def kill(id: String): IO[SandboxError, Unit] =
    running(id).flatMap(stop)

  def release(id: String): IO[SandboxError, Unit] =
    take(id).flatMap {
      case None        => ZIO.fail(SandboxError.Rejected)
      case Some(found) => found.handle.kill.uninterruptible *> found.scope.close(Exit.unit)
    }

  def shutdown: UIO[Unit] =
    live.getAndSet(Map.empty).flatMap { rows =>
      ZIO.foreachDiscard(rows.values) { found =>
        found.handle.kill.uninterruptible *> found.scope.close(Exit.unit)
      }
    }

  private def read(found: ShellTerminals.Running): IO[SandboxError, TerminalRead] =
    found.stopped.get.flatMap { stopped =>
      found.handle.snapshot.flatMap { (text, truncated, code) =>
        found.feed.current.flatMap { denials =>
          val annotated = RefusalReport.annotate(text, code, denials)
          val shown     =
            if stopped then annotated + "\n" + SandboxError.TimedOut.explain("run_terminal_command")
            else annotated
          val view = TerminalView(shown, truncated, code)
          fresh(found, code, denials).map(rows => TerminalRead(view, rows))
        }
      }
    }

  private def fresh(found: ShellTerminals.Running, code: Option[Int]): IO[SandboxError, Chunk[FreshDenial]] =
    found.feed.current.flatMap(denials => fresh(found, code, denials))

  private def fresh(
      found: ShellTerminals.Running,
      code: Option[Int],
      denials: Chunk[Denial],
  ): IO[SandboxError, Chunk[FreshDenial]] =
    found.sent.modify { sent =>
      val (next, rows) = RefusalReport.unseen(sent, code, denials, found.command, found.callId)
      (rows, next)
    }

  private def stop(found: ShellTerminals.Running): UIO[Unit] =
    (found.handle.kill.uninterruptible *> found.scope.close(Exit.unit)).uninterruptible

  private def running(id: String): IO[SandboxError, ShellTerminals.Running] =
    live.get.flatMap { rows =>
      rows.get(id) match
        case Some(found) => ZIO.succeed(found)
        case None        => ZIO.fail(SandboxError.Rejected)
    }

  private def take(id: String): IO[SandboxError, Option[ShellTerminals.Running]] =
    live.modify { rows =>
      rows.get(id) match
        case None        => (None, rows)
        case Some(found) => (Some(found), rows - id)
    }
end ShellTerminals

object ShellTerminals:
  private[grok] val CommandCap: Int = 1024

  private final case class Running(
      handle: SandboxHandle,
      feed: DenialFeed,
      command: String,
      scope: Scope.Closeable,
      callId: String,
      sent: Ref[Int],
      stopped: Ref[Boolean],
  )

  def make(
      sandbox: ShellSandbox,
      log: SandboxLog,
      budget: CommandBudget = CommandBudget.default,
  ): ZIO[Scope, Nothing, ShellTerminals] =
    for
      parent <- ZIO.scope
      ids    <- Ref.make(1)
      live   <- Ref.make(Map.empty[String, Running])
    yield ShellTerminals(sandbox, log, parent, ids, live, budget)

  /** A terminal with no denial log. Tests that never start a command use this. */
  def make(sandbox: ShellSandbox): ZIO[Scope, Nothing, ShellTerminals] =
    make(sandbox, SandboxLog.quiet)
end ShellTerminals
