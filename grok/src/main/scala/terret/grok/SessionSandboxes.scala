package terret.grok

import terret.config.CommandBudget
import zio.{Chunk, Scope, ZIO}

import java.nio.file.Path

/** Opens the sandbox for one session. `shared` reuses a sandbox. `fresh` creates one, and its temp directory, in the
  * caller's scope.
  */
private[grok] trait SessionSandboxes:
  def open: ZIO[Scope, SandboxError, SessionBound]

private[grok] final case class SessionBound(sandbox: ShellSandbox, terminals: ShellTerminals)

private[grok] object SessionSandboxes:
  def shared(
      sandbox: ShellSandbox,
      denials: SandboxLog = SandboxLog.quiet,
      budget: CommandBudget = CommandBudget.default,
  ): SessionSandboxes = new:
    def open: ZIO[Scope, SandboxError, SessionBound] =
      ShellTerminals.make(sandbox, denials, budget).map(SessionBound(sandbox, _))

  def fresh(
      home: Path,
      project: Option[Path],
      denials: SandboxLog = SandboxLog.quiet,
      budget: CommandBudget = CommandBudget.default,
      worktreeRoot: Option[Path] = None,
      closedPorts: Chunk[Int] = Chunk.empty,
  ): SessionSandboxes = new:
    def open: ZIO[Scope, SandboxError, SessionBound] =
      ShellSandbox.make(home, project, worktreeRoot = worktreeRoot, closedPorts = closedPorts).flatMap { sandbox =>
        ShellTerminals.make(sandbox, denials, budget).map(SessionBound(sandbox, _))
      }
end SessionSandboxes
