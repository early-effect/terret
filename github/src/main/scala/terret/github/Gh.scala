package terret.github

import terret.redact.Redact
import terret.workspace.Workspace
import zio.{Chunk, IO, ZIO, ZLayer}

import java.nio.file.Path

/** A push that finished. `sha` is the commit that was pushed. */
final case class PushResult(branch: String, sha: String)

/** Runs `gh` against one session workspace.
  *
  * An empty `access` denies every op. The refusal names the grant that op needs. The command is an argument vector in
  * `workspace`, and stdout is redacted before it is returned. Merge stays on the write grant and is not implied by
  * create.
  */
trait Gh:
  def perform(op: GhOp, workspace: Workspace, access: GhAccess): IO[GhError, String]

  /** Push the current branch to the same name on origin. The token stays in the gh credential helper. */
  def push(workspace: Workspace, access: GhAccess): IO[GhError, PushResult]
end Gh

object Gh:
  /** Unwired default. Every op is refused, and nothing is spawned. */
  val closed: Gh = new Gh:
    def perform(op: GhOp, _workspace: Workspace, _access: GhAccess): IO[GhError, String] =
      ZIO.fail(GhError.NotGranted(op.grant, op.label))

    def push(_workspace: Workspace, _access: GhAccess): IO[GhError, PushResult] =
      ZIO.fail(GhError.NotGranted(GhGrant.Write, "push"))

  def layer: ZLayer[GhCommand & PushGit, Nothing, Gh] =
    ZLayer.fromFunction(Live(_, _))

  /** `worktreeRoot` admits relocated session checkouts, not Git directories outside `project`. */
  def live(project: Option[Path] = None, worktreeRoot: Option[Path] = None): ZLayer[Any, Nothing, Gh] =
    GhCommand.layer(project, worktreeRoot) >>>
      ZLayer.fromFunction((command: GhCommand) => Live(command, PushGit.jdk(command, project, worktreeRoot)))

  private final class Live(command: GhCommand, git: PushGit) extends Gh:
    def perform(op: GhOp, workspace: Workspace, access: GhAccess): IO[GhError, String] =
      if !access.allows(op.grant) then ZIO.fail(GhError.NotGranted(op.grant, op.label))
      else
        git.origin(workspace).flatMap { repo =>
          ready(op, workspace, repo).flatMap { invocation =>
            command.execute(invocation.argv, workspace, invocation.stdin).flatMap { output =>
              val stdout = Redact.text(output.stdout)
              val stderr = Redact.text(output.stderr)
              if op.accepts(output.code) then ZIO.succeed(stdout)
              else ZIO.fail(GhError.Failed(output.code, if stderr.nonEmpty then stderr else stdout))
            }
          }
        }

    private def ready(op: GhOp, workspace: Workspace, repo: GhCoordinates): IO[GhError, Invocation] =
      op match
        case create: GhOp.PrCreate if create.head.isEmpty =>
          branch(workspace).flatMap { name =>
            fromEither(GhArgs.prepare(create.copy(head = Some(name)), repo))
          }
        case other =>
          fromEither(GhArgs.prepare(other, repo))

    private def branch(workspace: Workspace): IO[GhError, String] =
      command.execute(Chunk("git", "rev-parse", "--abbrev-ref", "HEAD"), workspace, None).flatMap { output =>
        val stderr = Redact.text(output.stderr)
        val stdout = Redact.text(output.stdout)
        if output.code != 0 then ZIO.fail(GhError.Failed(output.code, if stderr.nonEmpty then stderr else stdout))
        else
          val name = stdout.trim
          if name.isEmpty || name == "HEAD" then ZIO.fail(GhError.BadRequest(GhProblem.Detached))
          else ZIO.succeed(name)
      }

    private def fromEither(parsed: Either[GhProblem, Invocation]): IO[GhError, Invocation] =
      ZIO.fromEither(parsed).mapError(GhError.BadRequest(_))

    def push(workspace: Workspace, access: GhAccess): IO[GhError, PushResult] =
      if !access.allows(GhGrant.Write) then ZIO.fail(GhError.NotGranted(GhGrant.Write, "push"))
      else
        git.inspect(workspace).flatMap {
          case PushHead.Detached          => ZIO.fail(GhError.BadRequest(GhProblem.Detached))
          case PushHead.Branch(name, sha) =>
            ZIO.fromEither(named(name, sha)).mapError(GhError.BadRequest(_)).flatMap { (branch, commit) =>
              publish(workspace, branch, commit)
            }
        }

    private def named(name: String, sha: String): Either[GhProblem, (String, String)] =
      BranchName.check(name).flatMap { branch =>
        if branch == "main" then Left(GhProblem.Main)
        else Sha.check(sha).map(commit => (branch, commit))
      }

    private def publish(workspace: Workspace, branch: String, commit: String): IO[GhError, PushResult] =
      for
        repo   <- git.repository(workspace)
        _      <- refused(branch == repo.defaultBranch, GhProblem.DefaultBranch)
        remote <- git.remote(workspace, repo, branch)
        _      <- refused(remote.blocked, GhProblem.Protected)
        _      <- forward(workspace, repo, branch, commit, remote.tip)
        invoke <- ZIO.fromEither(PushCommand.prepare(repo, branch)).mapError(GhError.BadRequest(_))
        _      <- git.send(workspace, branch, commit, invoke)
      yield PushResult(branch, commit)

    private def forward(
        workspace: Workspace,
        repo: PushRepo,
        branch: String,
        commit: String,
        tip: Option[String],
    ): IO[GhError, Unit] =
      tip match
        case None      => ZIO.unit
        case Some(raw) =>
          ZIO
            .fromEither(Sha.check(raw))
            .mapError(_ => GhError.BadRequest(GhProblem.Lookup(GhProblem.BadTip)))
            .flatMap { ancestor =>
              git.isAncestor(workspace, repo, branch, ancestor, commit).flatMap {
                case true  => ZIO.unit
                case false => ZIO.fail(GhError.BadRequest(GhProblem.NotFastForward))
              }
            }

    private def refused(no: Boolean, problem: GhProblem): IO[GhError, Unit] =
      if no then ZIO.fail(GhError.BadRequest(problem)) else ZIO.unit
  end Live
end Gh
