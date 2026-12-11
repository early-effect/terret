package terret.mcp

import heddle.*
import terret.Terret
import terret.event.Event
import terret.github.*
import terret.milestone.Milestones
import terret.redact.Redact
import zio.{Scope, ZIO}
import zio.json.*

final case class GhText(text: String) derives Schema, JsonCodec

enum GhPrState derives Schema, JsonCodec:
  case Open, Closed, Merged, All

enum GhIssueState derives Schema, JsonCodec:
  case Open, Closed, All

enum GhMerge derives Schema, JsonCodec:
  case Merge, Squash, Rebase

final case class GhPrListJob(session: String, limit: Int, state: GhPrState) derives Schema, JsonCodec

final case class GhPrViewJob(session: String, number: Int) derives Schema, JsonCodec

final case class GhPrChecksJob(session: String, number: Int) derives Schema, JsonCodec

final case class GhIssueListJob(session: String, limit: Int, state: GhIssueState) derives Schema, JsonCodec

final case class GhIssueViewJob(session: String, number: Int) derives Schema, JsonCodec

final case class GhRunViewJob(session: String, id: Long) derives Schema, JsonCodec

final case class GhPrCreateJob(
    session: String,
    title: String,
    body: String,
    base: Option[String],
    head: Option[String],
) derives Schema,
      JsonCodec

final case class GhPrCommentJob(session: String, number: Int, body: String) derives Schema, JsonCodec

final case class GhPrMergeJob(session: String, number: Int, method: GhMerge, sha: String) derives Schema, JsonCodec

final case class GhIssueCreateJob(session: String, title: String, body: String) derives Schema, JsonCodec

final case class GhIssueCommentJob(session: String, number: Int, body: String) derives Schema, JsonCodec

final case class GhPushJob(session: String) derives Schema, JsonCodec

private[mcp] object GhJobs:
  def attach(api: Jobs.Dispatch, terret: Terret, gh: Gh, access: GhAccess): Jobs.Dispatch =
    import McpStepUpAction as Action
    def prepare(action: McpStepUpAction, session: String, op: GhOp) =
      invoke(terret, gh, access, action, session, op)

    api
      .job(prList)(job => prepare(Action.GhPrList, job.session, GhOp.PrList(job.limit, pull(job.state))))
      .job(prView)(job => prepare(Action.GhPrView, job.session, GhOp.PrView(job.number)))
      .job(prChecks)(job => prepare(Action.GhPrChecks, job.session, GhOp.PrChecks(job.number)))
      .job(issueList)(job => prepare(Action.GhIssueList, job.session, GhOp.IssueList(job.limit, issue(job.state))))
      .job(issueView)(job => prepare(Action.GhIssueView, job.session, GhOp.IssueView(job.number)))
      .job(runView)(job => prepare(Action.GhRunView, job.session, GhOp.RunView(job.id)))
      .job(prCreate) { job =>
        prepare(Action.GhPrCreate, job.session, GhOp.PrCreate(job.title, job.body, job.base, job.head))
      }
      .job(prComment)(job => prepare(Action.GhPrComment, job.session, GhOp.PrComment(job.number, job.body)))
      .job(prMerge) { job =>
        prepare(Action.GhPrMerge, job.session, GhOp.PrMerge(job.number, method(job.method), job.sha))
      }
      .job(issueCreate)(job => prepare(Action.GhIssueCreate, job.session, GhOp.IssueCreate(job.title, job.body)))
      .job(issueComment)(job => prepare(Action.GhIssueComment, job.session, GhOp.IssueComment(job.number, job.body)))
      .job(push)(job => pushed(terret, gh, access, job.session))
  end attach

  /** Host jobs and the session binding both enter here. The session id is the caller's, already checked. */
  private[mcp] def execute(
      terret: Terret,
      gh: Gh,
      access: GhAccess,
      action: McpStepUpAction,
      session: String,
      op: GhOp,
  ): ZIO[Any, JobFailure, GhText] =
    ZIO.scoped(invoke(terret, gh, access, action, session, op).flatMap(_.run)).provideLayer(Milestones.live)

  private[mcp] def executePush(
      terret: Terret,
      gh: Gh,
      access: GhAccess,
      session: String,
  ): ZIO[Any, JobFailure, GhText] =
    ZIO.scoped(pushed(terret, gh, access, session).flatMap(_.run)).provideLayer(Milestones.live)

  private val read =
    "Needs a gh read grant in terret.gh. The repository is the session origin, passed as --repo. " +
      "Only an early-effect repository is allowed."

  private val write =
    "Needs a gh write grant in terret.gh. The repository is the session origin, passed as --repo. " +
      "Only an early-effect repository is allowed."

  private val prList =
    Jobs
      .fallible(Endpoint.post("gh" / "pr" / "list").in[GhPrListJob].out[GhText])
      .name("gh_pr_list")
      .summary(s"List pull requests. $read")
      .hints(Hint.ReadOnly, Hint.Idempotent)
      .mcp("gh_pr_list")

  private val prView =
    Jobs
      .fallible(Endpoint.post("gh" / "pr" / "view").in[GhPrViewJob].out[GhText])
      .name("gh_pr_view")
      .summary(s"View one pull request. $read")
      .hints(Hint.ReadOnly, Hint.Idempotent)
      .mcp("gh_pr_view")

  private val prChecks =
    Jobs
      .fallible(Endpoint.post("gh" / "pr" / "checks").in[GhPrChecksJob].out[GhText])
      .name("gh_pr_checks")
      .summary(s"View the checks on one pull request. $read")
      .hints(Hint.ReadOnly, Hint.Idempotent)
      .mcp("gh_pr_checks")

  private val issueList =
    Jobs
      .fallible(Endpoint.post("gh" / "issue" / "list").in[GhIssueListJob].out[GhText])
      .name("gh_issue_list")
      .summary(s"List issues. $read")
      .hints(Hint.ReadOnly, Hint.Idempotent)
      .mcp("gh_issue_list")

  private val issueView =
    Jobs
      .fallible(Endpoint.post("gh" / "issue" / "view").in[GhIssueViewJob].out[GhText])
      .name("gh_issue_view")
      .summary(s"View one issue. $read")
      .hints(Hint.ReadOnly, Hint.Idempotent)
      .mcp("gh_issue_view")

  private val runView =
    Jobs
      .fallible(Endpoint.post("gh" / "run" / "view").in[GhRunViewJob].out[GhText])
      .name("gh_run_view")
      .summary(s"View one workflow run. $read")
      .hints(Hint.ReadOnly, Hint.Idempotent)
      .mcp("gh_run_view")

  private val prCreate =
    Jobs
      .fallible(Endpoint.post("gh" / "pr" / "create").in[GhPrCreateJob].out[GhText])
      .name("gh_pr_create")
      .summary(s"Open a pull request. $write Does not merge.")
      .mcp("gh_pr_create")

  private val prComment =
    Jobs
      .fallible(Endpoint.post("gh" / "pr" / "comment").in[GhPrCommentJob].out[GhText])
      .name("gh_pr_comment")
      .summary(s"Comment on a pull request. $write")
      .mcp("gh_pr_comment")

  private val prMerge =
    Jobs
      .fallible(Endpoint.post("gh" / "pr" / "merge").in[GhPrMergeJob].out[GhText])
      .name("gh_pr_merge")
      .summary(
        s"Merge one pull request. $write The method and the head sha are required. " +
          "The sha is passed as --match-head-commit. A value that is not 40 hex digits is refused. " +
          "This does not run unless the caller asks, and it never enables auto-merge."
      )
      .hints(Hint.Destructive)
      .mcp("gh_pr_merge")

  private val issueCreate =
    Jobs
      .fallible(Endpoint.post("gh" / "issue" / "create").in[GhIssueCreateJob].out[GhText])
      .name("gh_issue_create")
      .summary(s"Open an issue. $write")
      .mcp("gh_issue_create")

  private val issueComment =
    Jobs
      .fallible(Endpoint.post("gh" / "issue" / "comment").in[GhIssueCommentJob].out[GhText])
      .name("gh_issue_comment")
      .summary(s"Comment on an issue. $write")
      .mcp("gh_issue_comment")

  private val push =
    Jobs
      .fallible(Endpoint.post("gh" / "push").in[GhPushJob].out[GhText])
      .name("gh_push")
      .summary(
        s"Push the current branch to the same branch on the session origin over HTTPS. $write " +
          "Refuses detached HEAD, main, the default branch, a protected branch, and a non-fast-forward update. " +
          "The repository is that origin, and only an early-effect repository is allowed. " +
          "The gh token stays outside the sandbox."
      )
      .mcp("gh_push")

  private[mcp] def toolPages: zio.Chunk[ToolPage] =
    zio.Chunk(
      ToolCode.page(prList),
      ToolCode.page(prView),
      ToolCode.page(prChecks),
      ToolCode.page(issueList),
      ToolCode.page(issueView),
      ToolCode.page(runView),
      ToolCode.page(prCreate),
      ToolCode.page(prComment),
      ToolCode.page(prMerge),
      ToolCode.page(issueCreate),
      ToolCode.page(issueComment),
      ToolCode.page(push),
    )

  private def invoke(
      terret: Terret,
      gh: Gh,
      access: GhAccess,
      action: McpStepUpAction,
      session: String,
      op: GhOp,
  ): ZIO[Scope, JobFailure, Jobs.Prepared[GhText]] =
    granted(access, op.grant, op.label) *> Jobs.forSession(terret, action, session, op.grant == GhGrant.Read) { held =>
      Jobs.requireWork(held) *> terret.touch(held.id) *>
        gh.perform(op, held.workspace, access).mapBoth(JobFailure.fromGh, text => GhText(Redact.text(text)))
    }

  private def pushed(
      terret: Terret,
      gh: Gh,
      access: GhAccess,
      session: String,
  ): ZIO[Scope, JobFailure, Jobs.Prepared[GhText]] =
    granted(access, GhGrant.Write, "push") *> Jobs.forSession(terret, McpStepUpAction.GhPush, session) { held =>
      for
        _    <- Jobs.requireWork(held)
        _    <- terret.touch(held.id)
        done <- gh.push(held.workspace, access).mapError(JobFailure.fromGh)
        _    <- terret.note(held.id, Event.Pushed(done.branch, done.sha)).mapError(JobFailure.from)
      yield GhText(Redact.text(s"${done.branch} ${done.sha}"))
    }

  private def granted(access: GhAccess, grant: GhGrant, label: String): ZIO[Any, JobFailure, Unit] =
    ZIO.fail(JobFailure.fromGh(GhError.NotGranted(grant, label))).unless(access.allows(grant)).unit

  private def pull(state: GhPrState): PrState =
    state match
      case GhPrState.Open   => PrState.Open
      case GhPrState.Closed => PrState.Closed
      case GhPrState.Merged => PrState.Merged
      case GhPrState.All    => PrState.All

  private def issue(state: GhIssueState): IssueState =
    state match
      case GhIssueState.Open   => IssueState.Open
      case GhIssueState.Closed => IssueState.Closed
      case GhIssueState.All    => IssueState.All

  private def method(kind: GhMerge): MergeMethod =
    kind match
      case GhMerge.Merge  => MergeMethod.Merge
      case GhMerge.Squash => MergeMethod.Squash
      case GhMerge.Rebase => MergeMethod.Rebase
end GhJobs
