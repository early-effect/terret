package terret.docs

import specular.*
import terret.Terret
import terret.app.ProcessConfig
import terret.config.TerretConfig
import terret.hooks.Hooks
import terret.mcp.{TerretMcp, TerretMcpError}
import terret.memory.{InMemory, Script}
import terret.permission.PermissionPolicy
import zio.ZIO
import zio.test.*

/** The host catalog. The names are the jobs, not a harness. */
object Jobs extends DocSpec:
  def doc = page("Jobs")(
    md"""
A host attaches to these jobs. The names are the jobs, not a harness.

| Job | Role |
| --- | --- |
| `open` | Start a session on a workspace. `allow` names `ReadWorkspace`, `WriteWorkspace`, `RunCommands`, `Network`, and `SpawnSubagents`. Optional `model` must be a `[model.<name>]` key in the grok config. A grok process terret spawns is started with `--model`. An unknown name fails and lists the known keys. The result reports the chosen model. Omit `model` to keep grok's default. Optional `worktree` is a `branch` and a `base`. Terret creates the worktree and opens that directory. Optional `resume` reopens a session id already stored for this server. An unknown id is rejected. |
| `run` | Accept one prompt and return while the turn is running. The turn keeps going if that call is cancelled. |
| `status` | The poll: it stays `Running` until the turn ends, and then it carries the outcome. |
| `resume` | Replay the retained log. It does not send a prompt. |
| `export` | Return that log, including whatever has been retained while the turn is still running. The Scala method is `transcript`, because `export` is a keyword. Optional `after`, `milestones`, and `latest` are described on [Events](events.html). |
| `cancel` | The only stop. |
| `find` | Search the MCP catalog `.mcp.json` defines. Hits are tools the `terret.mcp` grant allows. `withheld` names a few stronger matches that were refused, and how to enable them. An empty grant returns no hits and hint `NoGrants`. |
| `call` | Run one tool. `arguments` is a JSON object as text. A tool with no server is `NotCallable`. A missing grant is `NotGranted`. A granted server that `.mcp.json` does not define is `UnknownServer`. |

`list` is `GET /sessions` and is not an MCP tool. It returns each session this process holds, with
its state. `GET /watch` is served only on the tunnel listener and reads the feed. Steering is POST
on that listener: `POST /watch/{id}/run`, `/cancel`, `/resume`, and `POST /watch/open`. The local
listener does not serve those paths. The watch form does not take a worktree.

`resume` on `open` is a session id already in the index. An id that is not there is rejected, and
it is not attached to the caller's workspace. `sessions.json` stores that id, the workspace, the
effective allow list, the model, and the session MCP grant. The directory is mode 0700 and the file
is mode 0600. It holds no transcript and no secrets, because Grok stores the conversation. After a
restart, a CLI run uses `-r` and that id. An ACP run uses `session/load` and that id, and does not
also pass `--resume`. The grant on that load is the grant stored for the session.

## Worktree

`open` takes an optional `worktree` object with `branch` and `base`. Terret, not the session, runs
`git worktree add` and then confines the session to the new directory. The sibling is
`<repo>-<slug>` under `terret.root`, next to the repository. `fix/sandbox` on a repository named
`terret` opens `/src/early-effect/terret-fix-sandbox`.

    {"workspace":"/src/early-effect/terret","allow":["ReadWorkspace","WriteWorkspace"],"worktree":{"branch":"fix/sandbox","base":"main"}}

- The repository and the new path must both resolve strictly inside `terret.root`. An unset root is
  refused. A symlink or a `..` segment that leaves the root is refused.
- `branch` and `base` must be git ref names. A leading `-`, `..`, and control characters are refused.
- `main`, `master`, `HEAD`, and the repository's default branch are refused as the new branch. The
  base may be that default. Terret does not move the main checkout.
- An existing path or branch is refused unless that path is already this repository's worktree for
  that branch. A second open reuses it.
- The add sets `core.hooksPath` to `/dev/null` and clears git aliases for the commands it runs, and
  it sets `GIT_CONFIG_NOSYSTEM`, `GIT_CONFIG_GLOBAL`, and `GIT_CONFIG_SYSTEM` the same way as the
  other git children. The session still cannot write the main checkout. Its git writes stay the
  linked-worktree grant on the [Ceiling](ceiling.html) page.
- When `worktree` is set, the opened session reports that path in `workspace`.

## Grants

`terret.gh` is empty unless set. `read` and `write` are separate grants. `write` does not grant
read.

- `read` lists and views pull requests, issues, checks, and workflow runs.
- `write` creates and comments, merges when the caller names a method, and pushes with `gh_push`.
- A missing grant is `GhDenied` and names that grant, for example `pr list needs a gh read grant in
  terret.gh`.

| Tool | Grant | Role |
| --- | --- | --- |
| `gh_pr_list` | `read` | List pull requests. |
| `gh_pr_view` | `read` | View a pull request. |
| `gh_pr_checks` | `read` | View pull request checks. |
| `gh_issue_list` | `read` | List issues. |
| `gh_issue_view` | `read` | View an issue. |
| `gh_run_view` | `read` | View a workflow run. |
| `gh_pr_create` | `write` | Create a pull request. |
| `gh_pr_comment` | `write` | Comment on a pull request. |
| `gh_pr_merge` | `write` | Merge a pull request. Merge needs `write`, a method, and a 40 hex head sha. |
| `gh_issue_create` | `write` | Create an issue. |
| `gh_issue_comment` | `write` | Comment on an issue. |
| `gh_push` | `write` | Push the current branch to the same branch on the session origin. |

## Repository

Every gh tool resolves the repository from that workspace's `origin` and passes it as `gh --repo`.
`terret.github.repo` is not the target.

- The owner must be `early-effect`.
- A missing origin, a URL that is not a GitHub repository, or any other owner is refused before
  `gh` starts.
- A config that aliases git, sets a push remote, a push refspec, an ssh command, a proxy, or a
  credential helper is refused the same way.

## Push

`gh_push` pushes the session's current branch to the same branch on that origin over HTTPS. The
push URL is `https://github.com/<owner>/<repo>.git` built from that origin. A successful push
records a Push milestone with the branch and the resulting sha.

- A detached HEAD, `main`, the default branch, a protected branch, and a non-fast-forward update
  are refused.
- A failed protection lookup is a refusal.
- There is no force push.
- A failed lookup refuses the push and includes the redacted gh error.
- Output that still contains terminal formatting is refused on its own and is not parsed.

## Merge

- Merge requires a method and the pull request head sha.
- The sha is `--match-head-commit` and must be 40 hex digits.
- Merge is not the default, and it does not enable auto-merge.

## Environment

The gh tools run `gh` in the session workspace. In a linked worktree they set `GIT_DIR` to that
worktree's admin directory and `GIT_COMMON_DIR` to the shared git directory, so `git` sees the
repository. A git directory outside the project root is refused.

`follow` is a subscription, not a job. The [Events](events.html) page covers milestones, activity,
cursors, and webhook TTL.

An empty server version is rejected before the catalog is built.
""",
    exampleZIO {
      ZIO.scoped {
        for
          memory  <- InMemory.make(Script.echo)
          session <- Terret.make(memory, TerretConfig(PermissionPolicy.Closed, None), Hooks.identity)
        yield TerretMcp
          .api(session, ProcessConfig.local.version)
          .map { api =>
            (
              api.ops.map(_.endpoint.doc.toolName).toSet,
              api.subscriptions.map(_.subscription.doc.toolName).toSet,
            )
          }
      }
    }.assert { built =>
      assertTrue(
        built == Right(
          (
            Set(
              "open",
              "list",
              "run",
              "status",
              "resume",
              "export",
              "cancel",
              "find",
              "call",
              "gh_pr_list",
              "gh_pr_view",
              "gh_pr_checks",
              "gh_issue_list",
              "gh_issue_view",
              "gh_run_view",
              "gh_pr_create",
              "gh_pr_comment",
              "gh_pr_merge",
              "gh_issue_create",
              "gh_issue_comment",
              "gh_push",
            ),
            Set("follow"),
          )
        )
      )
    },
    exampleZIO {
      ZIO.scoped {
        for
          memory  <- InMemory.make(Script.echo)
          session <- Terret.make(memory, TerretConfig(PermissionPolicy.Closed, None), Hooks.identity)
        yield TerretMcp.mcp(session, "")
      }
    }.assert { built =>
      assertTrue(built == Left(TerretMcpError.EmptyVersion))
    },
  )
