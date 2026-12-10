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

/** The host job and tool catalog. */
object Jobs extends DocSpec:
  def doc = page("Jobs")(
    section("One turn")(
      md"""
A **job** is one named call from the host. The two that start the work are `open` and `run`.

`open` starts a session on a workspace. `allow` is the list of grants you are willing to give
that session. A **grant** is one permission, such as reading the workspace or running commands.
The server's ceiling can drop grants the host asked for. The result tells you which ones remained.

```json
{"workspace":"/work/app","allow":["ReadWorkspace","WriteWorkspace"]}
```

The result includes a session id. `run` accepts one prompt for that id and returns while the turn
is still going. Cancelling the HTTP call does not cancel the turn. `cancel` is the stop.
A settled session accepts another `run`. `close` ends the session.

```json
{"session":"<id from open>","prompt":"Explain the ceiling in Ceiling.scala"}
```

## Finding a tool

`find` and `call` reach MCP tools that are not Terret's own jobs. `find` searches the catalog and
returns matches the grant allows. Search is a suggestion. The host then names the server and the
tool in `call`. `call` checks the grant again before it runs the tool. The `arguments` field is a
JSON object written as text. [Config](config.html#grants) is the default empty grant.
"""
    ),
    section("Code mode")(
      md"""
Terret declares each job as a typed endpoint and exposes the schemas over MCP. **Heddle** is the
library that defines those endpoints. Terret registers `remove_worktree` with `Mcp.native`.
The host still drives the jobs by name. The section above is the path. The catalog below is the
rest of the names.
"""
    ),
    md"""
## Job catalog

| Job | Role |
| --- | --- |
| `open` | Start a session on a workspace. `allow` names `ReadWorkspace`, `WriteWorkspace`, `RunCommands`, `Network`, `SpawnSubagents`, `GitHubRead`, and `GitHubWrite`. Optional `model` must be a `[model.<name>]` key in the grok config. A grok process terret spawns is started with `--model`. An unknown name fails and lists the known keys. The result reports the chosen model. Omit `model` to keep grok's default. Optional `worktree` is a `branch` and a `base`. Terret creates the worktree and opens that directory. Optional `resume` reopens a session id already stored for this server. An unknown id is rejected. |
| `remove_worktree` | Remove a managed linked checkout while keeping its branch. MCP only. |
| `run` | Accept one prompt and return while the turn is running. The turn keeps going if that call is cancelled. A settled session accepts another run. `close` ends the session with `Closed`. Idle retirement ends it with `Retired`. |
| `status` | The poll: it stays `Running` until the turn ends, and then it carries the outcome. |
| `resume` | Replay the retained log. It does not send a prompt. |
| `export` | Return that log, including whatever has been retained while the turn is still running. The Scala method is `transcript`, because `export` is a keyword. Optional `after`, `milestones`, and `latest` are described on [Events](events.html). |
| `cancel` | The only stop. |
| `find` | Search the MCP catalog `.mcp.json` defines. Hits are tools the `terret.mcp` grant allows. `withheld` names a few stronger matches that were refused, and how to enable them. An empty grant returns no hits and hint `NoGrants`. |
| `call` | Run one tool. `arguments` is a JSON object as text. A tool with no server is `NotCallable`. A missing grant is `NotGranted`. A granted server that `.mcp.json` does not define is `UnknownServer`. |
| `inspect` | Read the adapter's capabilities. No session. |

`inspect` takes an empty object and no session. It returns the adapter's capabilities and changes nothing.

| Field | Values |
| --- | --- |
| `execution` | `TrustedOnly` or `Restricted` |
| `model` | `DefaultOnly` or `Selectable` |
| `tools` | `DefaultsOnly` or `Selectable` |
| `continuation` | `ProcessLocal` or `Durable` |
| `replay` | `RetainedOnly` or `Provider` |

`list` is `GET /sessions` and is not an MCP tool. It returns each session this process holds, with
its state. `GET /watch` is served only on the tunnel listener and reads the feed. Steering is POST
on that listener: `POST /watch/{id}/run`, `/cancel`, `/resume`, and `POST /watch/open`. The local
listener does not serve those paths. The watch form does not take a worktree.

`open` launches a read-only Scala.js session card in hosts that support MCP Apps. The card does
not call tools. See [Watch](watch.html) for how live state updates work.

## HTTP authorization

Mutating HTTP job routes require a fresh passkey assertion regardless of `terret.passkey.mcpStepUp`,
which applies only to MCP tool calls. The first request returns 403 with `approval_required` and a
single-use challenge. Retry with the same arguments and an `x-terret-step-up` header containing the
challenge and assertion. Read-only jobs retain their existing responses. See [Security](security.html)
for challenge binding and replay protection.

`resume` on `open` reopens the indexed id on its saved workspace. `sessions.json` stores that id,
the workspace, the effective allow list, the model, the session MCP grant, and the private history
identity for a local Grok session. The state directory is mode 0700 and the index is mode 0600.
Grok stores the conversation separately under `terret.state/grok-history/`.

Indexed `open(resume = ...)` attaches saved metadata. The next CLI `run` uses `-r` with the saved
id. The next local ACP `run` or explicit `resume` loads that id and its MCP grant in a fresh
private home backed by the same history. Unknown ids and old local rows without an isolated
history identity return `BadResume` before launching a child. Existing history under `~/.grok`
stays where it is.

## Local Grok lifetime

Each local ACP stdio process and its owned process group have a scope. The idle timer starts
when `open` finishes creating the ACP session, including sessions that never receive a prompt.
An active turn stays alive through permission handling and journal flush. A full new interval
starts after the producer finishes. Configure the interval with
[`terret.grok.idleTimeout`](config.html), which defaults to 15 minutes.

Expiry closes the process group and leaves `terret.state/grok-history/<id>/`, which is `GROK_HOME`.
An open or settled session keeps that directory. The next `run` launches a fresh child with the
same home and sends `session/load` when `summary.json` is there. A saved turn whose summary is
missing is not resumed: Terret removes that private home, logs the reason, and returns `BadResume`
without spawning. Replay preserves the retained journal without appending duplicate history. If the
summary is present and Grok still rejects the load, Terret reports that rejection and does not
retry a prompt that may already have reached Grok.
Server shutdown closes all owned scopes. CLI children are scoped to one turn, and WebSocket
connects to an externally managed server. Neither uses the ACP stdio idle timer. The shipped
local launcher on macOS and Linux uses `/usr/bin/perl` with its POSIX module. Its scope owns the
process group, so shutdown also cleans up descendants after the worker has exited.
""",
    section("Worktree")(
      md"""
`open` takes an optional `worktree` object with `branch` and `base`. Terret, not the session, runs
`git worktree add` and then confines the session to the new directory. Its path is
`<checkout-root>/<repo>/<branch-with-slashes-replaced>`, where `<checkout-root>` is
`terret.worktreeRoot` and branch slashes become hyphens. With `/srv/terret-worktrees` as the
checkout root, `fix/sandbox` in the `terret` repository opens `/srv/terret-worktrees/terret/fix-sandbox`.

    {"workspace":"/src/early-effect/terret","allow":["ReadWorkspace","WriteWorkspace"],"worktree":{"branch":"fix/sandbox","base":"main"}}

- The source repository must resolve strictly inside `terret.root`. The linked checkout must
  resolve strictly inside `terret.worktreeRoot`. A project root is required to create a worktree or
  admit a session in one under the checkout root.
- `branch` and `base` must be git ref names. A leading `-`, `..`, and control characters are refused.
- `main`, `master`, `HEAD`, and the repository's default branch are refused as the new branch. The
  base may be that default. Terret does not move the main checkout.
- An existing path or branch is refused unless the managed path is already this repository's
  worktree for that branch. A second open can reuse that managed checkout, not an old sibling
  worktree next to the repository.
- Hosted Git disables hooks and fsmonitor and ignores system and global Git configuration. It
  refuses repository filters, includes, and worktree redirects. The session's Git writes stay
  within the linked-worktree grant on the [Ceiling](ceiling.html) page.
- Every open reports the selected path in `workspace`.

### Removal

`remove_worktree` is MCP only. It takes `repository`, the absolute path of the source checkout,
and `workspace`, the absolute path of the linked checkout. `force` is an optional boolean and
defaults to `false`.

    {"repository":"/src/early-effect/terret","workspace":"/srv/terret-worktrees/terret/fix-sandbox"}

Terret verifies that the source is inside `terret.root`, that the target is inside
`terret.worktreeRoot`, and that the source repository owns the linked checkout. It always refuses
the main checkout and old sibling worktrees. Clean-only removal requires Git to report a clean
checkout with no untracked or ignored files and no hidden or submodule index entries. `force`
permits removing dirty files. Active workspace use, live terminals, Git locks, and nested Git
checkouts always block removal. Terret retires idle sessions on that checkout and forgets their
saved resume entries before asking Git to remove it. Those sessions stay retired if Git refuses
the final removal. Terret keeps the branch and prunes stale registration metadata across the
source repository after removal. `PruneFailed` means the checkout was removed and pruning failed.
`AddIncomplete` means Git may have left a partial checkout or a new branch. Inspect both before
retrying.
"""
    ),
    md"""
## Grants

`terret.gh` is empty unless set. `read` and `write` are separate grants. `write` does not grant
read.

- `read` lists and views pull requests, issues, checks, and workflow runs.
- `write` creates and comments, merges when the caller names a method, and pushes with `gh_push`.
- A missing grant is `GhDenied` and names that grant, for example `pr list needs a gh read grant in
  terret.gh`.

A harness session can use the same operations with no `session` argument. Terret declares them
under the server name `terret-github`. A same-pipe transport the agent advertised is used first
(`mcp/message`, then Grok's `x.ai/mcp/sdk_call`), because it needs no listener. Otherwise the
declaration is streamable HTTP on `terret.sessionGh.port`, with one `Authorization: Bearer` header.
The bearer is unguessable, one per session, and sent again on `session/load`. A settled turn keeps
it. Idle expiry drops that agent process and its bearer. The session stays settled, so `run`,
resume, and the gh jobs still work, and the next process gets a fresh bearer. `close` revokes the
bearer and marks the session closed. `terret.sessions.retireAfter` does the same after a quiet
period. The ending is stored on the session row, so a later process still refuses `run`, resume,
and gh. The harness releases its continuation after the child stops. `status`, `export`,
and `follow` stay readable in the process that ended the session. It is not a command environment, a file, or a session-home value.
Legacy SSE without streamable HTTP fails the open and is not a third server. The session sees a
tool only where `open.allow` (`GitHubRead` or `GitHubWrite`) and `terret.gh` both allow it.
A permission request for `terret-github` is decided by those same two grants. `terret.mcp` does
not apply, and a workspace `.mcp.json` must not define that server. `write` still does not
include `read`. Host jobs stay gated only by `terret.gh` and still take a
session id. `gh` runs on terret's side. dsh does not declare this server.

`list_sessions` lists the sessions this process holds, with turn state, workspace, git origin when
it can be read, created time, last-activity time, and closure. `close` ends one session for good.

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
| `list_sessions` | | List sessions this process holds, so a stale one is easy to spot. |
| `close` | | Revoke the bearer and refuse later work. Status, export, and follow stay readable. |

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
              "inspect",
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
              "list_sessions",
              "close",
              "models",
              "upsert_alias",
              "delete_alias",
              "register_alias",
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
