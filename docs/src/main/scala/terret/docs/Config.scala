package terret.docs

import heddle.mcp.events.VerificationPolicy
import specular.*
import terret.app.{
  AccessConfig,
  AccessConfigError,
  KeyGate,
  KeySource,
  Listen,
  ProcessConfig,
  ProcessError,
  ProcessHarness,
  RootSetting,
  ServiceConfig,
  ServiceError,
  SupervisorChoice,
  WarpLocal,
}
import terret.config.CommandBudget
import terret.proc.PrivateDir
import terret.dsh.DshConfig
import terret.github.{GhAccess, GhCoordinates, GhGrant, GhGrantError}
import terret.mcp.{EventPolicy, EventPolicyError}
import terret.grok.{
  AbsPathError,
  AcpBind,
  GrokConfig,
  GrokTransport,
  McpGrant,
  McpGrantError,
  McpPolicy,
  NetworkGrantError,
  NetworkPolicy,
  RootPathError,
}
import zio.{Chunk, ConfigProvider, Duration, ZIO}
import zio.durationInt
import zio.test.*

import java.nio.file.Path

/** Process config. Listener, policy, and the selected harness are separate facts.
  */
object Config extends DocSpec:
  def doc = page("Config")(
    md"""
Settings are read once, when the process starts. There is no file watcher. Edit the file, then
restart.

The default file is `~/.config/terret/terret.conf`. That path is `user.home` joined with
`.config/terret/terret.conf`. A missing default file is empty, and the defaults below apply.
`--config <path>` or `TERRET_CONFIG` selects another file. An explicit path that is missing is a
startup error. A value of the wrong type is a startup error that names the key, including when an
environment variable sets that same key.

Environment variables override the file. The file overrides the defaults. A dotted key is the
environment variable: `terret.journal.limit` is `TERRET_JOURNAL_LIMIT`.

Paths in the file are absolute and normalized. A `~` is not expanded, in a value or in
`--config`. `~/work` is a relative path and is rejected. The launch script exports no `TERRET_*`
variables. It sets `PATH` and `JAVA_HOME`, then `exec`s terret. `examples/terret-serve` is that
script. `examples/terret.conf` is a filled-in file.

Nothing in this config is a secret. The events key is not a file value and not an environment
variable of the start script. `key.service` and `key.account` name the keychain item. Unset grants
stay denied: `mcp`, `network`, and `gh` are empty unless the file or the environment sets them.
`policy` defaults to `Closed`.

After a change, stop `./histos run app` and start it again. The new process reads the file and,
when the watch listener binds, prints `http://127.0.0.1:8081/watch` unless `watch.port` is set.
`./histos run app -- restart` is the in-process supervisor. With `supervisor` left at `none` it
does not call launchd.

```hocon
terret {
  listen = http
  host = "127.0.0.1"
  port = 8080
  harness = grok
  policy = Closed
  allow = ""
  # root = "/absolute/projects"
  # worktreeRoot = "/absolute/terret-worktrees"
  readRoots = ""
  writeRoots = ""
  mcp = ""
  network = ""
  gh = ""
  # github.repo = "owner/name"
  # key.service = "keychain-service"
  # key.account = "keychain-account"
  events {
    verification = Skip
    floor = "1 minute"
    default = "2 hours"
    cap = "24 hours"
  }
  journal {
    limit = 4096
  }
  # grok.config = "/absolute/home/.grok/config.toml"
  grok.idleTimeout = "15 minutes"
  passkey {
    rpId = localhost
    origins = ""
    userVerification = required
    mcpStepUp = false
    approvalTimeout = 120 seconds
    # file = "/absolute/passkeys.json"
  }
  # sessions.retireAfter = "7 days"
  supervisor = none
}
```

## Listen and harness

| Key | Env | Default | Meaning |
| --- | --- | --- | --- |
| `listen` | `TERRET_LISTEN` | `http` | `http` or `stdio`. |
| `host` | `TERRET_HOST` | `127.0.0.1` | HTTP bind host. |
| `port` | `TERRET_PORT` | `8080` | HTTP bind port. |
| `sessionGh.port` | `TERRET_SESSIONGH_PORT` | unset | Loopback port for session GitHub HTTP. Unset means that listener does not start. It is not the main listen port. The host is `127.0.0.1` and is not configurable. |
| `sessions.retireAfter` | `TERRET_SESSIONS_RETIREAFTER` | `7 days` | How long a session with no run, resume, or gh call may sit before it is retired. `off` disables the sweep. Any other value is a positive finite duration, for example `12 hours`. Invalid values fail startup. A running turn is not retired. Retirement revokes the bearer. Status, export, and follow stay readable. The sweep wakes about once a minute. |
| `harness` | `TERRET_HARNESS` | `grok` | `grok` or `dsh`. |
| `command` | `TERRET_COMMAND` | the harness name | An unset command follows the harness. |
| `profile` | `TERRET_PROFILE` | `headless` on dsh | Belongs to dsh. A profile on grok is rejected. |
| `transport` | `TERRET_TRANSPORT` | see below | `Cli`, `AcpStdio`, or `AcpWebSocket`. Belongs to grok. Setting it on dsh is rejected. |
| `approval` | `TERRET_APPROVAL` | `Ask` | `Ask` or `Always`. Belongs to grok. |
| `bindHost`, `bindPort`, `bindSecret` | | unset | A socket transport needs all three. Bind fields on any other transport are rejected. The packaged process does not spawn `grok agent serve`. It connects to a serve the user already started. |

Under `Closed` or `Clamp`, an omitted transport is `AcpStdio`, and an explicit `Cli` is rejected.
`Inherit` keeps `Cli`. `Ask` is the default.

An empty version is rejected. A relative root is rejected.

## Policy and roots

| Key | Env | Default | Meaning |
| --- | --- | --- | --- |
| `policy` | `TERRET_POLICY` | `Closed` | `Closed`, `Inherit`, or `Clamp`. |
| `allow` | `TERRET_ALLOW` | empty | Permission names for `Clamp`: `ReadWorkspace`, `WriteWorkspace`, `RunCommands`, `Network`, `SpawnSubagents`, `GitHubRead`, `GitHubWrite`. `Closed` and `Inherit` ignore `allow`. |
| `root` | `TERRET_ROOT` | unset | Absolute project root. Required to create, remove, or open a session in a managed worktree. |
| `worktreeRoot` | `TERRET_WORKTREEROOT` | `java.io.tmpdir` joined with `terret-worktrees` | Absolute checkout root for managed worktrees. It is not a read or write grant. |
| `readRoots` | `TERRET_READROOTS` | empty | Comma-separated absolute paths granted for reads besides the session workspace. Every write root is included. |
| `writeRoots` | `TERRET_WRITEROOTS` | empty | Comma-separated absolute paths granted for writes besides the session workspace. Each one is readable. |

The project and checkout roots must be disjoint, both as configured and after resolving symlinks.
Neither can equal or contain the other. Choose a real checkout root under a trusted parent. On
POSIX systems its directories must belong to the service user and allow writes only by that user.
Startup rejects an invalid checkout root with an error that names `terret.worktreeRoot`. See
[Jobs](jobs.html) for checkout paths and removal.

A read root does not grant writes. A write root is always readable. When `RunCommands`
is granted, the shell cwd is the workspace. A command terret starts is confined to the workspace
and these roots: reads use the workspace, `readRoots`, and a directory that session's harness
created; writes use the workspace, `writeRoots`, and that directory only when `WriteWorkspace`
is granted. That directory is not a `writeRoots` entry. The [Security](security.html) page covers that
seatbelt and how a denial is reported.

A symlinked root grants both its configured path and its resolved target. For example, configuring
`/tmp` on macOS covers `/tmp` and `/private/tmp`. Terret resolves roots again for each operation.
Parent directories receive only the metadata and exact symlink reads needed for lookup; their
contents and sibling directories stay outside the grant.

Startup rejects a root that cannot be resolved or safely represented in the sandbox profile, and
the error names the root setting and path. An unset or wholly empty root list grants nothing.
An empty entry within a populated list, including a trailing comma, is an error. A root may name
a descendant that has yet to be created when its existing prefix can be resolved. Within a
symlink target, `..` is applied after preceding links resolve. Traversing `..` through a missing
prefix is rejected.

The session temp directory is not a config key and not an environment variable an operator or an
agent sets. Terret creates one directory per session, mode 0700, and removes it when the harness
scope closes. The agent process gets a different directory. `TMPDIR`, `TMP`, `TEMP`, and the
`-Djava.io.tmpdir` flag in `JDK_JAVA_OPTIONS` name the directory for that process. `JAVA_TOOL_OPTIONS`
is removed. A dsh spawn gets its own directory and that same environment. Supplying `TMPDIR` or
`JDK_JAVA_OPTIONS` does not replace terret's values. A
`-Djava.io.tmpdir` on the java command line is later and is accepted, because the seatbelt does not
grant that other path.

""",
    section("Grants")(
      md"""
| Key | Env | Default | Meaning |
| --- | --- | --- | --- |
| `mcp` | `TERRET_MCP` | empty | Opt-in grant for harness MCP calls. Empty denies them. `histos` grants every tool on that server. `histos:version` grants only `version`. An allowed server comes from the workspace `.mcp.json` and is passed on ACP `session/new`. `find` and `call` use that same grant. Empty returns no hits and hint `NoGrants`. A call also needs the server defined in `.mcp.json`. dsh stores the value and does not pass servers. |
| `network` | `TERRET_NETWORK` | empty | Host allowlist. Empty denies every host. `example.com` grants that host. dsh stores the value and does not apply it. |
| `gh` | `TERRET_GH` | empty | Grants `gh` operations on the session workspace. Empty denies them. `read` lists and views pull requests, issues, checks, and workflow runs. `write` creates and comments, merges when the caller names a method, and pushes the current branch with `gh_push`. `write` does not grant read. `read,write` grants both. A missing grant names itself. Host jobs are gated only by this key. A session tool also needs `GitHubRead` or `GitHubWrite` on that session. A permission request for `terret-github` uses this key and that session grant, not `terret.mcp`. Terret declares it on a same-pipe ACP transport when the agent advertises one, and otherwise as streamable HTTP on `sessionGh.port`. dsh does not apply it. |
| `github.repo` | `TERRET_GITHUB_REPO` | unset | Accepted as `owner/name` and not used. Gh tools target the session workspace `origin`, and only an `early-effect` repository is allowed. A missing origin or any other owner refuses the call. A value that is not `owner/name` is still rejected at startup. |

"""
    ),
    section("Passkey")(
      md"""
`terret.passkey.mcpStepUp` controls approval for MCP tools. It accepts `false`, `true`, or a policy
object. Mutating HTTP job routes, watch steering, and enrollment after the first passkey still
require fresh WebAuthn approval. Native passkey sign-in is unchanged. HTTP MCP calls without an
assertion wait in the `/watch`
approval queue when a watch listener and a compatible allowed origin are configured. The timeout
link uses `terret.watch.origin` when it is compatible. With Cloudflare Access, it can also use the
first compatible allowed origin in sorted order. Stdio and HTTP without an eligible watch listener
use inline challenges.

Enroll discoverable passkeys from `/watch`. The relying-party ID must be valid for the watch hostname
and match the credentials. `passkey.origins` must include the exact browser origin: scheme, host,
and port when present. See [Watch](watch.html) for enrollment and [Security](security.html) for
the challenge contract.

| Key | Env | Default | Meaning |
| --- | --- | --- | --- |
| `passkey.mcpStepUp` | `TERRET_PASSKEY_MCP_STEP_UP` | `false` | Boolean shorthand for `passkey.mcpStepUp.enabled`, with scoped reads, session grants, and classification disabled. The legacy environment variable also overrides a policy object's `enabled` field. |
| `passkey.approvalTimeout` | `TERRET_PASSKEY_APPROVAL_TIMEOUT` | `120 seconds` | How long an HTTP MCP call can wait for `/watch` approval. Accepts durations from 1 second through 5 minutes. The caller and any proxy also need enough time to keep the request open. |
| `passkey.rpId` | `TERRET_PASSKEY_RPID` | `localhost` | Lowercase WebAuthn relying-party domain or `localhost`. |
| `passkey.origins` | `TERRET_PASSKEY_ORIGINS` | empty | Comma-separated exact HTTPS origins or loopback HTTP origins. Each host must match or be a subdomain of the relying-party ID. Empty denies enrollment and every assertion. |
| `passkey.userVerification` | `TERRET_PASSKEY_USERVERIFICATION` | `required` | `required` or `preferred`, for enrollment and inline assertions. Queued approvals always require user verification. |
| `passkey.file` | `TERRET_PASSKEY_FILE` | unset | Absolute public credential file path. Terret loads it at startup and writes it after enrollment. Unset keeps the store in memory until the process exits. |

The structured policy lives under `terret.passkey.mcpStepUp`. For example:

```hocon
terret.root = "/absolute/project"
terret.mcp = "histos:version"
terret.passkey.mcpStepUp {
  enabled = true
  autoAllowReads = true
  approvedReadRoots = ["/absolute/project"]
  readOnlyCalls = [{ server = "histos", tool = "version" }]
  alwaysRequire = ["gh_pr_view"]
  sessionGrantTtl = 5 minutes
  classifier = disabled
}
```

| Policy key | Default | Meaning |
| --- | --- | --- |
| `enabled` | `false` | Enable MCP passkey authorization on HTTP and stdio. |
| `autoAllowReads` | `false` | Permit scoped read exceptions. `find` and `call` are bound to `terret.root`. |
| `approvedReadRoots` | `[]` | Explicit absolute directories for workspace-scoped `open` and GitHub reads. These are separate from sandbox `readRoots` and `writeRoots`. |
| `readOnlyCalls` | `[]` | Exact `{ server, tool }` declarations trusted as read-only for the configured `terret.root`. Each pair still needs its usual `terret.mcp` grant. |
| `alwaysRequire` | `[]` | MCP action names that always need a fresh assertion. Adds to the built-in fresh approval rules. |
| `sessionGrantTtl` | `0 seconds` | In-memory approval window for `run` on the same session. Accepts zero through one hour. |
| `classifier` | `disabled` | `disabled`, `rules`, or `grok`. `grok` runs deterministic rules before the model. |
| `classifierModel` | unset | Grok model key from the configured `terret.grok.config`. Omit to use the Grok default. |
| `classifierTimeout` | `3 seconds` | Classifier deadline, from 1 millisecond through 30 seconds. |

Startup checks approved directories and their symlink targets. `/`, home directories, and paths
that overlap protected personal directories are ineligible. Approved directories must already
exist. See [Security](security.html#mcp-passkey-step-up) for decision ordering and model inputs.
"""
    ),
    section("Key")(
      md"""
There is one key. Set one source, not both.

| Key | Env | Meaning |
| --- | --- | --- |
| `key.file` | `TERRET_KEY_FILE` | Absolute path of a mode 600 env file that sets `TERRET_KEY`. A relative path is rejected. |
| `key.service` | `TERRET_KEY_SERVICE` | Login keychain service name, used with `key.account`. Read with `security`. |
| `key.account` | `TERRET_KEY_ACCOUNT` | Login keychain account name, used with `key.service`. |

HTTP, including the local listener, refuses `/mcp` unless `x-terret-key` matches that key. The
same key is `Authorization: Bearer` on `/v1`. [Models](models.html#the-model-router) is that
router. The same match is the event subscriber's principal: `key:` plus the first 8 hex characters
of the SHA-256. A missing source on HTTP logs the error and exits non-zero. Stdio trusts the owner
of the pipe and does not serve `/v1`. `events/subscribe` on that pipe stays forbidden. The key is
not logged. `TERRET_KEY` in the process environment is not a source.
"""
    ),
    md"""
## Events, journal, and command timing

| Key | Env | Default | Meaning |
| --- | --- | --- | --- |
| `events.verification` | `TERRET_EVENTS_VERIFICATION` | `Skip` | `Skip` or `Required`. The caller is authenticated by `x-terret-key`. |
| `events.floor` | `TERRET_EVENTS_FLOOR` | 1 minute | Webhook TTL floor. A requested ttl below the floor is raised. |
| `events.default` | `TERRET_EVENTS_DEFAULT` | 2 hours | Used when a ttl is omitted. |
| `events.cap` | `TERRET_EVENTS_CAP` | 24 hours | A longer ttl, including an unbounded ttl, is the cap. |
| `journal.limit` | `TERRET_JOURNAL_LIMIT` | 4096 | How many events one session log keeps. Past that, the oldest entries drop and the indexes that remain do not move. Zero or a negative limit is rejected. |
| `command.timeout` | `TERRET_COMMAND_TIMEOUT` | 15 minutes | How long one sandboxed command may run. This kill timer is the real limit. A command still running then is killed, and `terminal/wait_for_exit` returns that timeout to the model. The watch check is a best-effort deny-list. Zero or a negative duration is rejected. |
| `command.stall` | `TERRET_COMMAND_STALL` | 10 minutes | How long a turn may go without new output before one `Stalled` milestone. A live terminal command does not emit one. Minimum: 1 millisecond. |
| `command.progress` | `TERRET_COMMAND_PROGRESS` | 5 minutes | How often a running turn may emit a `Progress` milestone. Minimum: 1 millisecond. |

All command durations and event TTLs must be finite and shorter than `Long.MaxValue` nanoseconds.
Event TTLs have a minimum of one millisecond.

""",
    section("Watch authentication")(
      md"""
| Key | Env | Default | Meaning |
| --- | --- | --- | --- |
| `watch.port` | `TERRET_WATCH_PORT` | 8081 | Watch listener port on `127.0.0.1`. Overrides `access.port`. Use a separate port from the local listener. |
| `watch.origin` | `TERRET_WATCH_ORIGIN` | unset | External browser origin, without a path or trailing slash. Required for native passkey and GitHub login. Use HTTPS or loopback HTTP for local use. |
| `watch.nativePasskey` | `TERRET_WATCH_NATIVEPASSKEY` | false | Enables native passkey sign-in. Set `passkey.file` and include `watch.origin` in `passkey.origins`. Set `passkey.rpId` to the relying-party domain (for example, `localhost`). |
| `githubAuth.clientId` | `TERRET_GITHUBAUTH_CLIENTID` | unset | GitHub OAuth App client ID. Set all three `githubAuth` keys together. |
| `githubAuth.clientSecret` | `TERRET_GITHUBAUTH_CLIENTSECRET` | unset | GitHub OAuth App client secret. Keep it out of source control. |
| `githubAuth.owner` | `TERRET_GITHUBAUTH_OWNER` | unset | The one permitted GitHub username, matched case-insensitively. |
| `access.team` | `TERRET_ACCESS_TEAM` | unset | Cloudflare Access team hostname such as `example.cloudflareaccess.com`. Set team, audience, and owner together. |
| `access.audience` | `TERRET_ACCESS_AUDIENCE` | unset | The Access application's audience tag. |
| `access.owner` | `TERRET_ACCESS_OWNER` | unset | The owner email in the Access JWT, matched case-insensitively. |
| `access.port` | `TERRET_ACCESS_PORT` | 8081 | Legacy port for Cloudflare Access deployments. `watch.port` takes precedence. |
| `cloudflare.command` | `TERRET_CLOUDFLARE_COMMAND` | unset | Absolute path of the cloudflared binary. Set `command`, `config`, and `name` together. |
| `cloudflare.config` | `TERRET_CLOUDFLARE_CONFIG` | unset | Absolute path of the cloudflared config file. |
| `cloudflare.name` | `TERRET_CLOUDFLARE_NAME` | unset | Tunnel name. One token, no spaces, and not a leading dash. |

Enable any one provider or any combination. With zero providers, Terret does not start a watch
listener. The local listener (default `127.0.0.1:8080`) never serves `/watch`. On both listeners,
`/mcp` requires `x-terret-key`. Set the GitHub OAuth App callback URL to `<watch.origin>/watch/github/callback`.
A reverse proxy must preserve the browser's `Host`, including any non-default port. See
[Operations](operations.html#watch-authentication) for setup and [Security](security.html) for
the verification rules.
"""
    ),
    section("Models and supervisor")(
      md"""
| Key | Env | Default | Meaning |
| --- | --- | --- | --- |
| `grok.config` | `TERRET_GROK_CONFIG` | `user.home` joined with `.grok/config.toml` | Source TOML for local Grok launches and model lookup. `[model.<name>]` tables name the models `open` may request. An empty path is rejected. A `~` written in the setting is literal. |
| `grok.idleTimeout` | `TERRET_GROK_IDLE_TIMEOUT` | `15 minutes` | Positive finite duration for an idle local ACP stdio process. For example, `30 seconds`. Invalid values fail startup. |
| `supervisor` | `TERRET_SUPERVISOR` | `none` | `launchd`, `foreground`, or `none`. `none` does not call a service manager. |
| `launchd.labels` | `TERRET_LAUNCHD_LABELS` | unset | Comma-separated launchd job labels. There is no built-in job label. `launchd` also needs `launchd.plistDir`. |
| `foreground.command` | | unset | One executable path for the `foreground` supervisor. |
| `pidFile` | | the default pid path | Written when the server starts. `subscriptions.json` is stored beside it. |
| `state` | `TERRET_STATE` | the pid file's directory | Absolute directory for `sessions.json` and the `grok-history/` directory. The state directory is mode 0700 and the index is mode 0600. The index holds the workspace, effective allow list, model, MCP grant, and isolated history identity. A bad row is skipped. |
| `restart.pace`, `restart.exit`, `restart.port`, `restart.listen` | | 250 ms, 20 s, 20 s, 2 min | Restart waits. |

For local `Cli` and `AcpStdio` launches, Terret decodes the source and writes a mode 0600
`config.toml` in a mode 0700 `GROK_HOME`. The [Jobs page](jobs.html) describes the local Grok
lifetime, the process-group launcher, and its system requirements. Model lookup reads the same typed schema.
Quote names with dots, for example `[model."grok-4.7-bedrock"]`. The catalog comes from
`[model.<name>]` tables. `[models].default` selects a default independently of catalog membership.

The generated config uses this allowlist:

- `[models]`: `default`, `default_reasoning_effort`, `allowed_models`, `disabled_models`,
  `hidden_models`, `extra_headers`, and the request settings below.
- `[model.<name>]`: `model`, `name`, `description`, `api_base_url`, `model_provider`,
  `context_window`, `context_windows`, `reasoning_efforts`, `reasoning_summary`, `vision`,
  `hidden`, and the request and connection settings below. `context_windows` is an array
  of integers. Each `reasoning_efforts` entry has a `value` and an optional `default` flag.
- Request settings: `temperature`, `top_p`, `max_completion_tokens`, `max_retries`,
  `inference_idle_timeout_secs`, `rate_limit_retry_threshold`, `subagent_rate_limit_max_attempts`,
  and `stream_tool_calls`.
- Connection settings on a model or `[model_providers.<name>]`: `api_backend`, `base_url`,
  `api_key`, `env_key`, `auth_provider`, `max_request_bytes`, `extra_headers`, `env_http_headers`,
  and `query_params`.
- `[auth_provider.<name>]`: a non-blank `command`, plus optional `args`, `token_ttl_secs`,
  and `timeout_secs`.

`model_provider` names an existing entry in `[model_providers]`. `auth_provider` on a model
or on a referenced model provider names an existing entry in `[auth_provider]`. Only referenced
providers are written. For a model served locally, point the model or its provider at that
endpoint using `api_base_url` or `base_url`, as appropriate. A Bedrock model provider can set
`base_url`, `api_backend`, and `auth_provider`; the credential helper can take its region and
SSO profile as `args`. Grok uses the configured endpoint and helper.
Terret drops unknown settings and all `mcp_servers` declarations. ACP receives the session's
granted servers separately.

The ZIO Config TOML 4.1.0 provider exposes leaf scalars as text and non-empty arrays as indexed
paths. The schema decodes those values to the expected types. For example, a quoted number and a
native TOML number can decode alike. Quoted dotted names stay single keys. Empty quoted keys,
trailing bracketed indices in names, and nested arrays are outside the supported input shape:
the provider can collapse them into other paths. Terret reserves the provider's U+FEFF path separator,
including its TOML Unicode escape spellings, throughout the source. Empty arrays use the
`<nil>` marker and empty tables use an empty string. These markers are indistinguishable from
identical scalar text. Use TOML tables and arrays for settings that take them; `env_key` also
accepts a single key as text.

`api_backend` accepts `chat_completions`, `responses`, and `messages`. `reasoning_summary` accepts
`none`, `auto`, `concise`, and `detailed`. Integer settings accept non-negative 64-bit values;
`temperature` and `top_p` must be finite. Supported settings are validated before provider
selection, including settings in unused providers.

An unreadable source, invalid TOML (including duplicate tables), or invalid data in supported
settings fails the load. Diagnostics omit source values and lines. Local launch warnings redact
dynamic keys in setting paths, for example `model.<name>.api_backend`. MCP catalog errors give
the configured file path and a fixed summary. The source file stays unchanged. When a regular
file or symlink named `auth.json` is in the same directory as `grok.config`, the private home's
`auth.json` is a symlink to that path. Terret does not read, copy, or log it, and it does not link
`mcp_credentials.json`. Any other directory entry of that name, or a missing one, leaves the link
out, so a launch with no cached credential still fails closed. An inherited `GROK_AUTH_PATH` stays
in the child environment and is not opened. Terret clears inherited `GROK_CONFIG`,
`GROK_CONFIG_PATH`, and `GROK_WORKSPACE_HOME`,
disables shared daemon mode, and turns off Grok's Claude and Cursor MCP compatibility imports for
local launches. For CLI and ACP stdio, `terret.state/grok-history/<id>/` is `GROK_HOME`. Idle
expiry and the end of a CLI turn close the child and leave that directory. An open session resumes
from it. `close` and `retireAfter` record the ending in `sessions.json`, and the harness releases
the continuation. A store that cannot be resumed is removed, with one log line, and the next `run`
is `BadResume` without spawning. `AcpWebSocket` uses the remote server's own configuration and does
not create a local home. See [Jobs](jobs.html) for the session lifecycle.

Restart and launchd install steps are on the [Operations](operations.html) page. Milestone and
activity events are on the [Events](events.html) page.
"""
    ),
    section("Picker names")(
      md"""
The alias catalog is not this file. `terret.conf` is process config, read once at startup.
`models.json` and `credentials.json` live in the state directory beside `sessions.json`. The
directory is mode 0700 and each file is mode 0600. A row names a credential. The secret is only
in `credentials.json`.

One alias is three picker names. `sol`, `drive/sol`, and `drive/run/sol` are the same row. An
unknown name is not forwarded. `sol` forwards the client's tools. `drive/sol` adds the read-only
jobs `find`, `status`, `export`, and `inspect`. `drive/run/sol` also offers `open` and `run`.
The `run` result names the session id. Chat Stop does not stop that turn. `cancel` does.

Leave the worker unset and the harness keeps its own model. A selected worker is the model key
`open` receives. A key the harness does not have fails and lists the known keys.

`ui://terret/models` and the watch page edit that same catalog. `models` mounts the app. Saving
and deleting an alias are app-only, so the model cannot write a key, and they do not ask for a
passkey. `register_alias` is the job an agent calls. `Define` records a token command and an alias
that names it. `Existing` names a provider that is already stored and does not change the command.
The call stores no secret. A saved key is only on a secret, and only when that secret exists.
The command's stdout is `{"access_token","expires_in"}`. Terret does not store that token.
See [Models](models.html).
"""
    ),
    exampleValue(ProcessConfig.local.harness).assert { harness =>
      assertTrue(harness == ProcessHarness.Grok(GrokConfig.stdio))
    },
    exampleValue(GrokConfig.stdio.transport).assert { transport =>
      assertTrue(transport == GrokTransport.AcpStdio)
    },
    exampleValue(GrokConfig.unbound).assert { grok =>
      assertTrue(
        grok.transport == GrokTransport.AcpWebSocket,
        grok.bind.isEmpty,
      )
    },
    exampleValue(
      AcpBind.make("127.0.0.1", 6767, "secret").map(GrokConfig.socket)
    ).assert { built =>
      assertTrue(built.map(_.transport) == Right(GrokTransport.AcpWebSocket))
    },
    exampleZIO(ProcessConfig.load(base.copy(listen = "stdio")).either.map(_.map(_.listen)))
      .assert { listen =>
        assertTrue(listen == Right(Listen.Stdio))
      },
    exampleZIO(ProcessConfig.load(base.copy(version = "")).either).assert { loaded =>
      assertTrue(loaded == Left(ProcessError.Version))
    },
    exampleZIO(ProcessConfig.load(base.copy(root = Some("work"))).either).assert { loaded =>
      assertTrue(
        loaded == Left(
          ProcessError.Root(RootSetting.Root, RootPathError.InvalidLiteral("work", AbsPathError.NotAbsolute))
        )
      )
    },
    exampleZIO(
      ProcessConfig.load(base.copy(transport = Some("AcpWebSocket"))).either
    ).assert { loaded =>
      assertTrue(loaded == Left(ProcessError.BindIncomplete))
    },
    exampleZIO(
      ProcessConfig
        .load(
          base.copy(
            harness = "dsh",
            command = None,
            profile = None,
            transport = None,
            approval = None,
          )
        )
        .either
        .map(_.map(_.harness))
    ).assert { harness =>
      assertTrue(harness == Right(ProcessHarness.Dsh(DshConfig.headless)))
    },
    exampleZIO(ProcessConfig.load(base.copy(profile = Some("headless"))).either)
      .assert { loaded =>
        assertTrue(loaded == Left(ProcessError.ProfileUnexpected))
      },
    exampleZIO(ProcessConfig.load(base.copy(harness = "dsh")).either).assert { loaded =>
      assertTrue(loaded == Left(ProcessError.GrokKeys))
    },
    exampleZIO(ProcessConfig.load(base.copy(transport = Some("Cli"))).either)
      .assert { loaded =>
        assertTrue(loaded == Left(ProcessError.CliAsk))
      },
    exampleZIO(ProcessConfig.load(base.copy(writeRoots = Some("work"))).either)
      .assert { loaded =>
        assertTrue(
          loaded == Left(
            ProcessError.Root(RootSetting.WriteRoots, RootPathError.InvalidLiteral("work", AbsPathError.NotAbsolute))
          )
        )
      },
    exampleZIO(ProcessConfig.load(base.copy(readRoots = Some("work"))).either)
      .assert { loaded =>
        assertTrue(
          loaded == Left(
            ProcessError.Root(RootSetting.ReadRoots, RootPathError.InvalidLiteral("work", AbsPathError.NotAbsolute))
          )
        )
      },
    exampleZIO(
      ZIO.scoped {
        for
          dir <- PrivateDir.scoped
          write = dir.resolve("write")
          config <- ProcessConfig.load(base.copy(writeRoots = Some(write.toString)))
        yield (config.readRoots.map(_.path), write)
      }
    ).assert { (roots, write) =>
      assertTrue(roots == Chunk(write))
    },
    exampleZIO(ProcessConfig.load(base.copy(root = Some("~/.grok"))).either).assert { loaded =>
      assertTrue(
        loaded == Left(
          ProcessError.Root(RootSetting.Root, RootPathError.InvalidLiteral("~/.grok", AbsPathError.NotAbsolute))
        )
      )
    },
    exampleZIO(
      ProcessConfig.load(base.copy(mcp = Some("histos:version"))).either.map(_.map(_.mcp))
    ).assert { policy =>
      assertTrue(
        policy == Right(
          McpPolicy(Chunk(McpGrant("histos", Some(Set("version")))))
        )
      )
    },
    exampleZIO(ProcessConfig.load(base.copy(mcp = Some("histos:"))).either).assert { loaded =>
      assertTrue(
        loaded == Left(
          ProcessError.McpGrant(McpGrantError.EmptyTool("histos"))
        )
      )
    },
    exampleZIO(
      ProcessConfig
        .load(base.copy(network = Some("example.com")))
        .either
        .map(_.map(_.network))
    ).assert { policy =>
      assertTrue(policy == Right(NetworkPolicy(Set("example.com"))))
    },
    exampleZIO(ProcessConfig.load(base.copy(network = Some("example.com,"))).either)
      .assert { loaded =>
        assertTrue(
          loaded == Left(
            ProcessError.NetworkGrant(NetworkGrantError.BadToken(""))
          )
        )
      },
    exampleZIO(ProcessConfig.load(base.copy(gh = Some("read"))).either.map(_.map(_.gh)))
      .assert { access =>
        assertTrue(access == Right(GhAccess(Set(GhGrant.Read))))
      },
    exampleZIO(ProcessConfig.load(base.copy(gh = Some("merge"))).either).assert { loaded =>
      assertTrue(
        loaded == Left(ProcessError.GhGrant(GhGrantError.BadToken("merge")))
      )
    },
    exampleZIO(ProcessConfig.load(base.copy(githubRepo = Some("early-effect/terret"))).either.map(_.map(_.github)))
      .assert { found =>
        assertTrue(found == Right(Some(GhCoordinates("early-effect", "terret"))))
      },
    exampleZIO(ProcessConfig.load(base.copy(githubRepo = Some("https://github.com/evil/other"))).either).assert {
      loaded =>
        assertTrue(loaded == Left(ProcessError.GhRepo))
    },
    exampleZIO(
      ProcessConfig
        .load(base.copy(grok = base.grok.copy(config = Some("/var/terret/grok.toml"))))
        .either
        .map(_.map(_.grokConfig))
    ).assert { path =>
      assertTrue(path == Right(java.nio.file.Path.of("/var/terret/grok.toml")))
    },
    exampleZIO(ProcessConfig.load(base.copy(grok = base.grok.copy(config = Some("")))).either).assert { loaded =>
      assertTrue(loaded == Left(ProcessError.GrokConfigPath))
    },
    exampleZIO {
      ZIO
        .config(ProcessConfig.raw)
        .mapError(ProcessError.Config(_))
        .flatMap(raw => ProcessConfig.load(raw))
        .withConfigProvider(
          ConfigProvider.fromMap(
            Map("terret.grok.config" -> "/var/terret/grok.toml")
          )
        )
    }.assert { config =>
      assertTrue(
        config.grokConfig == java.nio.file.Path.of("/var/terret/grok.toml")
      )
    },
    exampleZIO(ProcessConfig.load(base).either.map(_.map(_.events))).assert { events =>
      assertTrue(
        events == Right(EventPolicy.terret),
        EventPolicy.terret.verification == VerificationPolicy.Skip,
        EventPolicy.terret.floor == 1.minute,
        EventPolicy.terret.default == 2.hours,
        EventPolicy.terret.cap == 24.hours,
      )
    },
    exampleZIO {
      ZIO
        .config(ProcessConfig.raw)
        .mapError(ProcessError.Config(_))
        .flatMap(raw => ProcessConfig.load(raw))
        .withConfigProvider(
          ConfigProvider.fromMap(
            Map(
              "terret.events.verification" -> "Required",
              "terret.events.floor"        -> "2 minutes",
              "terret.events.default"      -> "10 minutes",
              "terret.events.cap"          -> "45 minutes",
            )
          )
        )
    }.assert { config =>
      assertTrue(
        config.events == EventPolicy(
          VerificationPolicy.Required,
          2.minutes,
          10.minutes,
          45.minutes,
        )
      )
    },
    exampleZIO(
      ProcessConfig
        .load(
          base.copy(
            eventVerification = "Required",
            eventFloor = 2.minutes,
            eventDefault = 10.minutes,
            eventCap = 45.minutes,
          )
        )
        .either
        .map(_.map(_.events))
    ).assert { events =>
      assertTrue(
        events == Right(
          EventPolicy(
            VerificationPolicy.Required,
            2.minutes,
            10.minutes,
            45.minutes,
          )
        )
      )
    },
    exampleZIO(ProcessConfig.load(base.copy(eventVerification = "Ask")).either)
      .assert { loaded =>
        assertTrue(
          loaded == Left(
            ProcessError.Events(EventPolicyError.Verification("Ask"))
          )
        )
      },
    exampleZIO(ProcessConfig.load(base.copy(eventFloor = 3.hours)).either).assert { loaded =>
      assertTrue(loaded == Left(ProcessError.Events(EventPolicyError.Order)))
    },
    exampleZIO(ProcessConfig.load(base.copy(eventCap = Duration.Zero)).either)
      .assert { loaded =>
        assertTrue(
          loaded == Left(ProcessError.Events(EventPolicyError.Duration("cap")))
        )
      },
    exampleZIO(ProcessConfig.load(base).either.map(_.map(_.key))).assert { key =>
      assertTrue(key == Right(None))
    },
    exampleZIO {
      ZIO
        .config(ProcessConfig.raw)
        .mapError(ProcessError.Config(_))
        .flatMap(raw => ProcessConfig.load(raw))
        .withConfigProvider(
          ConfigProvider.fromMap(
            Map("terret.key.file" -> "/var/terret/key.env")
          )
        )
    }.assert { config =>
      assertTrue(
        config.key == Some(KeySource.File(Path.of("/var/terret/key.env"))),
        !config.toString.contains("example-events-key"),
      )
    },
    exampleZIO {
      ZIO
        .config(ProcessConfig.raw)
        .mapError(ProcessError.Config(_))
        .flatMap(raw => ProcessConfig.load(raw))
        .withConfigProvider(
          ConfigProvider.fromMap(Map("terret.key.file" -> ""))
        )
    }.assert { config =>
      assertTrue(config.key.isEmpty)
    },
    exampleZIO {
      ZIO
        .config(ProcessConfig.raw)
        .mapError(ProcessError.Config(_))
        .flatMap(raw => ProcessConfig.load(raw))
        .withConfigProvider(
          ConfigProvider.fromMap(Map("TERRET_KEY" -> "example-events-key"))
        )
    }.assert { config =>
      assertTrue(
        config.key.isEmpty,
        !config.toString.contains("example-events-key"),
      )
    },
    exampleZIO(ProcessConfig.load(base.copy(keyFile = Some("key.env"))).either)
      .assert { loaded =>
        assertTrue(loaded == Left(ProcessError.KeyPath))
      },
    exampleZIO(
      ProcessConfig
        .load(
          base.copy(
            keyFile = Some("/var/terret/key.env"),
            keyService = Some("terret"),
            keyAccount = Some("mcp"),
          )
        )
        .either
    ).assert { loaded =>
      assertTrue(loaded == Left(ProcessError.KeyBoth))
    },
    exampleZIO(ProcessConfig.load(base.copy(keyService = Some("terret"))).either)
      .assert { loaded =>
        assertTrue(loaded == Left(ProcessError.KeyPair))
      },
    exampleValue(
      KeyGate.ready(Listen.Http(WarpLocal.Host, WarpLocal.Port), None)
    ).assert { ready =>
      assertTrue(ready == Left(ProcessError.KeyMissing))
    },
    exampleValue(KeyGate.ready(Listen.Stdio, None)).assert { ready =>
      assertTrue(ready == Right(None))
    },
    exampleValue(CommandBudget.default).assert { budget =>
      assertTrue(budget.command == 15.minutes, budget.stall == 10.minutes)
    },
    exampleZIO(ProcessConfig.load(base.copy(state = Some("/var/terret"))).either.map(_.map(_.state.map(_.toString))))
      .assert { state =>
        assertTrue(state == Right(Some("/var/terret")))
      },
    exampleZIO {
      ZIO
        .config(ProcessConfig.raw)
        .mapError(ProcessError.Config(_))
        .flatMap(raw => ProcessConfig.load(raw))
        .withConfigProvider(ConfigProvider.fromMap(Map("terret.state" -> "/var/terret")))
    }.assert { config =>
      assertTrue(config.state == Some(java.nio.file.Path.of("/var/terret")))
    },
    exampleZIO(ProcessConfig.load(base.copy(state = Some("relative"))).either).assert { loaded =>
      assertTrue(loaded == Left(ProcessError.State))
    },
    exampleZIO(ProcessConfig.load(base).either.map(_.map(_.journal.limit))).assert { limit =>
      assertTrue(limit == Right(4096))
    },
    exampleZIO(ProcessConfig.load(base.copy(journalLimit = 0)).either).assert { loaded =>
      assertTrue(
        loaded == Left(
          ProcessError.Journal(
            terret.transcript.JournalBoundError.NonPositive(0)
          )
        )
      )
    },
    exampleZIO(
      ProcessConfig
        .load(
          base.copy(accessTeam = Some("example.cloudflareaccess.com"))
        )
        .either
    ).assert { loaded =>
      assertTrue(
        loaded == Left(ProcessError.Access(AccessConfigError.Incomplete))
      )
    },
    exampleZIO(ProcessConfig.load(base.copy(accessPort = Some(8081))).either)
      .assert { loaded =>
        assertTrue(
          loaded == Left(ProcessError.Access(AccessConfigError.Incomplete))
        )
      },
    exampleZIO(
      ProcessConfig
        .load(
          base.copy(
            accessTeam = Some("example.cloudflareaccess.com"),
            accessAudience = Some("aud"),
          )
        )
        .either
    ).assert { loaded =>
      assertTrue(
        loaded == Left(ProcessError.Access(AccessConfigError.Incomplete))
      )
    },
    exampleZIO(
      ProcessConfig
        .load(
          base.copy(
            accessTeam = Some("example.cloudflareaccess.com"),
            accessAudience = Some("aud"),
            accessOwner = Some("not-an-email"),
          )
        )
        .either
    ).assert { loaded =>
      assertTrue(loaded == Left(ProcessError.Access(AccessConfigError.Owner)))
    },
    exampleZIO(
      ProcessConfig
        .load(
          base.copy(
            accessTeam = Some("example.cloudflareaccess.com"),
            accessAudience = Some("aud"),
            accessOwner = Some("owner@example.com"),
          )
        )
        .either
    ).assert { loaded =>
      assertTrue(
        loaded.map(_.access.map(_.audience.value)) == Right(Some("aud")),
        loaded.map(_.access.map(_.owner.value)) == Right(
          Some("owner@example.com")
        ),
        loaded.map(_.access.map(_.port)) == Right(Some(AccessConfig.TunnelPort)),
      )
    },
    exampleZIO(
      ProcessConfig
        .load(
          base.copy(
            accessTeam = Some("example.cloudflareaccess.com"),
            accessAudience = Some("aud"),
            accessOwner = Some("owner@example.com"),
            accessPort = Some(8080),
          )
        )
        .either
    ).assert { loaded =>
      assertTrue(
        loaded == Left(ProcessError.Access(AccessConfigError.SamePort(8080)))
      )
    },
    exampleValue(ServiceConfig.load(ServiceConfig.defaultRaw).map(_.supervisor))
      .assert { supervisor =>
        assertTrue(supervisor == Right(SupervisorChoice.None))
      },
    exampleValue(
      ServiceConfig.load(ServiceConfig.defaultRaw.copy(supervisor = "launchd"))
    ).assert { loaded =>
      assertTrue(loaded == Left(ServiceError.LabelsMissing))
    },
  )

  private val base: ProcessConfig.Raw = ProcessConfig.Raw(
    listen = "http",
    host = WarpLocal.Host,
    port = WarpLocal.Port,
    policy = "Closed",
    allow = "",
    root = None,
    version = ProcessConfig.local.version,
    harness = "grok",
    command = Some("grok"),
    profile = None,
    transport = Some("AcpStdio"),
    approval = Some("Ask"),
    bindHost = None,
    bindPort = None,
    bindSecret = None,
  )
end Config
