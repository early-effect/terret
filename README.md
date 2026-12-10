# Terret

Terret gives a coding host a typed way to run work on your machine while you set the limits on what that work can do. The host can open a workspace, start a turn, and follow its progress through MCP. Terret adapts those same jobs to Grok Build or dsh.

[Documentation](https://www.earlyeffect.rocks/terret/) · [CI](https://github.com/early-effect/terret/actions/workflows/ci.yml)

## Typed code mode

The host drives typed Scala jobs such as `open`, `run`, and `status`, plus native tools such as `remove_worktree`. Terret exposes their input and result schemas through MCP. For downstream tools, `find` searches the configured `.mcp.json` catalog for granted matches. `call` takes an explicit server and tool name plus a JSON object as text, and checks the grant again before dispatch. Dispatch is deterministic: the host names the target and policy decides whether it is granted. Search ranking and tool results can vary. [See the job and tool contracts](https://www.earlyeffect.rocks/terret/jobs.html#code-mode).

## Secure local execution

- **A server-set ceiling.** The default `Closed` policy grants workspace reads only. With `RunCommands` granted, Terret confines the Grok ACP commands it launches at the OS level, with writes and network separately gated. macOS Seatbelt denies reads and writes to protected personal folders such as Desktop, Documents, and Downloads by default; explicit workspace and root grants can restore scoped access subject to macOS controls. The Grok process itself runs outside this shell sandbox. [Permission ceiling](https://www.earlyeffect.rocks/terret/ceiling.html) · [Sandbox rules](https://www.earlyeffect.rocks/terret/security.html#sandbox)
- **Out-of-band approval.** With `terret.passkey.mcpStepUp = true` (default `false`), mutating MCP tools require a fresh passkey assertion. With a watch listener and a compatible passkey origin configured, a headless HTTP MCP call can wait while the signed-in owner reviews it and approves that one call with a passkey, such as Touch ID on a supported Mac. Watch steering, additional passkey enrollment, and mutating HTTP job routes require a fresh assertion independently of the flag. [Watch approvals and enrollment](https://www.earlyeffect.rocks/terret/watch.html#mcp-approvals) · [Step-up contract](https://www.earlyeffect.rocks/terret/security.html#mcp-passkey-step-up)
- **GitHub credentials stay with the service.** Terret runs the granted GitHub jobs with the service token outside the session sandbox. GitHub read and write grants are separate and both are off by default. [GitHub security contract](https://www.earlyeffect.rocks/terret/security.html#github-credentials)

## Sessions and models

`open` can create a linked Git checkout under `terret.worktreeRoot`; `remove_worktree` removes a managed checkout and keeps the branch. A turn ends in `Settled` and can take another run. `close` ends the session: the bearer is revoked and later work is refused, while status, export, and follow stay readable. `list_sessions` shows state, workspace, origin, created time, and last activity so a stale session is easy to spot. `terret.sessions.retireAfter` retires a quiet session after 7 days unless set to `off`. Sessions stream events, and compatible MCP Apps hosts can show a Scala.js session card and subscribe to live state. The card can cancel the open turn. That call is not offered to the model. With `SpawnSubagents` granted, a helper stays inside its parent session's confinement.

An alias in the state directory is a picker name on `/v1`: `sol`, `drive/sol`, and `drive/run/sol` are one row. The secret stays in `credentials.json`. The models app and the watch page save and delete aliases, and those calls do not ask for a passkey. `register_alias` records a token command and an alias that names it, and that call stores no secret. [Picker names](https://www.earlyeffect.rocks/terret/config.html#picker-names)

Grok Build is the default adapter. Local Grok launches can select a model from your Grok config, including a model served at a local endpoint or a Bedrock provider configured with an SSO credential helper. [Model configuration](https://www.earlyeffect.rocks/terret/config.html#models-and-supervisor)

## Quick start

Set an [HTTP key source](https://www.earlyeffect.rocks/terret/config.html#key), then run from this repository:

```sh
./histos run app
```

Point your host at `http://127.0.0.1:8080/mcp` with the configured key in the `x-terret-key` header. The [hosts page](https://www.earlyeffect.rocks/terret/hosts.html) has the Cursor, Claude Code, Grok Build, and Grok Bot snippets. Terret reads `~/.config/terret/terret.conf` at startup. See the [config page](https://www.earlyeffect.rocks/terret/config.html) for the full file and restart instructions, or the [docs site](https://www.earlyeffect.rocks/terret/) for the latest stable install coordinates.

Histos uses solve mode for this checkout. It resolves floating `-SNAPSHOT` dependencies from Sonatype's Maven snapshots repository, so a fresh build can pick up newer artifacts without a source change.

## How it works

```mermaid
flowchart LR
  host[MCP host] --> mcp[MCP inbound]
  mcp --> core[terret core]
  core --> adapter[adapter]
  adapter --> harness[harness]
  adapter -.-> sandbox[Grok ACP command sandbox]
```

## Learn more

- [Docs site](https://www.earlyeffect.rocks/terret/): attach a host, jobs, the watch page, [events](https://www.earlyeffect.rocks/terret/events.html), the permission ceiling, config, and operations
- [DESIGN.md](DESIGN.md): decisions
- [ROADMAP.md](ROADMAP.md): which phase is open
- [LICENSE](LICENSE): Apache License 2.0
