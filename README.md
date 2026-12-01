# Terret

Terret is the ring a rein passes through: an MCP server that lets coding hosts drive harnesses such as Grok Build and dsh, with a deny-by-default permission ceiling and confined commands.

The name is from the rings on a harness that the reins pass through, the way a heddle is a guide on a loom. It is not the host, and it is not the harness.

[Documentation](https://www.earlyeffect.rocks/terret/) · [CI](https://github.com/early-effect/terret/actions/workflows/ci.yml)

## Why

- Hosts speak MCP. Harnesses do not. Terret takes MCP in and talks to the harness through an adapter, so the core stays harness-agnostic.
- Sessions, a permission ceiling, streamed events, and confined commands are built in.
- Hosts that support MCP Apps get a read-only Scala.js session card from `open`. Compatible hosts can subscribe to live session state. The card never calls tools.
- The Cloudflare Access owner can enroll a first passkey directly in `/watch`. Additional enrollment, watch steering, and mutating HTTP job routes require a fresh assertion from an enrolled passkey. Mutating MCP tools require one only with `terret.passkey.mcpStepUp = true` (default `false`). See [watch enrollment and approval](https://www.earlyeffect.rocks/terret/watch.html) and [MCP step-up](https://www.earlyeffect.rocks/terret/security.html).
- `SpawnSubagents` on `open` lets that session start a helper. The helper keeps the session's confinement. The [ceiling page](https://www.earlyeffect.rocks/terret/ceiling.html) is the contract.
- `open` can create a linked Git checkout under `terret.worktreeRoot` and confine the session to it. `remove_worktree` removes a managed checkout without deleting its branch.
- A session command may read the system TLS config (`/etc/ssl`) and nothing else under `/etc`.
- Grok Build and dsh ship as adapters. The process defaults to Grok.

## Quick start

The install coordinate is the latest stable. From this repository:

```sh
./histos run app
```

That listens on `http://127.0.0.1:8080/mcp`. Point a host at that URL with the `x-terret-key` header. Settings are read once from `~/.config/terret/terret.conf`. The [config page](https://www.earlyeffect.rocks/terret/config.html) has the file, the restart command, and every key.

Histos uses solve mode for this checkout. It resolves floating `-SNAPSHOT` dependencies from Sonatype's Maven snapshots repository, so a fresh build can pick up newer artifacts without a source change.

## How it works

```mermaid
flowchart LR
  host[MCP host] --> mcp[MCP inbound]
  mcp --> core[terret core]
  core --> adapter[adapter]
  adapter --> harness[harness]
  core -.-> sandbox[command sandbox]
```

## Learn more

- [Docs site](https://www.earlyeffect.rocks/terret/): attach a host, jobs, the watch page, [events](https://www.earlyeffect.rocks/terret/events.html), the permission ceiling, config, and operations
- [DESIGN.md](DESIGN.md): decisions
- [ROADMAP.md](ROADMAP.md): which phase is open
- [LICENSE](LICENSE): Apache License 2.0
