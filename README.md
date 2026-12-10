# Terret

Terret sits on your machine between a coding host and a coding harness. A **host** is the program you talk to. A **harness** is the agent that does the work. A **session** is one workspace Terret has opened. A **turn** is one prompt in that session, until it settles.

[Documentation](https://www.earlyeffect.rocks/terret/) · [CI](https://github.com/early-effect/terret/actions/workflows/ci.yml)

## One turn

The host opens a workspace, sends a prompt, and follows the turn. You set the ceiling. Terret drops anything the host asked for that the ceiling does not allow.

```mermaid
flowchart LR
  host[Host] --> terret[Terret]
  terret --> adapter[Adapter]
  adapter --> harness[Harness]
```

The guide walks that path with a picture and an example for each idea: [attach a host](https://www.earlyeffect.rocks/terret/attach.html), [one open and one run](https://www.earlyeffect.rocks/terret/jobs.html), [the ceiling](https://www.earlyeffect.rocks/terret/ceiling.html), [aliases](https://www.earlyeffect.rocks/terret/models.html), and [the watch page](https://www.earlyeffect.rocks/terret/watch.html).

## Quick start

Set an [HTTP key](https://www.earlyeffect.rocks/terret/config.html#key), then run from this repository:

```sh
./histos run app
```

That process listens on `http://127.0.0.1:8080/mcp`. When the watch listener starts, it prints the page URL, by default `http://127.0.0.1:8081/watch`. The Models view there lists the Bedrock models one SSO role can invoke, and Sign in refreshes that role's session. Set `terret.cloudflare.command`, `terret.cloudflare.config`, and `terret.cloudflare.name` together and the same process starts cloudflared. A missing field fails startup.

Point the host at `http://127.0.0.1:8080/mcp` and send the key in the `x-terret-key` header. The [hosts page](https://www.earlyeffect.rocks/terret/hosts.html) has the Cursor, Claude Code, Grok Build, and Grok Bot snippets. Terret reads `~/.config/terret/terret.conf` at startup.

Histos uses solve mode for this checkout. It resolves floating `-SNAPSHOT` dependencies from Sonatype's Maven snapshots repository, so a fresh build can pick up newer artifacts without a source change.

## Learn more

- [Docs site](https://www.earlyeffect.rocks/terret/)
- [DESIGN.md](DESIGN.md): decisions
- [ROADMAP.md](ROADMAP.md): which phase is open
- [LICENSE](LICENSE): Apache License 2.0
