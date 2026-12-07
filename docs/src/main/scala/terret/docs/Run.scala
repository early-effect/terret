package terret.docs

import specular.*
import terret.app.{Command, Invocation, Listen, ProcessConfig, ProcessHarness, WarpLocal}
import terret.dsh.DshConfig
import terret.grok.GrokConfig
import zio.Chunk
import zio.test.*

/** Why Terret exists, how to run it, and the latest stable coordinate. */
object Run extends DocSpec:
  def doc = page("Terret")(
    md"""
Terret gives a coding host a typed way to run work on your machine while you set the limits on
what that work can do. The host opens a workspace, starts a turn, and follows its progress through
MCP. Terret runs those jobs through a Grok Build or dsh adapter.

## Typed code mode

The host drives jobs with named inputs and results, such as `open`, `run`, and `status`. Terret
implements those contracts as typed Scala endpoints and exposes native Scala tools such as
`remove_worktree`. For downstream MCP tools, `find` searches the catalog for granted matches.
`call` checks the grant again and dispatches to the server and tool the host names. Dispatch is
deterministic: the caller chooses the target, and server policy governs access.
Search ranking and downstream results can vary. See [Jobs and code mode](jobs.html#code-mode).

## Secure local execution

- The server's [permission ceiling](ceiling.html) starts at `Closed`: workspace reads only. For
  Grok ACP shell commands Terret launches, the OS sandbox enforces file and network grants. macOS
  Seatbelt [denies protected personal folders](security.html#protected-personal-directories) by
  default, with scoped exceptions for the workspace and configured roots. The Grok process itself
  runs outside the shell sandbox.
- A headless HTTP MCP client can wait for its owner to approve a mutating tool call out of band in
  [/watch](watch.html#mcp-approvals), using an enrolled passkey such as Touch ID on a supported Mac.
  This requires a configured watch listener, a compatible passkey origin, and
  `terret.passkey.mcpStepUp = true` (default `false`). Watch steering, additional passkey enrollment,
  and mutating HTTP job routes require a fresh assertion independently of that flag.
  See [Security](security.html#mcp-passkey-step-up).
- Terret runs granted [GitHub jobs](security.html#github-credentials) with the service token outside the
  session sandbox. GitHub read and write grants are separate and both are off by default.

## Sessions and models

`open` can create a [managed Git worktree](jobs.html#worktree) for the session, and
`remove_worktree` removes the checkout while keeping the branch. Hosts can follow
[session events](events.html), and compatible MCP Apps hosts can also display a
[read-only session card](watch.html#session-card) with live state.

Grok is the default harness: command `grok`, transport `AcpStdio`, approval `Ask`. For local
Grok launches, `open` can select a configured model, including a model at a local endpoint or a
Bedrock provider set up with an SSO credential helper. See [Models](config.html#models-and-supervisor).
Set `terret.harness = dsh` to select the dsh adapter.

Terret is named for the ring a rein passes through: a guide between the host and the harness.

## Quick start

Set an [HTTP key source](config.html#key), then run `./histos run app` from this repository.
Point the host at `http://127.0.0.1:8080/mcp` with the `x-terret-key` header.
[Attach](attach.html) explains how to connect, including the `stdio` listen mode.
[Hosts](hosts.html) is the file or command for Cursor, Claude Code, Grok Build, and Grok Bot.
[Config](config.html) lists the settings read at startup from `~/.config/terret/terret.conf`.

The coordinates are the latest stable, `<terret ship>`.

```scala
dep"rocks.earlyeffect::terret:<terret ship>"
dep"rocks.earlyeffect::terret-grok:<terret ship>"
dep"rocks.earlyeffect::terret-dsh:<terret ship>"
dep"rocks.earlyeffect::terret-mcp:<terret ship>"
dep"rocks.earlyeffect::terret-app:<terret ship>"
```
""",
    exampleValue(ProcessConfig.local).assert { config =>
      val url = config.listen match
        case http: Listen.Http => WarpLocal.url(http.host, http.port)
        case Listen.Stdio      => ""
      assertTrue(
        url == "http://127.0.0.1:8080/mcp",
        config.harness == ProcessHarness.Grok(GrokConfig.stdio),
        WarpLocal.File == ".warp/.mcp.json",
      )
    },
    exampleZIO(ProcessConfig.load(dsh).either.map(_.map(_.harness))).assert { harness =>
      assertTrue(harness == Right(ProcessHarness.Dsh(DshConfig.headless)))
    },
    exampleValue(Command.parse(Chunk.empty)).assert { parsed =>
      assertTrue(parsed == Right(Invocation(Command.Serve, None)))
    },
    exampleValue(Command.parse(Chunk("restart"))).assert { parsed =>
      assertTrue(parsed == Right(Invocation(Command.Restart, None)))
    },
  )

  private val dsh: ProcessConfig.Raw = ProcessConfig.Raw(
    listen = "http",
    host = WarpLocal.Host,
    port = WarpLocal.Port,
    policy = "Closed",
    allow = "",
    root = None,
    version = ProcessConfig.local.version,
    harness = "dsh",
    command = None,
    profile = None,
    transport = None,
    approval = None,
    bindHost = None,
    bindPort = None,
    bindSecret = None,
  )
end Run
