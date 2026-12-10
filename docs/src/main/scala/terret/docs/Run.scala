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
A **coding host** is the program you talk to: Cursor, Claude Code, Grok, or another client that
can call tools. **MCP** is the protocol that host uses to call those tools. Terret is the program
on your machine that receives the calls.

A **session** is one workspace Terret has opened for that host. A **turn** is one prompt inside
the session, from the moment you send it until it settles. A **harness** is the coding agent that
does the work. Grok Build is the usual harness. dsh is the other one. An **adapter** is the piece
of Terret that speaks that harness's protocol. You set the limits. The adapter enforces them.

```mermaid
flowchart LR
  host[Host] --> terret[Terret]
  terret --> adapter[Adapter]
  adapter --> harness[Harness]
  harness --> workspace[Workspace]
```

The path of one turn is short. The host asks Terret to open a workspace. Terret starts a session
and the harness. The host sends a prompt. That starts a turn. The host follows the turn until it
settles. A settled turn can take another prompt. Closing the session is separate: the session
stops accepting work.

```json
{"workspace":"/work/app","allow":["ReadWorkspace"]}
```

That is an `open`. The next call is a `run` with the session id `open` returned and the prompt
text. [Jobs](jobs.html) shows both calls. [Attach](attach.html) is how the host reaches Terret.

## What you can limit

The server's [ceiling](ceiling.html) is the cap on a session. With nothing else set, the cap is
workspace reads only. For shell commands Terret itself launches, the operating system enforces
the file and network grants. On a Mac, Seatbelt is that operating-system sandbox. It denies
protected personal folders such as Desktop and Documents unless a grant covers them. The Grok
process itself runs outside that sandbox.

A **step-up** is an extra approval for one mutating call. With a [watch](watch.html) page
configured, a headless host can wait while you approve that call in the browser with a passkey
(Touch ID on a supported Mac, or another enrolled key). The switch is
`terret.passkey.mcpStepUp`, and it defaults to off. Steering from the watch page, enrolling
another passkey, and mutating HTTP job routes ask for a fresh assertion whether or not that
switch is on. [Security](security.html#mcp-passkey-step-up) is the contract.

GitHub read and write are separate grants and both start off. Terret runs the GitHub jobs it
grants with the service token, outside the session sandbox.
[Security](security.html#github-credentials) covers that.

## Sessions and aliases

`open` can create a [managed Git checkout](jobs.html#worktree) for the session.
`remove_worktree` removes the checkout and keeps the branch. Hosts can follow
[session events](events.html). A host that supports MCP Apps can also show a
[read-only session card](watch.html#session-card).

An **alias** is a name for an upstream model. Point an OpenAI client at
`http://127.0.0.1:8080/v1` and send the configured key as `Authorization: Bearer`. The model is
a picker name. [Models](models.html#the-model-router) is that router, where the secret lives,
and the only auth cases a save or a registration can be.

Grok is the default harness: command `grok`, transport `AcpStdio`, approval `Ask`. **ACP** is
Grok's agent protocol. For a local Grok launch, `open` can select a model from your Grok config,
including a model on this machine or a Bedrock model that logs in through a helper command.
See [Models](config.html#models-and-supervisor). Set `terret.harness = dsh` for the dsh adapter.

Terret is named for the ring a rein passes through: a guide between the host and the harness.

## Quick start

Set an [HTTP key source](config.html#key), then run `./histos run app` from this repository.
That process listens on `http://127.0.0.1:8080/mcp`. When the watch listener starts, it prints
`http://127.0.0.1:<port>/watch` (port 8081 unless `watch.port` says otherwise). The Models view
lists the Bedrock models one SSO role can invoke, and Sign in refreshes that role's session.
Set `terret.cloudflare.command`, `terret.cloudflare.config`, and `terret.cloudflare.name` together
and the same process starts cloudflared. Leave all three unset and no tunnel starts.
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
