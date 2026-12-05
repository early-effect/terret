package terret.docs

import specular.*
import terret.dsh.{DshConfig, DshLine, DshNotice, Launch}
import terret.harness.HarnessOutcome
import terret.prompt.Prompt
import zio.Chunk
import zio.test.*

/** The headless dsh adapter. The process selects it with `harness`. */
object DshAdapter extends DocSpec:
  def doc = page("Dsh")(
    md"""
The dsh adapter speaks the headless `--json` projection. The command is `dsh --profile headless --json`,
and the task is one positional argument. The child environment is the session allowlist, with
`JAVA_TOOL_OPTIONS` removed and the temp variables pointed at a private directory for that spawn.
A `-Djava.io.tmpdir` on the java command line is later and is accepted. The first prompt omits
`--session-id`. The opening `session` event supplies a private DSH id, which the next prompt passes
back. Warm turns can continue within the same Terret process. DSH supports neither reattaching after
a Terret restart nor replaying provider history. Terret's retained event log remains available for
inspection while the session is loaded.

`text` is an assistant event. `thinking` is a thought. `tool_call` starts a tool and `tool_result`
updates it. A `turn_end` status carries `reason.kind`. `completed` finishes the turn, `aborted`
cancels it, and `blocked` is a refusal. Any other kind fails the turn. The error payload is not
control. An `error` event fails the turn and ends the stream without `final`. `final` is the runner's
answer and does not add a second assistant event. A `turn_end` or an `error` event decides the turn,
so the process exit code is not a second failure.

Select this adapter with `terret.harness = dsh` and explicitly trust its execution with
`terret.policy = Inherit`. The session must request an unrestricted ceiling and use the DSH profile's
default model and tools. DSH rejects restricted ceilings, pinned models, and explicit session tool
grants before launching the child. A task whose text is a single `-` is reserved for CLI stdin and
is rejected.
""",
    exampleValue(Launch.argv(DshConfig.headless, Prompt("run the tests"), None).rendered).assert { argv =>
      assertTrue(argv == Chunk("dsh", "--profile", "headless", "--json", "run the tests"))
    },
    exampleValue(Launch.argv(DshConfig.headless, Prompt("continue"), Some("session-1")).rendered).assert { argv =>
      assertTrue(
        argv == Chunk("dsh", "--profile", "headless", "--json", "--session-id", "session-1", "continue")
      )
    },
    exampleValue(
      DshLine.parse("""{"type":"status","phase":"turn_end","turn":1,"reason":{"kind":"completed"}}""")
    ).assert { parsed =>
      assertTrue(parsed == Right(DshNotice.Turn(HarnessOutcome.Completed)))
    },
  )
