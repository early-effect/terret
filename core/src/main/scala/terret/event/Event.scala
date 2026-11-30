package terret.event

import zio.Chunk

import java.time.Instant

enum Event:
  case Assistant(text: String)
  case Thought(text: String)
  case ToolStarted(call: ToolCall)
  case ToolUpdated(call: ToolCall)
  case Plan(steps: Chunk[PlanStep])
  case Refused(callId: String, name: String, reason: String)

  /** A seatbelt denial for one command. `operation` is the verb (`read`, `write`), not the seatbelt token. */
  case SandboxDenied(callId: String, operation: String, path: String, command: String)
  case TurnFinished(outcome: TurnOutcome)
  case SteerQueued(actor: String, item: String, text: String, at: Instant)
  case SteerSent(actor: String, text: String, at: Instant)
  case TurnCancelled(actor: String, at: Instant)
  case SessionResumed(actor: String, at: Instant)
  case SessionOpened(actor: String, workspace: String, model: Option[String], at: Instant)
  case Pushed(branch: String, sha: String)

  /** The turn produced no new output for the stall window. `at` keeps each notice distinct. */
  case Stalled(summary: String, at: Instant)

  /** Tool calls since the previous progress notice. `at` keeps each notice distinct. The text names calls, not file
    * contents.
    */
  case Progress(summary: String, at: Instant)
end Event
