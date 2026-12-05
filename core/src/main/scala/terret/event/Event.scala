package terret.event

import zio.Chunk

import java.time.Instant

sealed trait Event

object Event:
  sealed trait Output extends Event

  final case class Assistant(text: String)                                                         extends Output
  final case class Thought(text: String)                                                           extends Output
  final case class ToolStarted(call: ToolCall)                                                     extends Output
  final case class ToolUpdated(call: ToolCall)                                                     extends Output
  final case class Plan(steps: Chunk[PlanStep])                                                    extends Output
  final case class Refused(callId: String, name: String, reason: String)                           extends Output
  final case class SandboxDenied(callId: String, operation: String, path: String, command: String) extends Output
  final case class Stalled(summary: String, at: Instant)                                           extends Output
  final case class Progress(summary: String, at: Instant)                                          extends Output

  final case class TurnFinished(outcome: TurnOutcome)                                                  extends Event
  final case class SteerQueued(actor: String, item: String, text: String, at: Instant)                 extends Event
  final case class SteerSent(actor: String, text: String, at: Instant)                                 extends Event
  final case class TurnCancelled(actor: String, at: Instant)                                           extends Event
  final case class SessionResumed(actor: String, at: Instant)                                          extends Event
  final case class SessionOpened(actor: String, workspace: String, model: Option[String], at: Instant) extends Event
  final case class Pushed(branch: String, sha: String)                                                 extends Event
end Event
