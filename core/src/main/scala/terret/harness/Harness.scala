package terret.harness

import terret.event.Event
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy, SessionTools}
import terret.prompt.Prompt
import terret.session.{SessionId, SessionRow}
import terret.transcript.{Entry, Page, Transcript}
import terret.workspace.Workspace
import scala.annotation.unused

import zio.stream.ZStream
import zio.{IO, Scope, UIO, ZIO}

trait Harness:
  def open(
      workspace: Workspace,
      ceiling: Ceiling,
      policy: PermissionPolicy,
      model: Option[ModelKey] = None,
      tools: SessionTools = SessionTools.Unset,
  ): IO[HarnessFailure, SessionId]

  /** The private history identity needed to reopen a locally spawned Grok session. */
  def grokHistory(@unused session: SessionId): UIO[Option[java.util.UUID]] = ZIO.none

  /** Restore the saved session and its tool grant without starting a child. */
  def attach(@unused row: SessionRow, @unused policy: PermissionPolicy): IO[HarnessFailure, Unit] =
    ZIO.fail(HarnessFailure.Protocol(ProtocolFault.Incomplete))

  def prompt(id: SessionId, prompt: Prompt): ZStream[Any, HarnessFailure, Event]
  def resume(id: SessionId): ZStream[Any, HarnessFailure, Event]
  def transcript(id: SessionId): IO[HarnessFailure, Transcript]
  def follow(id: SessionId, after: Option[Long]): ZStream[Any, HarnessFailure, Entry]
  def page(id: SessionId, after: Option[Long]): IO[HarnessFailure, Page]

  /** Entries appended after this belong to `turn`. The id is the session epoch. */
  def markTurn(id: SessionId, turn: Long): UIO[Unit]
  def cancel(id: SessionId): IO[HarnessFailure, Unit]

  /** Append one event the harness did not produce. A session that is not open is left alone. */
  def note(id: SessionId, event: Event): UIO[Unit]

  /** An adapter can refuse retirement while a session resource still uses its checkout. */
  def checkRetirement(@unused id: SessionId): ZIO[Scope, HarnessFailure, Unit] = ZIO.unit

  /** Release one idle session's processes and forget it. Idempotent. */
  def retire(id: SessionId): UIO[Unit]

  /** Release every child this harness still owns. Idempotent. */
  def close: UIO[Unit]
end Harness
