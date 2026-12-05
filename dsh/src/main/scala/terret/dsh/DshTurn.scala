package terret.dsh

import heddle.LinePipe
import terret.event.{CallId, Event, ToolCall, ToolName}
import terret.harness.{HarnessFailure, HarnessOutcome, ProtocolFault, TurnOutput}
import zio.json.ast.Json
import zio.{IO, Ref, UIO, ZIO}

private[dsh] object DshTurn:
  def run(
      stdout: LinePipe,
      exit: IO[HarnessFailure, Int],
      remote: Ref[Option[String]],
      output: TurnOutput,
  ): IO[HarnessFailure, HarnessOutcome] =
    Ref.make(Option.empty[Event.Output]).flatMap { pending =>
      def emit(event: Event.Output): UIO[Unit] =
        pending
          .modify { previous =>
            (previous, event) match
              case (Some(Event.Assistant(left)), Event.Assistant(right)) => (Nil, Some(Event.Assistant(left + right)))
              case (Some(Event.Thought(left)), Event.Thought(right))     => (Nil, Some(Event.Thought(left + right)))
              case (_, text @ (_: Event.Assistant | _: Event.Thought))   => (previous.toList, Some(text))
              case _                                                     => (previous.toList :+ event, None)
          }
          .flatMap(ZIO.foreachDiscard(_)(output.emit))
          .uninterruptible

      def read(state: State): IO[HarnessFailure, HarnessOutcome] =
        stdout.readLine.mapError(_ => incomplete).flatMap {
          case None       => state.outcome.fold(exit.flatMap(failed))(ZIO.succeed(_))
          case Some(line) =>
            ZIO.fromEither(DshLine.parse(line)).mapError(HarnessFailure.Protocol(_)).flatMap {
              case DshNotice.Skip              => read(state)
              case DshNotice.Session(id)       => adopt(remote, id) *> read(state)
              case DshNotice.Thought(text)     => emit(Event.Thought(text)) *> read(state)
              case DshNotice.Assistant(text)   => emit(Event.Assistant(text)) *> read(state)
              case DshNotice.ToolStarted(call) =>
                emit(Event.ToolStarted(call)) *> read(state.copy(names = state.names.updated(call.id.value, call.name)))
              case DshNotice.ToolResult(id, status, result) =>
                ZIO.foreachDiscard(toolUpdate(state, id, status, result))(emit) *> read(state)
              case DshNotice.Turn(outcome) => read(state.copy(outcome = Some(outcome)))
              case DshNotice.Final(_)      => state.outcome.fold(read(state))(ZIO.succeed(_))
              case DshNotice.Failed        => ZIO.succeed(HarnessOutcome.Failed(incomplete))
            }
        }

      read(State(Map.empty, None)).ensuring(pending.getAndSet(None).flatMap(ZIO.foreachDiscard(_)(output.emit)))
    }

  private val incomplete = HarnessFailure.Protocol(ProtocolFault.Incomplete)

  private def adopt(remote: Ref[Option[String]], id: String): IO[HarnessFailure, Unit] =
    remote
      .modify {
        case current @ Some(have) if have != id => (false, current)
        case _                                  => (true, Some(id))
      }
      .flatMap { matched =>
        ZIO.fail(HarnessFailure.Protocol(ProtocolFault.Malformed)).unless(matched).unit
      }

  private def toolUpdate(state: State, id: String, status: String, result: String): Option[Event.ToolUpdated] =
    for
      name   <- state.names.get(id)
      callId <- CallId.from(id).toOption
    yield Event.ToolUpdated(
      ToolCall(callId, name, Json.Obj("status" -> Json.Str(status), "result" -> Json.Str(result)))
    )

  private def failed(code: Int): IO[HarnessFailure, Nothing] =
    ZIO.fail(if code == 0 then incomplete else HarnessFailure.Exited(code))

  private final case class State(names: Map[String, ToolName], outcome: Option[HarnessOutcome])
end DshTurn
