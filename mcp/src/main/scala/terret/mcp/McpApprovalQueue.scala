package terret.mcp

import heddle.mcp.approval.{WebAuthnFault, WebAuthnVerifier}
import heddle.mcp.protocol.{CallToolResult, ContentBlock, ToolName}
import terret.redact.Redact
import zio.json.*
import zio.json.ast.Json
import zio.stream.{SubscriptionRef, ZStream}
import zio.{Chunk, Clock, Duration, IO, Promise, UIO, ZIO, durationInt}

import java.time.Instant
import java.util.UUID

/** Each entry owns one suspended tool call. Its random ID doubles as its WebAuthn challenge and is removed on every
  * terminal path. Only the caller's fiber can run the tool.
  */
final class McpApprovalQueue private (
    lifetime: McpApprovalQueue.Lifetime,
    watchUrl: String,
    entries: SubscriptionRef[Chunk[McpApprovalQueue.Entry]],
):
  import McpApprovalQueue.*

  def snapshot: UIO[Chunk[Pending]] = entries.get.flatMap(visible)

  def changes: ZStream[Any, Nothing, Chunk[Pending]] =
    entries.changes.bufferSliding(1).mapZIO(visible).changes

  def pending(id: String): IO[DecisionError, Pending] =
    snapshot.flatMap(rows => ZIO.fromOption(rows.find(_.id == id)).orElseFail(DecisionError.Gone))

  def approve(id: String, assertion: Json.Obj): ZIO[WebAuthnVerifier, DecisionError, Unit] =
    for
      row <- pending(id)
      _   <- ZIO.serviceWithZIO[WebAuthnVerifier](_.verify(row.id, assertion)).mapError(DecisionError.Invalid(_))
      at  <- Clock.nanoTime
      _   <- resolve(row.id, Right(at))
    yield ()

  def deny(id: String): IO[DecisionError, Unit] = resolve(id, Left(Exit.Denied))

  private[mcp] def await(tool: ToolName, args: Json.Obj): IO[Exit, Long] =
    ZIO.uninterruptibleMask { restore =>
      for
        id      <- ZIO.succeed(UUID.randomUUID().toString)
        created <- Clock.instant
        verdict <- Promise.make[Exit, Long]
        (target, summary) = describe(args)
        row               = Pending(id, tool.value, target, summary, created, created.plus(lifetime.duration))
        _ <- entries
          .modify { current =>
            if current.size >= Capacity then (false, current)
            else (true, current :+ Entry(row, verdict))
          }
          .flatMap(added => ZIO.fail(Exit.Busy).unless(added))
        at <- restore(verdict.await.timeoutFail(Exit.TimedOut)(lifetime.duration))
          .ensuring(entries.update(_.filterNot(_.row.id == id)))
      yield at
    }

  private def resolve(id: String, decision: Either[Exit, Long]): IO[DecisionError, Unit] =
    ZIO.uninterruptible {
      entries
        .modifyZIO { current =>
          Clock.instant.flatMap { now =>
            current.find(entry => entry.row.id == id && now.isBefore(entry.row.expiresAt)) match
              case None        => ZIO.succeed((false, current))
              case Some(entry) =>
                val verdict = decision.fold(entry.verdict.fail, entry.verdict.succeed)
                verdict.as((true, current.filterNot(_.row.id == id)))
          }
        }
        .flatMap(found => ZIO.fail(DecisionError.Gone).unless(found))
        .unit
    }

  private def visible(rows: Chunk[Entry]): UIO[Chunk[Pending]] =
    Clock.instant.map(now => rows.map(_.row).filter(row => now.isBefore(row.expiresAt)))

  private[mcp] def failed(exit: Exit): CallToolResult =
    val (code, message) = exit match
      case Exit.Denied   => ("approval_denied", "The MCP call was denied in /watch.")
      case Exit.TimedOut => ("approval_timeout", s"Approval expired. Open $watchUrl and retry the MCP call.")
      case Exit.Busy     => ("approval_queue_full", s"The approval queue at $watchUrl is full. Retry later.")
    val error = Json.Obj("error" -> Json.Str(code), "message" -> Json.Str(message), "watchUrl" -> Json.Str(watchUrl))
    CallToolResult(Chunk(ContentBlock.Text(message)), Some(error), isError = Some(true))
end McpApprovalQueue

object McpApprovalQueue:
  opaque type Lifetime = Duration

  object Lifetime:
    val default: Lifetime = 120.seconds

    def from(duration: Duration): Option[Lifetime] =
      Option.when(duration.compareTo(1.second) >= 0 && duration.compareTo(5.minutes) <= 0)(duration)

    extension (value: Lifetime) def duration: Duration = value
  end Lifetime

  final case class Pending(
      id: String,
      tool: String,
      target: String,
      arguments: String,
      createdAt: Instant,
      expiresAt: Instant,
  )

  enum DecisionError:
    case Gone
    case Invalid(fault: WebAuthnFault)

  private[mcp] enum Exit:
    case Denied, TimedOut, Busy

  private final case class Entry(row: Pending, verdict: Promise[Exit, Long])
  private val Capacity = 32

  def make(lifetime: Lifetime, watchUrl: String): UIO[McpApprovalQueue] =
    SubscriptionRef.make(Chunk.empty[Entry]).map(McpApprovalQueue(lifetime, watchUrl, _))

  private def describe(args: Json.Obj): (String, String) =
    def clip(text: String, limit: Int): String =
      val prefix = text.take(limit).map(c => if c.isControl || Character.getType(c) == Character.FORMAT then ' ' else c)
      if text.length <= limit then prefix else s"$prefix…"
    def render(value: Json): String = value match
      case Json.Str(text)   => clip(Redact.text(text), 120)
      case Json.Bool(on)    => on.toString
      case number: Json.Num => clip(number.toJson, 120)
      case _                => "(value hidden)"
    def preview(name: String, value: Json): String = (name, value) match
      case ("allow", Json.Arr(items))     => items.take(8).map(render).mkString(", ")
      case ("worktree", fields: Json.Obj) =>
        List("branch", "base").flatMap(key => fields.get(key).map(v => s"$key: ${render(v)}")).mkString(", ")
      case _ => render(value)
    val targetKeys = List("workspace", "session", "repository", "server")
    val target     = targetKeys.flatMap(name => args.get(name).map(value => s"$name: ${clip(render(value), 100)}"))
    val previews   = Set(
      "prompt",
      "body",
      "title",
      "number",
      "tool",
      "model",
      "force",
      "method",
      "sha",
      "base",
      "head",
      "allow",
      "worktree",
      "resume",
    )
    val hints = args.fields.iterator.filterNot((name, _) => targetKeys.contains(name)).take(10).map { (name, value) =>
      if previews.contains(name) then s"$name: ${clip(preview(name, value), 120)}"
      else s"${clip(Redact.text(name), 32)}: (value hidden)"
    }
    (target.mkString(" · "), clip(hints.mkString(" · "), 360))
end McpApprovalQueue
