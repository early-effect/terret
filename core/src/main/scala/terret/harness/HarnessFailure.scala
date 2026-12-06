package terret.harness

import terret.redact.Redact
import terret.session.SessionId
import zio.json.*
import zio.json.ast.Json

import scala.annotation.tailrec

enum HarnessFailure:
  case UnknownSession(id: SessionId)
  case Cancelled
  case Exited(code: Int)
  case Protocol(fault: ProtocolFault)
  case BadResume
  case Unsupported(feature: HarnessFeature)

object HarnessFailure:
  def detail(failure: HarnessFailure): String =
    failure match
      case UnknownSession(id)   => s"Unknown session ${id.value}."
      case Cancelled            => "The turn was cancelled."
      case Exited(code)         => s"The harness exited with status $code."
      case Protocol(fault)      => protocol(fault)
      case BadResume            => "The saved session could not be resumed."
      case Unsupported(feature) => unsupported(feature)

  private def protocol(fault: ProtocolFault): String =
    fault match
      case ProtocolFault.Malformed               => "The harness spoke a message Terret could not read."
      case ProtocolFault.Adapter(message)        => message
      case ProtocolFault.Rejected(reason)        => reason.message
      case ProtocolFault.RestoreRejected(reason) => reason.message
      case ProtocolFault.Incomplete              => "The harness stopped before the turn finished."
      case ProtocolFault.Refused                 => "The harness refused the turn."
      case ProtocolFault.PermissionDenied        => "The harness denied a permission."
      case ProtocolFault.TimedOut(phase)         => s"The harness timed out during ${phase.label}."

  private def unsupported(feature: HarnessFeature): String =
    feature match
      case HarnessFeature.RestrictedExecution => "This harness cannot confine execution."
      case HarnessFeature.ModelSelection      => "This harness cannot choose a model."
      case HarnessFeature.ToolSelection       => "This harness cannot choose tools."
      case HarnessFeature.Continuation        => "This harness cannot continue a session."
      case HarnessFeature.HistoryReplay       => "This harness cannot replay history."
end HarnessFailure

enum ProtocolFault:
  case Malformed
  case Adapter(message: String)
  case Rejected(reason: RpcRejection)
  case RestoreRejected(reason: RpcRejection)
  case Incomplete
  case Refused
  case PermissionDenied
  case TimedOut(phase: SetupPhase)

enum SetupPhase(val label: String):
  case Handshake      extends SetupPhase("handshake")
  case OpenSession    extends SetupPhase("open session")
  case RestoreSession extends SetupPhase("restore session")

final case class RpcRejection private (code: Int, message: String, data: Option[Json])

object RpcRejection:
  val MessageLimit: Int = 512
  val DataLimit: Int    = 2048

  private val DataDepth = 32
  private val Omitted   = Json.Obj("truncated" -> Json.Bool(true))

  /** Retains small JSON data and substitutes a JSON marker when retaining the value would exceed the budget. */
  def bounded(code: Int, message: String, data: Option[Json] = None): RpcRejection =
    val redacted = Redact.text(DiagnosticText.prefix(message, MessageLimit * 2))
    val preview  =
      if message.length <= MessageLimit * 2 && redacted.length <= MessageLimit then redacted
      else DiagnosticText.prefix(redacted, MessageLimit - 1) + "…"
    RpcRejection(code, preview, data.map(boundedData))

  private def boundedData(data: Json): Json =
    if fits(data, DataLimit, DataDepth).isEmpty then Omitted
    else
      val sanitized = redact(data)
      if sanitized.toJson.length <= DataLimit then sanitized else Omitted

  // Check an unescaped lower bound first so a huge array, string, or tree never reaches the encoder.
  private def fits(value: Json, left: Int, depth: Int): Option[Int] =
    def spend(size: Long): Option[Int] = Option.when(size <= left)(left - size.toInt)
    if left <= 0 || depth <= 0 then None
    else
      value match
        case Json.Str(text)  => spend(2L + text.length)
        case Json.Num(n)     => spend(n.precision().toLong)
        case Json.Bool(b)    => spend(if b then 4 else 5)
        case Json.Null       => spend(4)
        case Json.Arr(items) =>
          scan(items.iterator, left - 2, (item, budget) => fits(item, budget, depth - 1))
        case obj: Json.Obj =>
          scan(obj.fields.iterator, left - 2, (field, budget) => fits(field._2, budget - field._1.length, depth - 1))

  @tailrec
  private def scan[A](items: Iterator[A], left: Int, fit: (A, Int) => Option[Int]): Option[Int] =
    if left < 0 then None
    else if !items.hasNext then Some(left)
    else
      fit(items.next(), left) match
        case Some(remaining) => scan(items, remaining, fit)
        case None            => None

  private def redact(value: Json): Json =
    value match
      case Json.Str(text)  => Json.Str(Redact.text(text))
      case Json.Arr(items) => Json.Arr(items.map(redact))
      case obj: Json.Obj   => Json.Obj(obj.fields.map((name, item) => Redact.text(name) -> redact(item)))
      case other           => other
end RpcRejection

private[terret] object DiagnosticText:
  def prefix(text: String, limit: Int): String =
    if limit <= 0 then ""
    else if text.length <= limit then text
    else if Character.isHighSurrogate(text.charAt(limit - 1)) && Character.isLowSurrogate(text.charAt(limit)) then
      text.take(limit - 1)
    else text.take(limit)
