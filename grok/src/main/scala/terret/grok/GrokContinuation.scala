package terret.grok

import terret.harness.{ContinuationRef, HarnessFailure, HarnessKey, ProtocolFault}
import zio.json.*
import zio.json.ast.Json

import scala.util.Try
import java.util.UUID

opaque type GrokSessionId = String

object GrokSessionId:
  def from(value: String): Either[ProtocolFault, GrokSessionId] =
    if value.isEmpty then Left(ProtocolFault.Incomplete) else Right(value)

  private[grok] def generated(id: UUID): GrokSessionId = id.toString

  extension (id: GrokSessionId) def value: String = id
end GrokSessionId

private[grok] final case class GrokContinuation(
    session: GrokSessionId,
    context: GrokContinuation.Context,
    delivery: GrokContinuation.Delivery = GrokContinuation.Delivery.MayHaveSent,
):
  def history: Option[UUID] = context match
    case GrokContinuation.Context.Cli(history)   => Some(history)
    case GrokContinuation.Context.Stdio(history) => Some(history)
    case GrokContinuation.Context.Socket(_, _)   => None

  def ref: Either[HarnessFailure, ContinuationRef] =
    val fields = context match
      case GrokContinuation.Context.Cli(history) =>
        List("transport" -> Json.Str("cli"), "history" -> Json.Str(history.toString))
      case GrokContinuation.Context.Stdio(history) =>
        List("transport" -> Json.Str("stdio"), "history" -> Json.Str(history.toString))
      case GrokContinuation.Context.Socket(host, port) =>
        List("transport" -> Json.Str("websocket"), "host" -> Json.Str(host), "port" -> Json.Num(port))
    val unsent = delivery match
      case GrokContinuation.Delivery.Unsent      => List("unsent" -> Json.Bool(true))
      case GrokContinuation.Delivery.MayHaveSent => Nil
      case GrokContinuation.Delivery.Released    => List("released" -> Json.Bool(true))
    ContinuationRef
      .from(
        GrokContinuation.key,
        GrokContinuation.version,
        Json.Obj((List("sessionId" -> Json.Str(session.value)) ++ fields ++ unsent)*).toJson,
      )
      .left
      .map(_ => HarnessFailure.BadResume)
end GrokContinuation

private[grok] object GrokContinuation:
  val key: HarnessKey = HarnessKey("grok")
  private val version = 1

  enum Delivery:
    case Unsent, MayHaveSent, Released

  enum Context:
    case Cli(history: UUID)
    case Stdio(history: UUID)
    case Socket(host: String, port: Int)

  def decode(ref: ContinuationRef, config: GrokConfig): Either[HarnessFailure, GrokContinuation] =
    for
      _       <- Either.cond(ref.harness == key, (), HarnessFailure.BadResume)
      obj     <- ref.payload.fromJson[Json].toOption.flatMap(JsonFields.obj).toRight(HarnessFailure.BadResume)
      session <- JsonFields
        .str(obj, "sessionId")
        .flatMap(GrokSessionId.from(_).toOption)
        .toRight(HarnessFailure.BadResume)
      context <- (ref.version match
        case 0         => legacy(obj, config)
        case `version` => current(obj).filter(compatible(_, config))
        case _         => None
      ).toRight(HarnessFailure.BadResume)
      delivery = (ref.version, context, JsonFields.field(obj, "unsent"), JsonFields.field(obj, "released")) match
        case (`version`, Context.Cli(_) | Context.Stdio(_), _, Some(Json.Bool(true))) => Delivery.Released
        case (`version`, Context.Cli(_) | Context.Stdio(_), Some(Json.Bool(true)), _) => Delivery.Unsent
        case _                                                                        => Delivery.MayHaveSent
    yield GrokContinuation(session, context, delivery)

  private def legacy(obj: Json.Obj, config: GrokConfig): Option[Context] =
    config.transport match
      case GrokTransport.Cli          => history(obj).map(Context.Cli(_))
      case GrokTransport.AcpStdio     => history(obj).map(Context.Stdio(_))
      case GrokTransport.AcpWebSocket =>
        val absent = JsonFields.field(obj, "history").forall(_ == Json.Null)
        config.bind.filter(_ => absent).map(bind => Context.Socket(bind.host, bind.port))

  private def current(obj: Json.Obj): Option[Context] =
    JsonFields.str(obj, "transport") match
      case Some("cli")       => history(obj).map(Context.Cli(_))
      case Some("stdio")     => history(obj).map(Context.Stdio(_))
      case Some("websocket") =>
        for
          host  <- JsonFields.str(obj, "host")
          port  <- JsonFields.field(obj, "port").collect { case Json.Num(number) => number }
          exact <- Try(port.intValueExact()).toOption
        yield Context.Socket(host, exact)
      case _ => None

  private def compatible(context: Context, config: GrokConfig): Boolean =
    (context, config.transport) match
      case (Context.Cli(_), GrokTransport.Cli)                      => true
      case (Context.Stdio(_), GrokTransport.AcpStdio)               => true
      case (Context.Socket(host, port), GrokTransport.AcpWebSocket) =>
        config.bind.exists(bind => bind.host == host && bind.port == port)
      case _ => false

  private def history(obj: Json.Obj): Option[UUID] =
    JsonFields.str(obj, "history").flatMap { raw =>
      Try(UUID.fromString(raw)).toOption.filter(_.toString.equalsIgnoreCase(raw))
    }
end GrokContinuation
