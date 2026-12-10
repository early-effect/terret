package terret.grok

import terret.harness.{DiagnosticText, HarnessFailure, ProtocolFault}
import terret.redact.Redact
import zio.json.*
import zio.json.ast.Json
import zio.{Chunk, IO, ZIO}

sealed trait AcpAuthStrategy

object AcpAuthStrategy:
  case object Automatic                                                       extends AcpAuthStrategy
  private[grok] final case class Method private[AcpAuthStrategy] (id: String) extends AcpAuthStrategy

  private[grok] val browserLoginId = "grok.com"

  enum Error(val message: String):
    case InvalidId    extends Error("expected a non-empty auth method id without control characters")
    case BrowserLogin extends Error("grok.com requires interactive login; use cached_token or xai.api_key")

  def from(raw: String): Either[Error, AcpAuthStrategy] =
    val id = raw.strip
    if !validId(id) then Left(Error.InvalidId)
    else if id == browserLoginId then Left(Error.BrowserLogin)
    else Right(new Method(id))

  private[grok] def validId(id: String): Boolean =
    !id.isBlank && !id.exists(ch => Character.isISOControl(ch))
end AcpAuthStrategy

private[grok] final case class Headless(headless: Boolean) derives JsonEncoder

private[grok] final case class Authenticate(methodId: String, @jsonField("_meta") meta: Headless) derives JsonEncoder

private[grok] object AcpAuth:
  private val requestId = Json.Str("terret-auth-1")
  private val preferred = Chunk("cached_token", "xai.api_key")

  enum Error:
    case MalformedMethods
    case NoKnownMethod(offered: List[String])
    case MethodNotOffered(offered: List[String])
    case InteractiveMethod(offered: List[String])

    def message: String = this match
      case MalformedMethods       => "Grok returned malformed ACP authMethods."
      case NoKnownMethod(ids)     => describe("Grok offered no supported headless ACP auth method", ids)
      case MethodNotOffered(ids)  => describe("Grok did not offer the configured ACP auth method", ids)
      case InteractiveMethod(ids) => describe("The configured Grok ACP auth method requires interactive login", ids)
  end Error

  private def describe(reason: String, offered: List[String]): String =
    val ids   = offered.iterator.map(id => Json.Str(Redact.text(id)).toJson).mkString(", ")
    val shown = if ids.length <= 384 then ids else DiagnosticText.prefix(ids, 384) + "…"
    s"$reason. Offered: $shown. Run `grok login`, or set terret.grok.auth to an offered headless method."

  def handshake(pipe: RpcPipe, strategy: AcpAuthStrategy, result: Json): IO[HarnessFailure, Unit] =
    ZIO
      .fromEither(select(strategy, result))
      .mapError(error => HarnessFailure.Protocol(ProtocolFault.Adapter(error.message)))
      .flatMap { selected =>
        ZIO.foreachDiscard(selected) { id =>
          val params = Authenticate(id, Headless(true))
          pipe.write(Wire.request(requestId, "authenticate", params)) *> AcpTurn.await(pipe, requestId).unit
        }
      }

  def select(strategy: AcpAuthStrategy, result: Json): Either[Error, Option[String]] =
    offered(result).flatMap { methods =>
      def ids = methods.keys.toList.sorted
      if methods.isEmpty then Right(None)
      else
        strategy match
          case AcpAuthStrategy.Automatic =>
            preferred.find(id => methods.get(id).contains(Kind.Agent)).map(Some(_)).toRight(Error.NoKnownMethod(ids))
          case AcpAuthStrategy.Method(id) =>
            methods.get(id) match
              case Some(Kind.Agent)       => Right(Some(id))
              case Some(Kind.Interactive) => Left(Error.InteractiveMethod(ids))
              case None                   => Left(Error.MethodNotOffered(ids))
    }

  private enum Kind:
    case Agent, Interactive

  private def offered(result: Json): Either[Error, Map[String, Kind]] =
    for
      obj   <- JsonFields.obj(result).toRight(Error.MalformedMethods)
      field <- uniqueField(obj, "authMethods")
      items <- field match
        case None                   => Right(Chunk.empty)
        case Some(Json.Arr(values)) => Right(values)
        case Some(_)                => Left(Error.MalformedMethods)
      methods <- items.foldLeft[Either[Error, Map[String, Kind]]](Right(Map.empty)) { (parsed, item) =>
        for
          found <- parsed
          entry <- decode(item)
          (id, kind) = entry
          unique <- Either.cond(!found.contains(id), found.updated(id, kind), Error.MalformedMethods)
        yield unique
      }
    yield methods

  private def decode(item: Json): Either[Error, (String, Kind)] =
    for
      obj     <- JsonFields.obj(item).toRight(Error.MalformedMethods)
      idField <- uniqueField(obj, "id")
      id      <- idField match
        case Some(Json.Str(id)) if AcpAuthStrategy.validId(id) => Right(id)
        case _                                                 => Left(Error.MalformedMethods)
      kindField <- uniqueField(obj, "type")
      kind      <- kindField match
        case None | Some(Json.Str("agent"))                        => Right(Kind.Agent)
        case Some(Json.Str(kind)) if AcpAuthStrategy.validId(kind) => Right(Kind.Interactive)
        case Some(_)                                               => Left(Error.MalformedMethods)
    yield id -> (if id == AcpAuthStrategy.browserLoginId then Kind.Interactive else kind)

  private def uniqueField(obj: Json.Obj, name: String): Either[Error, Option[Json]] =
    val values = obj.fields.collect { case (key, value) if key == name => value }
    Either.cond(values.size <= 1, values.headOption, Error.MalformedMethods)
end AcpAuth
