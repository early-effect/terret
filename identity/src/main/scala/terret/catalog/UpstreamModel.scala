package terret.catalog

import scala.annotation.publicInBinary
import scala.quoted.*

import zio.json.JsonCodec

/** The model id the thinker sends upstream. It is not the picker name. */
opaque type UpstreamModel = String

object UpstreamModel:
  inline def apply(inline raw: String): UpstreamModel = ${ UpstreamModelMacro.literal('raw) }

  def from(raw: String): Either[UpstreamReject, UpstreamModel] =
    if raw.isEmpty then Left(UpstreamReject.Empty)
    else if accept(raw) then Right(trusted(raw))
    else Left(UpstreamReject.Illegal)

  extension (model: UpstreamModel) def value: String = model

  given JsonCodec[UpstreamModel] = textJson(raw => UpstreamModel.from(raw).left.map(_.message), _.value)

  @publicInBinary private[terret] def trusted(raw: String): UpstreamModel = raw

  private def accept(raw: String): Boolean =
    raw.length <= 512 && raw.forall(c => c > ' ' && c < 127)
end UpstreamModel

enum UpstreamReject:
  case Empty, Illegal

  def message: String = this match
    case Empty   => "upstream model is empty"
    case Illegal => "upstream model must be one visible token"
end UpstreamReject

private object UpstreamModelMacro:
  def literal(raw: Expr[String])(using Quotes): Expr[UpstreamModel] =
    import quotes.reflect.report
    raw.value match
      case None =>
        report.errorAndAbort("UpstreamModel(...) takes a literal. Use UpstreamModel.from at runtime.", raw)
      case Some(text) =>
        UpstreamModel.from(text) match
          case Left(error) => report.errorAndAbort(error.message, raw)
          case Right(_)    => '{ UpstreamModel.trusted(${ Expr(text) }) }
