package terret.model

import zio.json.JsonCodec

import scala.annotation.publicInBinary
import scala.quoted.*

import zio.Chunk

/** A selectable model identifier in the active harness's catalog. */
opaque type ModelKey = String

object ModelKey:
  inline def apply(inline raw: String): ModelKey = ${ ModelKeyMacro.literal('raw) }

  def from(raw: String): Either[ModelKeyReject, ModelKey] =
    if raw.isEmpty then Left(ModelKeyReject.Empty)
    else if accept(raw) then Right(trusted(raw))
    else Left(ModelKeyReject.Illegal)

  extension (key: ModelKey) def value: String = key

  given JsonCodec[ModelKey] =
    JsonCodec.string.transformOrFail(raw => ModelKey.from(raw).left.map(_.message), _.value)

  /** `None` keeps the harness default and does not consult `known`. */
  def choose(requested: Option[String], known: Chunk[ModelKey]): Either[UnknownModel, Option[ModelKey]] =
    requested match
      case None       => Right(None)
      case Some(name) =>
        val names = Chunk.fromIterable(known.map(_.value).distinct).sorted
        known.find(_.value == name) match
          case Some(key) => Right(Some(key))
          case None      => Left(UnknownModel(name, names))

  @publicInBinary private[terret] def trusted(raw: String): ModelKey = raw

  private def accept(raw: String): Boolean =
    raw.nonEmpty && raw.length <= 512 && raw.forall(c => c > ' ' && c < 127)
end ModelKey

enum ModelKeyReject:
  case Empty, Illegal

  def message: String = this match
    case Empty   => "model key is empty"
    case Illegal => "model key must be one visible token"
end ModelKeyReject

final case class UnknownModel(name: String, known: Chunk[String])

private object ModelKeyMacro:
  def literal(raw: Expr[String])(using Quotes): Expr[ModelKey] =
    import quotes.reflect.report
    raw.value match
      case None       => report.errorAndAbort("ModelKey(...) takes a literal. Use ModelKey.from at runtime.", raw)
      case Some(text) =>
        ModelKey.from(text) match
          case Left(error) => report.errorAndAbort(error.message, raw)
          case Right(_)    => '{ ModelKey.trusted(${ Expr(text) }) }
