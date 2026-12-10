package terret.catalog

import scala.annotation.publicInBinary
import scala.quoted.*

import zio.json.JsonCodec

/** An absolute executable. The catalog runs it directly, not through a shell. */
opaque type HelperCommand = String

object HelperCommand:
  inline def apply(inline raw: String): HelperCommand = ${ HelperCommandMacro.literal('raw) }

  def from(raw: String): Either[HelperReject, HelperCommand] =
    if raw.isEmpty then Left(HelperReject.Empty)
    else if accept(raw) then Right(trusted(raw))
    else Left(HelperReject.Illegal)

  extension (command: HelperCommand) def value: String = command

  given JsonCodec[HelperCommand] = textJson(raw => HelperCommand.from(raw).left.map(_.message), _.value)

  @publicInBinary private[terret] def trusted(raw: String): HelperCommand = raw

  private def accept(raw: String): Boolean =
    raw.startsWith("/") &&
      raw.length <= 4096 &&
      !raw.exists(c => c.isWhitespace || c < ' ') &&
      !raw.split("/").contains("..")
end HelperCommand

enum HelperReject:
  case Empty, Illegal

  def message: String = this match
    case Empty   => "token command is empty"
    case Illegal => "token command must be an absolute path"
end HelperReject

private object HelperCommandMacro:
  def literal(raw: Expr[String])(using Quotes): Expr[HelperCommand] =
    import quotes.reflect.report
    raw.value match
      case None =>
        report.errorAndAbort("HelperCommand(...) takes a literal. Use HelperCommand.from at runtime.", raw)
      case Some(text) =>
        HelperCommand.from(text) match
          case Left(error) => report.errorAndAbort(error.message, raw)
          case Right(_)    => '{ HelperCommand.trusted(${ Expr(text) }) }
