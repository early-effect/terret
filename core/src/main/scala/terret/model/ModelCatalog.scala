package terret.model

import zio.{Chunk, IO, ZIO, ZLayer}

/** Model names a host may pass to `open`. */
trait ModelCatalog:
  def known: IO[CatalogError, Chunk[ModelKey]]

  /** The configured default model, for display. A catalog with no default answers `None`. */
  def default: IO[CatalogError, Option[ModelKey]] = ZIO.succeed(None)
end ModelCatalog

object ModelCatalog:
  /** No keys. A requested model is unknown. An omitted model does not call `known`. */
  val empty: ModelCatalog = new:
    def known: IO[CatalogError, Chunk[ModelKey]] = ZIO.succeed(Chunk.empty)

  val emptyLayer: ZLayer[Any, Nothing, ModelCatalog] = ZLayer.succeed(empty)
end ModelCatalog

enum CatalogError:
  case Unreadable(path: String)
  case Malformed(path: String, diagnostic: CatalogDiagnostic)

/** A deliberately coarse diagnostic safe to send to a remote catalog caller. */
enum CatalogDiagnostic(val message: String):
  case InvalidSyntax     extends CatalogDiagnostic("Invalid TOML syntax or duplicate key")
  case ReservedDelimiter extends CatalogDiagnostic("Grok TOML contains a reserved path delimiter")
  case InvalidSettings   extends CatalogDiagnostic("Invalid Grok settings")
