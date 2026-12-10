package terret.grok

import terret.model.{CatalogDiagnostic, CatalogError, ModelCatalog, ModelKey, ModelKeyReject}
import zio.{Chunk, Config, IO, ZIO, ZLayer}

import java.nio.file.{InvalidPathException, Path}

object GrokModels:
  def defaultPath: Path =
    Path.of(System.getProperty("user.home", ""), ".grok", "config.toml")

  /** `grok.config`, read under `terret` so the key is `terret.grok.config`. Absent is `defaultPath`. */
  val config: Config[Option[String]] =
    Config.string("config").nested("grok").optional

  def resolve(raw: Option[String]): Either[GrokModelsPathError, Path] =
    raw match
      case None                            => Right(defaultPath)
      case Some(text) if text.trim.isEmpty => Left(GrokModelsPathError.Empty)
      case Some(text)                      =>
        try Right(Path.of(text))
        catch case _: InvalidPathException => Left(GrokModelsPathError.Invalid)

  def layer(file: Path): ZLayer[Any, Nothing, ModelCatalog] =
    ZLayer.succeed(read(file))

  /** Reloads the config when `known` runs so edits are visible without restarting Terret. */
  def read(file: Path): ModelCatalog =
    fromSource(GrokConfigSource.toml(file), file)

  private def fromSource(source: GrokConfigSource, file: Path): ModelCatalog = new:
    def known: IO[CatalogError, Chunk[ModelKey]] =
      source.load
        .mapError {
          case GrokConfigSource.Error.Unreadable            => CatalogError.Unreadable(file.toString)
          case GrokConfigSource.Error.Malformed(diagnostic) => CatalogError.Malformed(file.toString, diagnostic.catalog)
        }
        .flatMap { settings =>
          ZIO.fromEither(modelKeys(settings.models.keys.toList.sorted)).mapError { _ =>
            CatalogError.Malformed(file.toString, CatalogDiagnostic.InvalidSettings)
          }
        }

  private def modelKeys(names: List[String]): Either[ModelKeyReject, Chunk[ModelKey]] =
    names.foldLeft[Either[ModelKeyReject, Chunk[ModelKey]]](Right(Chunk.empty)) { (acc, name) =>
      acc.flatMap(keys => ModelKey.from(name).map(key => keys :+ key))
    }
end GrokModels

enum GrokModelsPathError:
  case Empty, Invalid
