package terret.grok

import terret.model.{CatalogError, ModelCatalog, ModelKey}
import zio.{Chunk, Config, IO, ZLayer}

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
    private def load: IO[CatalogError, GrokSettings] =
      source.load.mapError {
        case GrokConfigSource.Error.Unreadable            => CatalogError.Unreadable(file.toString)
        case GrokConfigSource.Error.Malformed(diagnostic) => CatalogError.Malformed(file.toString, diagnostic.catalog)
      }

    def known: IO[CatalogError, Chunk[ModelKey]] =
      load.map(settings => Chunk.fromIterable(settings.models.keys.toList.sorted).map(ModelKey(_)))

    override def default: IO[CatalogError, Option[ModelKey]] =
      load.map(settings => settings.defaults.default.map(_.trim).filter(_.nonEmpty).map(ModelKey(_)))
end GrokModels

enum GrokModelsPathError:
  case Empty, Invalid
