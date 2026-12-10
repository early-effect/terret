package terret.card

import heddle.Schema
import terret.catalog.{Alias, Provider, RegisterAuth, SaveAuth, ShownAuth, UpstreamModel, Worker}
import terret.catalog.IdentitySchema.given
import zio.json.*

final case class ModelQuery() derives Schema, JsonCodec

/** One alias an editor may show. Picker names are `Route.names(alias)`. */
final case class ListedModel(
    alias: Alias,
    provider: Provider,
    upstream: UpstreamModel,
    auth: ShownAuth,
    worker: Worker,
) derives Schema,
      JsonCodec

final case class ModelCatalogView(aliases: zio.Chunk[ListedModel]) derives Schema, JsonCodec

/** A save from the models app or the watch form. */
final case class SaveModel(
    alias: Alias,
    provider: Provider,
    upstream: UpstreamModel,
    auth: SaveAuth,
    worker: Worker,
) derives Schema,
      JsonCodec

final case class DropModel(alias: Alias) derives Schema, JsonCodec

/** An agent registers an alias. There is no secret. */
final case class RegisterAlias(
    alias: Alias,
    provider: Provider,
    upstream: UpstreamModel,
    auth: RegisterAuth,
    worker: Worker,
) derives Schema,
      JsonCodec
