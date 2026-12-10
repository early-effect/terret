package terret.card

import heddle.Schema
import zio.Chunk
import zio.json.*

/** The models app's list. `keySaved` is true only when auth is a secret and that secret exists. The secret is not a
  * field.
  */
final case class ModelQuery() derives Schema, JsonCodec

final case class ListedModel(
    alias: String,
    baseUrl: String,
    upstream: String,
    auth: String,
    authName: String,
    keySaved: Boolean,
    worker: String,
    names: Chunk[String],
) derives Schema,
      JsonCodec

final case class ModelCatalogView(aliases: Chunk[ListedModel]) derives Schema, JsonCodec

/** A save from the models app or the watch form. `secret` is empty when the editor is not writing a key. */
final case class SaveModel(
    alias: String,
    baseUrl: String,
    upstream: String,
    auth: String,
    authName: String,
    secret: String,
    worker: String,
) derives Schema,
      JsonCodec

final case class DropModel(alias: String) derives Schema, JsonCodec

/** An agent registers an alias. There is no secret. `command` is stored only when `auth` is `provider`. */
final case class RegisterAlias(
    alias: String,
    baseUrl: String,
    upstream: String,
    auth: String,
    authName: String,
    worker: String,
    command: String,
    args: Chunk[String],
    tokenTtlSecs: Option[Long],
    timeoutSecs: Option[Long],
) derives Schema,
      JsonCodec
