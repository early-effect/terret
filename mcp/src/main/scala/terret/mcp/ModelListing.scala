package terret.mcp

import terret.card.{ListedModel, ModelCatalogView}
import terret.catalog.{Provider, RedactedAlias, Route, ThinkerAuth, Worker}
import zio.Chunk

/** The redacted row both editors render. The secret is not a field. */
object ModelListing:
  def view(rows: Chunk[RedactedAlias]): ModelCatalogView =
    ModelCatalogView(rows.map(show))

  def show(row: RedactedAlias): ListedModel =
    val (auth, authName) = row.auth match
      case ThinkerAuth.None           => ("none", "")
      case ThinkerAuth.Secret(name)   => ("secret", name.value)
      case ThinkerAuth.Env(name)      => ("env", name.value)
      case ThinkerAuth.Provider(name) => ("provider", name.value)
    val base = row.provider match
      case Provider.OpenAi(url) => url.value
    val worker = row.worker match
      case Worker.Unset         => ""
      case Worker.Selected(key) => key.value
    ListedModel(
      row.alias.value,
      base,
      row.upstream.value,
      auth,
      authName,
      row.keySaved,
      worker,
      Route.names(row.alias),
    )
end ModelListing
