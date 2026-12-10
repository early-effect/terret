package terret.mcp

import terret.card.{ListedModel, ModelCatalogView}
import terret.catalog.RedactedAlias
import zio.Chunk

/** The redacted row both editors render. The secret is not a field. */
object ModelListing:
  def view(rows: Chunk[RedactedAlias]): ModelCatalogView =
    ModelCatalogView(rows.map(show))

  def show(row: RedactedAlias): ListedModel =
    ListedModel(row.alias, row.provider, row.upstream, row.auth, row.worker)
end ModelListing
