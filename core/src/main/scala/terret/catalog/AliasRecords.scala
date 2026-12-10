package terret.catalog

import zio.{IO, ZIO}

/** Writes a parsed alias draft. The secret is stored only when the draft names one and carries one. */
object AliasRecords:
  def store(catalog: AliasCatalog, draft: AliasForm.Draft): IO[CatalogFault, Unit] =
    val row = AliasRow(
      draft.alias,
      Provider.OpenAi(draft.base),
      draft.upstream,
      draft.auth,
      draft.worker,
      StrategyName.FailClosed,
    )
    val saved = (draft.auth, draft.secret) match
      case (ThinkerAuth.Secret(name), Some(secret)) => catalog.writeCredential(name, secret)
      case _                                        => ZIO.unit
    catalog.upsert(row) *> saved
