package terret.catalog

import zio.{IO, ZIO}

/** The fields an editor sends. The secret is optional and is never part of the alias row. */
object AliasForm:
  final case class Draft(
      alias: Alias,
      base: BaseUrl,
      upstream: UpstreamModel,
      auth: ThinkerAuth,
      secret: Option[Secret],
      worker: Worker,
  )

  enum Reject:
    case Alias, Base, Upstream, Auth, Name, Secret, Worker

  def accept(
      alias: String,
      baseUrl: String,
      upstream: String,
      auth: String,
      authName: String,
      secret: String,
      worker: String,
  ): Either[Reject, Draft] =
    for
      name             <- Alias.from(alias.trim).left.map(_ => Reject.Alias)
      base             <- BaseUrl.from(baseUrl.trim).left.map(_ => Reject.Base)
      model            <- UpstreamModel.from(upstream.trim).left.map(_ => Reject.Upstream)
      (thinker, saved) <- authentication(auth.trim, authName.trim, secret)
      chosen           <- chosenWorker(worker)
    yield Draft(name, base, model, thinker, saved, chosen)

  /** Writes the row, then a secret only when this draft both names one and carries one. */
  def store(catalog: AliasCatalog, draft: Draft): IO[CatalogFault, Unit] =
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

  private def authentication(
      auth: String,
      authName: String,
      secret: String,
  ): Either[Reject, (ThinkerAuth, Option[Secret])] =
    auth match
      case "none"   => Right((ThinkerAuth.None, None))
      case "secret" =>
        for
          name  <- CredentialName.from(authName).left.map(_ => Reject.Name)
          saved <- optionalSecret(secret)
        yield (ThinkerAuth.Secret(name), saved)
      case "env"      => EnvName.from(authName).left.map(_ => Reject.Name).map(name => (ThinkerAuth.Env(name), None))
      case "provider" =>
        AuthProviderName.from(authName).left.map(_ => Reject.Name).map(name => (ThinkerAuth.Provider(name), None))
      case _ => Left(Reject.Auth)

  private def optionalSecret(raw: String): Either[Reject, Option[Secret]] =
    if raw.isEmpty then Right(None)
    else if raw.length > 4096 then Left(Reject.Secret)
    else Secret.from(raw).left.map(_ => Reject.Secret).map(Some(_))

  private def chosenWorker(raw: String): Either[Reject, Worker] =
    val text = raw.trim
    if text.isEmpty then Right(Worker.Unset)
    else Worker.select(text).left.map(_ => Reject.Worker)
end AliasForm
