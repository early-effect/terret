package terret.grok

import zio.{Chunk, Config}

private[grok] final case class GrokSettings(
    defaults: GrokSettings.ModelDefaults,
    models: Map[String, GrokModel],
    modelProviders: Map[String, GrokSettings.Connection],
    authProviders: Map[String, GrokSettings.AuthProvider],
)

private[grok] final case class GrokModel(
    model: Option[String],
    name: Option[String],
    description: Option[String],
    apiBaseUrl: Option[String],
    modelProvider: Option[String],
    contextWindow: Option[Long],
    contextWindows: Option[Chunk[Long]],
    reasoningEfforts: Option[Chunk[GrokSettings.ReasoningEffort]],
    reasoningSummary: Option[GrokSettings.ReasoningSummary],
    vision: Option[Boolean],
    hidden: Option[Boolean],
    connection: GrokSettings.Connection,
    request: GrokSettings.RequestDefaults,
)

private[grok] object GrokSettings:
  final case class ModelDefaults(
      default: Option[String],
      defaultReasoningEffort: Option[String],
      allowedModels: Option[Chunk[String]],
      disabledModels: Option[Chunk[String]],
      hiddenModels: Option[Chunk[String]],
      extraHeaders: Option[Map[String, Config.Secret]],
      request: RequestDefaults,
  )

  final case class RequestDefaults(
      temperature: Option[Double],
      topP: Option[Double],
      maxCompletionTokens: Option[Long],
      maxRetries: Option[Long],
      inferenceIdleTimeoutSecs: Option[Long],
      rateLimitRetryThreshold: Option[Long],
      subagentRateLimitMaxAttempts: Option[Long],
      streamToolCalls: Option[Boolean],
  )

  final case class Connection(
      apiBackend: Option[ApiBackend],
      baseUrl: Option[String],
      apiKey: Option[Config.Secret],
      envKey: Option[EnvKey],
      authProvider: Option[String],
      maxRequestBytes: Option[Long],
      extraHeaders: Option[Map[String, Config.Secret]],
      envHttpHeaders: Option[Map[String, String]],
      queryParams: Option[Map[String, String]],
  )

  final case class AuthProvider(
      command: String,
      args: Option[Chunk[String]],
      tokenTtlSecs: Option[Long],
      timeoutSecs: Option[Long],
  )

  final case class ReasoningEffort(value: String, default: Option[Boolean])

  enum EnvKey:
    case Single(value: String)
    case Multiple(values: Chunk[String])

  enum ApiBackend(val wireName: String):
    case ChatCompletions extends ApiBackend("chat_completions")
    case Responses       extends ApiBackend("responses")
    case Messages        extends ApiBackend("messages")

  enum ReasoningSummary(val wireName: String):
    case None     extends ReasoningSummary("none")
    case Auto     extends ReasoningSummary("auto")
    case Concise  extends ReasoningSummary("concise")
    case Detailed extends ReasoningSummary("detailed")

  private def invalid(message: String): Config.Error = Config.Error.InvalidData(message = message)

  private val children: Config[Map[String, Unit]] = Config.table(Config.succeed(()))

  private def leaf[A](value: Config[A]): Config[Option[A]] =
    (value.optional ++ children).mapOrFail: (found, nested) =>
      Either.cond(nested.isEmpty, found, invalid("expected a scalar"))

  private def required[A](value: Config[Option[A]]): Config[A] =
    value.mapOrFail(_.toRight(invalid("expected a value")))

  private def text(name: String): Config[Option[String]]  = leaf(Config.string).nested(name)
  private def flag(name: String): Config[Option[Boolean]] = leaf(Config.boolean).nested(name)

  private def decimal(name: String): Config[Option[Double]] =
    leaf(Config.double.validate("expected a finite number")(_.isFinite)).nested(name)

  private val nonNegativeLong: Config[Long] = Config.bigInt
    .validate("expected a non-negative 64-bit integer")(n => n.signum >= 0 && n.isValidLong)
    .map(_.longValue)

  private def count(name: String): Config[Option[Long]] = leaf(nonNegativeLong).nested(name)

  private def choice[A](name: String, values: Array[A])(wireName: A => String): Config[Option[A]] =
    val value = Config.string.mapOrFail(raw => values.find(wireName(_) == raw).toRight(invalid("unsupported choice")))
    leaf(value).nested(name)

  private def named(keys: Iterable[String]): Boolean =
    keys.forall(key => key.nonEmpty && !key.matches("\\[\\d+\\]"))

  private def tableNode[A](fields: Config[A]): Config[A] =
    (Config.string.optional ++ children ++ fields).mapOrFail: (marker, nested, value) =>
      Either.cond(marker.forall(_.isEmpty) && named(nested.keys), value, invalid("expected a table"))

  private def namedTable[A](name: String, fields: Config[A]): Config[Map[String, A]] =
    tableNode(Config.table(fields)).nested(name)

  private def dictionary[A](name: String, value: Config[A]): Config[Option[Map[String, A]]] =
    (Config.string.optional ++ Config.table(required(leaf(value))))
      .mapOrFail { (marker, entries) =>
        Either.cond(
          marker.forall(_.isEmpty) && named(entries.keys),
          Option.when(marker.nonEmpty || entries.nonEmpty)(entries),
          invalid("expected a dictionary"),
        )
      }
      .nested(name)

  // Indexed table reads keep string leaves verbatim. Config.chunkOf splits and trims them in flat providers.
  private def sequence[A, B](element: Config[A])(
      items: Chunk[A] => B,
      unindexed: String => Either[Config.Error, B],
  ): Config[Option[B]] =
    (Config.string.optional ++ Config.table(element)).mapOrFail: (scalar, indexed) =>
      if indexed.isEmpty then
        scalar match
          case None          => Right(None)
          case Some("<nil>") => Right(Some(items(Chunk.empty)))
          case Some(value)   => unindexed(value).map(Some(_))
      else
        val sorted      = indexed.toVector.sortBy((index, _) => (index.length, index))
        val consecutive = sorted.iterator.zipWithIndex.forall { case ((key, _), index) => key == s"[$index]" }
        Either.cond(
          scalar.isEmpty && consecutive,
          Some(items(Chunk.fromIterable(sorted.map(_._2)))),
          invalid("expected consecutive array indices"),
        )

  private def array[A](element: Config[A]): Config[Option[Chunk[A]]] =
    sequence(element)(identity[Chunk[A]], _ => Left(invalid("expected an indexed array")))

  private val stringElement = required(leaf(Config.string))

  private def strings(name: String): Config[Option[Chunk[String]]] = array(stringElement).nested(name)

  private val envKey: Config[Option[EnvKey]] =
    sequence[String, EnvKey](stringElement)(EnvKey.Multiple.apply, value => Right(EnvKey.Single(value)))
      .nested("env_key")

  private val extraHeaders = dictionary("extra_headers", Config.secret)

  private val request: Config[RequestDefaults] =
    (decimal("temperature") ++ decimal("top_p") ++ count("max_completion_tokens") ++ count("max_retries") ++
      count("inference_idle_timeout_secs") ++ count("rate_limit_retry_threshold") ++
      count("subagent_rate_limit_max_attempts") ++ flag("stream_tool_calls")).map(RequestDefaults.apply)

  private val connection: Config[Connection] =
    (choice("api_backend", ApiBackend.values)(_.wireName) ++ text("base_url") ++ leaf(Config.secret).nested(
      "api_key"
    ) ++
      envKey ++ text("auth_provider") ++ count("max_request_bytes") ++ extraHeaders ++
      dictionary("env_http_headers", Config.string) ++ dictionary("query_params", Config.string)).map(Connection.apply)

  private val defaults: Config[ModelDefaults] = tableNode(
    (text("default") ++ text("default_reasoning_effort") ++ strings("allowed_models") ++ strings("disabled_models") ++
      strings("hidden_models") ++ extraHeaders ++ request).map(ModelDefaults.apply)
  ).nested("models")

  private val reasoningEffort: Config[ReasoningEffort] = tableNode(
    (required(leaf(Config.string)).nested("value") ++ flag("default")).map(ReasoningEffort.apply)
  )

  private val model: Config[GrokModel] = tableNode(
    (text("model") ++ text("name") ++ text("description") ++ text("api_base_url") ++ text("model_provider") ++
      count("context_window") ++ array(required(leaf(nonNegativeLong))).nested("context_windows") ++
      array(reasoningEffort).nested("reasoning_efforts") ++
      choice("reasoning_summary", ReasoningSummary.values)(_.wireName) ++ flag("vision") ++ flag("hidden") ++
      connection ++ request).map(GrokModel.apply)
  )

  private val authProvider: Config[AuthProvider] = tableNode(
    (required(leaf(Config.string.validate("expected a non-empty credential helper command")(_.trim.nonEmpty)))
      .nested("command") ++ strings("args") ++ count("token_ttl_secs") ++ count("timeout_secs")).map(AuthProvider.apply)
  )

  val config: Config[GrokSettings] =
    (defaults ++ namedTable("model", model) ++ namedTable("model_providers", tableNode(connection)) ++
      namedTable("auth_provider", authProvider)).map(GrokSettings.apply).mapOrFail(selectProviders)

  private final case class ProviderReference(path: Chunk[String], name: String)

  private def selectProviders(settings: GrokSettings): Either[Config.Error, GrokSettings] =
    val models    = settings.models.toVector.sortBy(_._1)
    val modelRefs = models.flatMap: (name, model) =>
      model.modelProvider.map(ProviderReference(Chunk("model", name, "model_provider"), _))
    val directAuthRefs = models.flatMap: (name, model) =>
      model.connection.authProvider.map(ProviderReference(Chunk("model", name, "auth_provider"), _))
    for
      providers <- referenced(settings.modelProviders, modelRefs, "model_providers")
      inheritedAuthRefs = providers.toVector
        .sortBy(_._1)
        .flatMap: (name, provider) =>
          provider.authProvider.map(ProviderReference(Chunk("model_providers", name, "auth_provider"), _))
      auth <- referenced(settings.authProviders, directAuthRefs ++ inheritedAuthRefs, "auth_provider")
    yield settings.copy(modelProviders = providers, authProviders = auth)

  private def referenced[A](
      providers: Map[String, A],
      references: Vector[ProviderReference],
      section: String,
  ): Either[Config.Error, Map[String, A]] =
    references.find(ref => !providers.contains(ref.name)) match
      case Some(ref) => Left(Config.Error.InvalidData(ref.path, s"expected a named [$section] entry"))
      case None      =>
        val names = references.iterator.map(_.name).toSet
        Right(providers.filter((name, _) => names.contains(name)))
end GrokSettings
