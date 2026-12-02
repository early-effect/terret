package terret.grok

import terret.grok.GrokSettings.{AuthProvider, Connection, EnvKey, ModelDefaults, ReasoningEffort, RequestDefaults}
import zio.{Chunk, Config}

private[grok] object GrokToml:
  private type Fields = Vector[(String, Option[String])]

  def encode(settings: GrokSettings): String =
    val auth      = namedTables("auth_provider", settings.authProviders)(authFields)
    val models    = namedTables("model", settings.models)(modelFields)
    val providers = namedTables("model_providers", settings.modelProviders)(connectionFields)
    val defaults  = defaultsFields(settings.defaults)
    val shared    = Option.when(defaults.exists(_._2.nonEmpty))(table("models", defaults))
    val tables    = auth ++ models ++ providers ++ shared
    if tables.isEmpty then "" else tables.mkString("", "\n\n", "\n")

  private def namedTables[A](section: String, values: Map[String, A])(fields: A => Fields): Vector[String] =
    values.toVector.sortBy(_._1).map((name, value) => table(s"$section.${quoted(name)}", fields(value)))

  private def table(path: String, fields: Fields): String =
    (s"[$path]" +: assignments(present(fields))).mkString("\n")

  private def present(fields: Fields): Vector[(String, String)] =
    fields.collect { case (name, Some(value)) => name -> value }

  private def assignments(fields: Vector[(String, String)]): Vector[String] =
    fields.sortBy(_._1).map((name, value) => s"${key(name)} = $value")

  private def defaultsFields(defaults: ModelDefaults): Fields =
    Vector(
      "default"                  -> defaults.default.map(quoted),
      "default_reasoning_effort" -> defaults.defaultReasoningEffort.map(quoted),
      "allowed_models"           -> defaults.allowedModels.map(strings),
      "disabled_models"          -> defaults.disabledModels.map(strings),
      "hidden_models"            -> defaults.hiddenModels.map(strings),
      "extra_headers"            -> dictionary(defaults.extraHeaders)(secret),
    ) ++ requestFields(defaults.request)

  private def modelFields(model: GrokModel): Fields =
    Vector(
      "model"             -> model.model.map(quoted),
      "name"              -> model.name.map(quoted),
      "description"       -> model.description.map(quoted),
      "api_base_url"      -> model.apiBaseUrl.map(quoted),
      "model_provider"    -> model.modelProvider.map(quoted),
      "context_window"    -> model.contextWindow.map(_.toString),
      "context_windows"   -> model.contextWindows.map(array(_)(_.toString)),
      "reasoning_efforts" -> model.reasoningEfforts.map(array(_)(effortValue)),
      "reasoning_summary" -> model.reasoningSummary.map(value => quoted(value.wireName)),
      "vision"            -> model.vision.map(_.toString),
      "hidden"            -> model.hidden.map(_.toString),
    ) ++ connectionFields(model.connection) ++ requestFields(model.request)

  private def requestFields(request: RequestDefaults): Fields =
    Vector(
      "temperature"                      -> request.temperature.map(_.toString),
      "top_p"                            -> request.topP.map(_.toString),
      "max_completion_tokens"            -> request.maxCompletionTokens.map(_.toString),
      "max_retries"                      -> request.maxRetries.map(_.toString),
      "inference_idle_timeout_secs"      -> request.inferenceIdleTimeoutSecs.map(_.toString),
      "rate_limit_retry_threshold"       -> request.rateLimitRetryThreshold.map(_.toString),
      "subagent_rate_limit_max_attempts" -> request.subagentRateLimitMaxAttempts.map(_.toString),
      "stream_tool_calls"                -> request.streamToolCalls.map(_.toString),
    )

  private def connectionFields(connection: Connection): Fields =
    Vector(
      "api_backend"       -> connection.apiBackend.map(value => quoted(value.wireName)),
      "base_url"          -> connection.baseUrl.map(quoted),
      "api_key"           -> connection.apiKey.map(secret),
      "env_key"           -> connection.envKey.map(envKey),
      "auth_provider"     -> connection.authProvider.map(quoted),
      "max_request_bytes" -> connection.maxRequestBytes.map(_.toString),
      "extra_headers"     -> dictionary(connection.extraHeaders)(secret),
      "env_http_headers"  -> dictionary(connection.envHttpHeaders)(quoted),
      "query_params"      -> dictionary(connection.queryParams)(quoted),
    )

  private def authFields(auth: AuthProvider): Fields =
    Vector(
      "command"        -> Some(quoted(auth.command)),
      "args"           -> auth.args.map(strings),
      "token_ttl_secs" -> auth.tokenTtlSecs.map(_.toString),
      "timeout_secs"   -> auth.timeoutSecs.map(_.toString),
    )

  private def effortValue(effort: ReasoningEffort): String =
    inlineTable(present(Vector("value" -> Some(quoted(effort.value)), "default" -> effort.default.map(_.toString))))

  private def dictionary[A](values: Option[Map[String, A]])(encode: A => String): Option[String] =
    values.map(entries => inlineTable(entries.toVector.map((name, value) => name -> encode(value))))

  private def inlineTable(fields: Vector[(String, String)]): String =
    if fields.isEmpty then "{}" else assignments(fields).mkString("{ ", ", ", " }")

  private def envKey(key: EnvKey): String = key match
    case EnvKey.Single(value)    => quoted(value)
    case EnvKey.Multiple(values) => strings(values)

  private def strings(values: Chunk[String]): String = array(values)(quoted)

  private def array[A](values: Chunk[A])(encode: A => String): String =
    values.iterator.map(encode).mkString("[", ", ", "]")

  private def key(name: String): String =
    if name.matches("[a-zA-Z0-9_-]+") then name else quoted(name)

  private def secret(value: Config.Secret): String = quoted(value.stringValue)

  private def quoted(text: String): String =
    val escaped = text.flatMap:
      case '"'                                 => "\\\""
      case '\\'                                => "\\\\"
      case c if c <= '\u001f' || c == '\u007f' => f"\\u${c.toInt}%04X"
      case c                                   => c.toString
    s"\"$escaped\""
end GrokToml
