package terret.app

import terret.find.{ServerName, ToolId}
import terret.mcp.{McpStepUpAction, McpStepUpPolicy, ReadOnlyCall}
import terret.workspace.Workspace
import zio.{Chunk, Config, Duration, durationInt}

import scala.util.Try

final case class McpStepUpSettings(
    policy: McpStepUpPolicy = McpStepUpPolicy(),
    approvedReadRoots: Chunk[Workspace] = Chunk.empty,
    classifier: McpStepUpSettings.Classifier = McpStepUpSettings.Classifier.Disabled,
    classifierModel: Option[String] = None,
    classifierTimeout: Duration = 3.seconds,
)

object McpStepUpSettings:
  enum Classifier:
    case Disabled, Rules, Grok

  private def checked[A](message: String)(parse: String => Option[A]): Config[A] =
    Config.string.mapOrFail(raw => parse(raw).toRight(Config.Error.InvalidData(message = message)))

  private def boolean: Config[Boolean] =
    checked("expected a boolean value")(Config.Bool.parse(_).toOption)

  private def path: Config[Workspace] =
    checked("expected an absolute directory path")(raw =>
      Option.when(!raw.exists(ch => ch < ' ' || ch == '\u007f'))(raw).flatMap(Workspace.from(_).toOption)
    )

  private def duration(default: Duration, minimum: Duration, maximum: Duration): Config[Duration] =
    checked("expected a finite duration within the allowed range") { raw =>
      Try(Config.Duration.parse(raw.trim)).toOption
        .flatMap(_.toOption)
        .filter(d => d.compareTo(minimum) >= 0 && d.compareTo(maximum) <= 0)
    }.withDefault(default)

  private val readOnlyCall = (
    checked("expected a valid MCP server name")(ServerName.from(_).toOption).nested("server") ++
      checked("expected a valid MCP tool name")(ToolId.from(_).toOption).nested("tool")
  ).map(ReadOnlyCall.apply)

  private val classifier = checked("expected disabled, rules, or grok") {
    case "disabled" => Some(Classifier.Disabled)
    case "rules"    => Some(Classifier.Rules)
    case "grok"     => Some(Classifier.Grok)
    case _          => None
  }.withDefault(Classifier.Disabled)

  private val fields = (
    boolean.withDefault(false).nested("enabled") ++
      boolean.withDefault(false).nested("autoAllowReads") ++
      Config
        .listOf(checked("expected a Terret MCP action name")(McpStepUpAction.from))
        .withDefault(Nil)
        .nested("alwaysRequire") ++
      Config.listOf(readOnlyCall).withDefault(Nil).nested("readOnlyCalls") ++
      duration(Duration.Zero, Duration.Zero, 1.hour).nested("sessionGrantTtl") ++
      Config.listOf(path).withDefault(Nil).nested("approvedReadRoots") ++
      classifier.nested("classifier") ++
      checked("expected a nonempty Grok model key")(raw => Option.when(raw.trim.nonEmpty)(raw.trim)).optional
        .nested("classifierModel") ++
      duration(3.seconds, 1.milli, 30.seconds).nested("classifierTimeout")
  ).map { (enabled, scoped, always, calls, ttl, roots, mode, model, timeout) =>
    McpStepUpSettings(
      McpStepUpPolicy(enabled, scoped, always.toSet, calls.toSet, ttl),
      Chunk.fromIterable(roots),
      mode,
      model,
      timeout,
    )
  }

  val config: Config[McpStepUpSettings] =
    (boolean.optional ++ fields).nested("mcpStepUp").map { (legacy, structured) =>
      legacy.fold(structured)(enabled => structured.copy(policy = structured.policy.copy(enabled = enabled)))
    }
end McpStepUpSettings
