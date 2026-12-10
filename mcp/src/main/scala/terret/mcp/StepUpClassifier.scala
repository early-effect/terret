package terret.mcp

import terret.permission.Permission
import zio.{Duration, IO, UIO, ULayer, URIO, ZIO, ZLayer}
import zio.json.*
import zio.json.ast.Json

/** Advisory classification for prepared requests. The authorization policy still owns grants and hard ceilings. */
trait StepUpClassifier:
  def classify(input: StepUpClassifier.Input): UIO[StepUpClassifier.Decision]

object StepUpClassifier:
  /** Only server-derived facts belong here. Keep identifiers, prompts, arguments, and credentials out of the input. */
  final case class Input(
      action: McpStepUpAction,
      readOnly: Boolean = false,
      permissions: Set[Permission] = Set.empty,
  )

  enum Decision(val reason: Reason):
    case Allow(why: Reason)         extends Decision(why)
    case RequireStepUp(why: Reason) extends Decision(why)
    case Deny(why: Reason)          extends Decision(why)

  enum Reason(val message: String):
    case Disabled         extends Reason("classifier disabled")
    case ReadOnly         extends Reason("verified read-only operation")
    case Mutation         extends Reason("operation may change state")
    case AppCatalog       extends Reason("the app edits the alias catalog")
    case AgentCatalog     extends Reason("an agent registers an alias and stores no secret")
    case UnknownTool      extends Reason("delegated tool is not verified read-only")
    case ModelAllowed     extends Reason("model classified the operation as low risk")
    case ModelStepUp      extends Reason("model classified the operation as requiring approval")
    case ModelDenied      extends Reason("model classified the operation as denied")
    case ModelUnavailable extends Reason("classification model unavailable")
    case ModelInvalid     extends Reason("invalid classification model response")
    case ModelTimeout     extends Reason("classification model timed out")
    case ClassifierDefect extends Reason("classification failed")

  enum ModelError:
    case Unavailable, InvalidResponse

  type Model = (String, String) => IO[ModelError, String]
  type Rule  = Input => Option[Decision]

  def classify(input: Input): URIO[StepUpClassifier, Decision] =
    ZIO.serviceWithZIO[StepUpClassifier](_.classify(input))

  val disabled: StepUpClassifier = _ => ZIO.succeed(Decision.Allow(Reason.Disabled))

  val layer: ULayer[StepUpClassifier] = ZLayer.succeed(disabled)

  val deterministic: StepUpClassifier = rulesFirst(rule, _ => ZIO.succeed(unverified))

  val deterministicLayer: ULayer[StepUpClassifier] = ZLayer.succeed(deterministic)

  def stub(decision: Decision): StepUpClassifier = _ => ZIO.succeed(decision)

  def stubLayer(decision: Decision): ULayer[StepUpClassifier] = ZLayer.succeed(stub(decision))

  def rulesFirst(rule: Rule, fallback: StepUpClassifier): StepUpClassifier = input =>
    ZIO
      .suspendSucceed(rule(input).fold(fallback.classify(input))(ZIO.succeed(_)))
      .catchAllDefect(_ => ZIO.succeed(Decision.RequireStepUp(Reason.ClassifierDefect)))

  def withModel(model: Model, timeout: Duration): StepUpClassifier = rulesFirst(rule, modelBacked(model, timeout))

  def modelBacked(model: Model, timeout: Duration): StepUpClassifier = input =>
    if timeout.isZero || timeout.isNegative || timeout == Duration.Infinity then
      ZIO.succeed(Decision.RequireStepUp(Reason.ModelTimeout))
    else
      ZIO
        .suspendSucceed(model(instructions, metadata(input)))
        .map(parse)
        .disconnect
        .timeout(timeout)
        .map(_.getOrElse(Decision.RequireStepUp(Reason.ModelTimeout)))
        .catchAllCause { cause =>
          if cause.isInterruptedOnly then ZIO.interrupt
          else
            val reason = cause.failureOption match
              case Some(ModelError.Unavailable)     => Reason.ModelUnavailable
              case Some(ModelError.InvalidResponse) => Reason.ModelInvalid
              case None                             => Reason.ClassifierDefect
            ZIO.succeed(Decision.RequireStepUp(reason))
        }

  private val unverified = Decision.RequireStepUp(Reason.UnknownTool)

  private def rule(input: Input): Option[Decision] =
    import McpStepUpAction.*
    input.action match
      case Find | Status | Export | Inspect | ListSessions | Models => Some(Decision.Allow(Reason.ReadOnly))
      case UpsertAlias | DeleteAlias                                => Some(Decision.Allow(Reason.AppCatalog))
      case RegisterAlias                                            => Some(Decision.Allow(Reason.AgentCatalog))
      case Open | GhPrList | GhPrView | GhPrChecks | GhIssueList | GhIssueView | GhRunView =>
        Some(if input.readOnly then Decision.Allow(Reason.ReadOnly) else Decision.RequireStepUp(Reason.Mutation))
      case Call if input.readOnly => Some(Decision.Allow(Reason.ReadOnly))
      case Call                   => None
      case Run | Resume | Cancel | Close | RemoveWorktree | GhPush | GhPrMerge | GhPrCreate | GhIssueCreate |
          GhPrComment | GhIssueComment =>
        Some(Decision.RequireStepUp(Reason.Mutation))

  private val instructions =
    "Classify a prepared MCP action using the supplied structured metadata. " +
      "Unverified delegated operations may change state. Treat an empty permission list as unknown. " +
      "If uncertain, require approval. Return exactly one token: allow, require_step_up, or deny."

  private def metadata(input: Input): String =
    val permissions = Permission.values.iterator.filter(input.permissions).map(p => Json.Str(p.toString)).toList
    Json
      .Obj(
        "action"      -> Json.Str(input.action.toolName),
        "readOnly"    -> Json.Bool(input.readOnly),
        "permissions" -> Json.Arr(permissions*),
      )
      .toJson

  private val token = """[ \t\r\n]*(allow|require_step_up|deny)[ \t\r\n]*""".r

  private def parse(text: String): Decision = text match
    case token("allow")           => Decision.Allow(Reason.ModelAllowed)
    case token("require_step_up") => Decision.RequireStepUp(Reason.ModelStepUp)
    case token("deny")            => Decision.Deny(Reason.ModelDenied)
    case _                        => Decision.RequireStepUp(Reason.ModelInvalid)
end StepUpClassifier
