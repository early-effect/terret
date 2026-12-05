package terret.mcp

import terret.github.*
import zio.json.ast.Json

/** One session-scoped GitHub tool. The schema has no `session` field. */
private[mcp] enum SessionTool:
  case PrList, PrView, PrChecks, IssueList, IssueView, RunView
  case PrCreate, PrComment, PrMerge, IssueCreate, IssueComment, Push

  def wire: String = this match
    case PrList       => "gh_pr_list"
    case PrView       => "gh_pr_view"
    case PrChecks     => "gh_pr_checks"
    case IssueList    => "gh_issue_list"
    case IssueView    => "gh_issue_view"
    case RunView      => "gh_run_view"
    case PrCreate     => "gh_pr_create"
    case PrComment    => "gh_pr_comment"
    case PrMerge      => "gh_pr_merge"
    case IssueCreate  => "gh_issue_create"
    case IssueComment => "gh_issue_comment"
    case Push         => "gh_push"

  def grant: GhGrant = this match
    case PrList | PrView | PrChecks | IssueList | IssueView | RunView       => GhGrant.Read
    case PrCreate | PrComment | PrMerge | IssueCreate | IssueComment | Push => GhGrant.Write

  def action: McpStepUpAction = this match
    case PrList       => McpStepUpAction.GhPrList
    case PrView       => McpStepUpAction.GhPrView
    case PrChecks     => McpStepUpAction.GhPrChecks
    case IssueList    => McpStepUpAction.GhIssueList
    case IssueView    => McpStepUpAction.GhIssueView
    case RunView      => McpStepUpAction.GhRunView
    case PrCreate     => McpStepUpAction.GhPrCreate
    case PrComment    => McpStepUpAction.GhPrComment
    case PrMerge      => McpStepUpAction.GhPrMerge
    case IssueCreate  => McpStepUpAction.GhIssueCreate
    case IssueComment => McpStepUpAction.GhIssueComment
    case Push         => McpStepUpAction.GhPush

  def summary: String = this match
    case PrList    => s"List pull requests. $readNote"
    case PrView    => s"View one pull request. $readNote"
    case PrChecks  => s"View the checks on one pull request. $readNote"
    case IssueList => s"List issues. $readNote"
    case IssueView => s"View one issue. $readNote"
    case RunView   => s"View one workflow run. $readNote"
    case PrCreate  => s"Open a pull request. $writeNote Does not merge."
    case PrComment => s"Comment on a pull request. $writeNote"
    case PrMerge   =>
      s"Merge one pull request. $writeNote The method and the head sha are required. This does not run unless the caller asks."
    case IssueCreate  => s"Open an issue. $writeNote"
    case IssueComment => s"Comment on an issue. $writeNote"
    case Push         =>
      s"Push the current branch to the same branch on this session's origin. $writeNote Refuses detached HEAD, main, the default branch, a protected branch, and a non-fast-forward update."

  def schema: Json = this match
    case PrList =>
      SessionGhJson.obj("limit" -> SessionGhJson.integer, "state" -> SessionGhJson.prState)("limit", "state")
    case PrView    => SessionGhJson.obj("number" -> SessionGhJson.integer)("number")
    case PrChecks  => SessionGhJson.obj("number" -> SessionGhJson.integer)("number")
    case IssueList =>
      SessionGhJson.obj("limit" -> SessionGhJson.integer, "state" -> SessionGhJson.issueState)("limit", "state")
    case IssueView => SessionGhJson.obj("number" -> SessionGhJson.integer)("number")
    case RunView   => SessionGhJson.obj("id" -> SessionGhJson.integer)("id")
    case PrCreate  =>
      SessionGhJson.obj(
        "title" -> SessionGhJson.string,
        "body"  -> SessionGhJson.string,
        "base"  -> SessionGhJson.string,
        "head"  -> SessionGhJson.string,
      )("title", "body")
    case PrComment =>
      SessionGhJson.obj("number" -> SessionGhJson.integer, "body" -> SessionGhJson.string)("number", "body")
    case PrMerge =>
      SessionGhJson.obj(
        "number" -> SessionGhJson.integer,
        "method" -> SessionGhJson.merge,
        "sha"    -> SessionGhJson.string,
      )("number", "method", "sha")
    case IssueCreate =>
      SessionGhJson.obj("title" -> SessionGhJson.string, "body" -> SessionGhJson.string)("title", "body")
    case IssueComment =>
      SessionGhJson.obj("number" -> SessionGhJson.integer, "body" -> SessionGhJson.string)("number", "body")
    case Push => SessionGhJson.obj()()

  def decode(args: Json): Either[SessionArg, SessionCall] = this match
    case PrList =>
      for
        map   <- SessionGhJson.fields(args, Set("limit", "state"))
        limit <- SessionGhJson.required(map, "limit").flatMap(SessionGhJson.int(_, "limit"))
        state <- SessionGhJson.required(map, "state").flatMap(SessionGhJson.oneOf(_, "state", SessionGhJson.pull))
      yield SessionCall.Op(GhOp.PrList(limit, state))
    case PrView =>
      SessionGhJson.fields(args, Set("number")).flatMap { map =>
        SessionGhJson
          .required(map, "number")
          .flatMap(SessionGhJson.int(_, "number"))
          .map(n => SessionCall.Op(GhOp.PrView(n)))
      }
    case PrChecks =>
      SessionGhJson.fields(args, Set("number")).flatMap { map =>
        SessionGhJson
          .required(map, "number")
          .flatMap(SessionGhJson.int(_, "number"))
          .map(n => SessionCall.Op(GhOp.PrChecks(n)))
      }
    case IssueList =>
      for
        map   <- SessionGhJson.fields(args, Set("limit", "state"))
        limit <- SessionGhJson.required(map, "limit").flatMap(SessionGhJson.int(_, "limit"))
        state <- SessionGhJson.required(map, "state").flatMap(SessionGhJson.oneOf(_, "state", SessionGhJson.issue))
      yield SessionCall.Op(GhOp.IssueList(limit, state))
    case IssueView =>
      SessionGhJson.fields(args, Set("number")).flatMap { map =>
        SessionGhJson
          .required(map, "number")
          .flatMap(SessionGhJson.int(_, "number"))
          .map(n => SessionCall.Op(GhOp.IssueView(n)))
      }
    case RunView =>
      SessionGhJson.fields(args, Set("id")).flatMap { map =>
        SessionGhJson
          .required(map, "id")
          .flatMap(SessionGhJson.long(_, "id"))
          .map(id => SessionCall.Op(GhOp.RunView(id)))
      }
    case PrCreate =>
      for
        map   <- SessionGhJson.fields(args, Set("title", "body", "base", "head"))
        title <- SessionGhJson.required(map, "title").flatMap(SessionGhJson.text(_, "title"))
        body  <- SessionGhJson.required(map, "body").flatMap(SessionGhJson.text(_, "body"))
        base  <- SessionGhJson.optional(map, "base")
        head  <- SessionGhJson.optional(map, "head")
      yield SessionCall.Op(GhOp.PrCreate(title, body, base, head))
    case PrComment =>
      for
        map    <- SessionGhJson.fields(args, Set("number", "body"))
        number <- SessionGhJson.required(map, "number").flatMap(SessionGhJson.int(_, "number"))
        body   <- SessionGhJson.required(map, "body").flatMap(SessionGhJson.text(_, "body"))
      yield SessionCall.Op(GhOp.PrComment(number, body))
    case PrMerge =>
      for
        map    <- SessionGhJson.fields(args, Set("number", "method", "sha"))
        number <- SessionGhJson.required(map, "number").flatMap(SessionGhJson.int(_, "number"))
        method <- SessionGhJson.required(map, "method").flatMap(SessionGhJson.oneOf(_, "method", SessionGhJson.method))
        sha    <- SessionGhJson.required(map, "sha").flatMap(SessionGhJson.text(_, "sha"))
      yield SessionCall.Op(GhOp.PrMerge(number, method, sha))
    case IssueCreate =>
      for
        map   <- SessionGhJson.fields(args, Set("title", "body"))
        title <- SessionGhJson.required(map, "title").flatMap(SessionGhJson.text(_, "title"))
        body  <- SessionGhJson.required(map, "body").flatMap(SessionGhJson.text(_, "body"))
      yield SessionCall.Op(GhOp.IssueCreate(title, body))
    case IssueComment =>
      for
        map    <- SessionGhJson.fields(args, Set("number", "body"))
        number <- SessionGhJson.required(map, "number").flatMap(SessionGhJson.int(_, "number"))
        body   <- SessionGhJson.required(map, "body").flatMap(SessionGhJson.text(_, "body"))
      yield SessionCall.Op(GhOp.IssueComment(number, body))
    case Push =>
      SessionGhJson.fields(args, Set.empty).map(_ => SessionCall.Push)

  private val readNote =
    "Needs GitHubRead on this session and a gh read grant. The repository is this session's origin."
  private val writeNote =
    "Needs GitHubWrite on this session and a gh write grant. The repository is this session's origin. write does not include read."
end SessionTool

private[mcp] enum SessionCall:
  case Op(op: GhOp)
  case Push

/** A tool argument that does not match the schema. Text is rendered at the RPC boundary. */
private[mcp] enum SessionArg:
  case NotObject
  case BoundSession
  case Unexpected(name: String)
  case Duplicate(name: String)
  case Missing(name: String)
  case Empty(name: String)
  case NotString(name: String)
  case NotInteger(name: String)
  case NotAllowed(name: String)

private[mcp] object SessionGhJson:
  val integer: Json    = Json.Obj("type" -> Json.Str("integer"))
  val string: Json     = Json.Obj("type" -> Json.Str("string"))
  val prState: Json    = enumerated("Open", "Closed", "Merged", "All")
  val issueState: Json = enumerated("Open", "Closed", "All")
  val merge: Json      = enumerated("Merge", "Squash", "Rebase")

  def obj(properties: (String, Json)*)(required: String*): Json =
    Json.Obj(
      "type"                 -> Json.Str("object"),
      "properties"           -> Json.Obj(properties*),
      "required"             -> Json.Arr(required.map(Json.Str(_))*),
      "additionalProperties" -> Json.Bool(false),
    )

  def fields(json: Json, allowed: Set[String]): Either[SessionArg, Map[String, Json]] =
    json match
      case obj: Json.Obj =>
        obj.fields.foldLeft[Either[SessionArg, Map[String, Json]]](Right(Map.empty)) { (acc, field) =>
          acc.flatMap { got =>
            val (key, value) = field
            if key == "session" then Left(SessionArg.BoundSession)
            else if !allowed.contains(key) then Left(SessionArg.Unexpected(key))
            else if got.contains(key) then Left(SessionArg.Duplicate(key))
            else Right(got.updated(key, value))
          }
        }
      case _ => Left(SessionArg.NotObject)

  def required(map: Map[String, Json], key: String): Either[SessionArg, Json] =
    map.get(key).toRight(SessionArg.Missing(key))

  def optional(map: Map[String, Json], key: String): Either[SessionArg, Option[String]] =
    map.get(key) match
      case None        => Right(None)
      case Some(value) => text(value, key).map(Some(_))

  def int(json: Json, key: String): Either[SessionArg, Int] =
    whole(json, key).flatMap { number =>
      if number.isValidInt then Right(number.toInt) else Left(SessionArg.NotInteger(key))
    }

  def long(json: Json, key: String): Either[SessionArg, Long] =
    whole(json, key).flatMap { number =>
      if number.isValidLong then Right(number.toLong) else Left(SessionArg.NotInteger(key))
    }

  def text(json: Json, key: String): Either[SessionArg, String] =
    json match
      case Json.Str(value) if value.nonEmpty => Right(value)
      case Json.Str(_)                       => Left(SessionArg.Empty(key))
      case _                                 => Left(SessionArg.NotString(key))

  def oneOf[A](json: Json, key: String, parse: String => Option[A]): Either[SessionArg, A] =
    text(json, key).flatMap(value => parse(value).toRight(SessionArg.NotAllowed(key)))

  def pull(name: String): Option[PrState] = name match
    case "Open"   => Some(PrState.Open)
    case "Closed" => Some(PrState.Closed)
    case "Merged" => Some(PrState.Merged)
    case "All"    => Some(PrState.All)
    case _        => None

  def issue(name: String): Option[IssueState] = name match
    case "Open"   => Some(IssueState.Open)
    case "Closed" => Some(IssueState.Closed)
    case "All"    => Some(IssueState.All)
    case _        => None

  def method(name: String): Option[MergeMethod] = name match
    case "Merge"  => Some(MergeMethod.Merge)
    case "Squash" => Some(MergeMethod.Squash)
    case "Rebase" => Some(MergeMethod.Rebase)
    case _        => None

  private def enumerated(values: String*): Json =
    Json.Obj("type" -> Json.Str("string"), "enum" -> Json.Arr(values.map(Json.Str(_))*))

  private def whole(json: Json, key: String): Either[SessionArg, BigDecimal] =
    json match
      case Json.Num(number) if number.scale <= 0 => Right(number)
      case _                                     => Left(SessionArg.NotInteger(key))
end SessionGhJson
