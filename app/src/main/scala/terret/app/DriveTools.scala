package terret.app

import terret.catalog.{Route, Worker}
import zio.Chunk
import zio.json.ast.Json

/** The jobs a drive route adds to the client's tools. `open` carries a worker key only when the alias selected one. */
object DriveTools:
  enum Reject:
    case ToolsNotArray

  def attach(
      fields: Chunk[(String, Json)],
      route: Route,
      worker: Worker,
  ): Either[Reject, Chunk[(String, Json)]] =
    val added = tools(route, worker)
    if added.isEmpty then Right(fields)
    else
      fields.collectFirst { case ("tools", value) => value } match
        case None                     => Right(fields :+ ("tools" -> Json.Arr(added)))
        case Some(Json.Arr(existing)) =>
          Right(fields.map {
            case ("tools", _) => "tools" -> Json.Arr(existing ++ added)
            case kept         => kept
          })
        case Some(_) => Left(Reject.ToolsNotArray)

  private def tools(route: Route, worker: Worker): Chunk[Json] =
    val read = Chunk(find, status, exportLog, inspect)
    route match
      case Route.Proxy    => Chunk.empty
      case Route.Drive    => read
      case Route.DriveRun => read ++ Chunk(open(worker), run)

  private def find: Json =
    function(
      "find",
      "Search the indexed MCP tools. Hits are only tools the grant allows.",
      obj(
        "type"       -> Json.Str("object"),
        "properties" -> obj("query" -> string, "k" -> integer),
        "required"   -> strings("query", "k"),
      ),
    )

  private def status: Json =
    function(
      "status",
      "Return the session state, including the outcome once the turn has settled.",
      sessionObject,
    )

  private def exportLog: Json =
    function(
      "export",
      "Return the retained log. after is exclusive. milestones keeps milestone events. latest keeps the newest N.",
      obj(
        "type"       -> Json.Str("object"),
        "properties" -> obj(
          "session"    -> string,
          "after"      -> integer,
          "milestones" -> bool,
          "latest"     -> integer,
        ),
        "required" -> strings("session"),
      ),
    )

  private def inspect: Json =
    function(
      "inspect",
      "Read the harness adapter's capabilities. The input is empty. The call changes nothing.",
      obj("type" -> Json.Str("object"), "properties" -> obj(), "required" -> Json.Arr()),
    )

  private def open(worker: Worker): Json =
    val properties = worker match
      case Worker.Unset =>
        obj("workspace" -> string, "allow" -> allow)
      case Worker.Selected(key) =>
        obj("workspace" -> string, "allow" -> allow, "model" -> obj("const" -> Json.Str(key.value)))
    val required = worker match
      case Worker.Unset       => strings("workspace", "allow")
      case Worker.Selected(_) => strings("workspace", "allow", "model")
    function(
      "open",
      "Start a session on a workspace. Omit model only when this tool does not require one.",
      obj("type" -> Json.Str("object"), "properties" -> properties, "required" -> required),
    )

  private def run: Json =
    function(
      "run",
      "Accept a prompt and start the turn. The result names the session id. " +
        "Chat Stop does not stop the turn. cancel stops the turn.",
      obj(
        "type"       -> Json.Str("object"),
        "properties" -> obj("session" -> string, "prompt" -> string),
        "required"   -> strings("session", "prompt"),
      ),
    )

  private def function(name: String, description: String, parameters: Json): Json =
    obj(
      "type"     -> Json.Str("function"),
      "function" -> obj(
        "name"        -> Json.Str(name),
        "description" -> Json.Str(description),
        "parameters"  -> parameters,
      ),
    )

  private def allow: Json =
    obj(
      "type"  -> Json.Str("array"),
      "items" -> obj(
        "type" -> Json.Str("string"),
        "enum" -> strings(
          "ReadWorkspace",
          "WriteWorkspace",
          "RunCommands",
          "Network",
          "SpawnSubagents",
          "GitHubRead",
          "GitHubWrite",
        ),
      ),
    )

  private val string  = obj("type" -> Json.Str("string"))
  private val integer = obj("type" -> Json.Str("integer"))
  private val bool    = obj("type" -> Json.Str("boolean"))

  private def sessionObject: Json =
    obj("type" -> Json.Str("object"), "properties" -> obj("session" -> string), "required" -> strings("session"))

  private def obj(fields: (String, Json)*): Json.Obj =
    Json.Obj(Chunk.fromIterable(fields))

  private def strings(values: String*): Json =
    Json.Arr(Chunk.fromIterable(values).map[Json](Json.Str(_)))
end DriveTools
