package terret.grok

import terret.session.{SessionGhConnection, SessionGhCredential, SessionGhId, SessionGhOutcome, SessionGhPort}
import zio.json.ast.Json
import zio.{Chunk, UIO, ZIO}

/** Same-pipe MCP for one session. Official `mcp/message` wins over Grok's SDK reverse channel. */
object AcpMcp:
  val SdkFlag: String      = "x.ai/mcp/sdk"
  val SdkServers: String   = "x.ai/mcp/servers"
  val SdkCall: String      = "x.ai/mcp/sdk_call"
  val OfficialCall: String = "mcp/message"

  private val InvalidParams = -32602
  private val Internal      = -32603
  private val Unavailable   = -33001

  enum Transport:
    case Official, Sdk, Http

  enum Dispatch:
    case Done(result: Json)
    case Fail(code: Int, message: String)
    case Skip

  final case class Advertised(
      official: Boolean,
      sdk: Boolean,
      http: Boolean,
      sse: Boolean,
      named: Chunk[String],
  )

  /** The bearer is written only into this session's `session/new` and `session/load` headers. */
  final case class HttpGrant(url: String, credential: SessionGhCredential)

  final case class Attachment(
      id: SessionGhId,
      connection: SessionGhConnection,
      transport: Transport,
      http: Option[HttpGrant] = None,
  )

  val none: Advertised = Advertised(false, false, false, false, Chunk.empty)

  def read(result: Json): Advertised =
    val root      = JsonFields.obj(result)
    val agent     = root.flatMap(JsonFields.field(_, "agentCapabilities")).flatMap(JsonFields.obj)
    val v1        = agent.flatMap(JsonFields.field(_, "mcpCapabilities")).flatMap(JsonFields.obj)
    val caps      = root.flatMap(JsonFields.field(_, "capabilities")).flatMap(JsonFields.obj)
    val session   = caps.flatMap(JsonFields.field(_, "session")).flatMap(JsonFields.obj)
    val v2        = session.flatMap(JsonFields.field(_, "mcp")).flatMap(JsonFields.obj)
    val meta      = root.flatMap(JsonFields.field(_, "_meta")).flatMap(JsonFields.obj)
    val agentMeta = agent.flatMap(JsonFields.field(_, "_meta")).flatMap(JsonFields.obj)
    val sdk       = truth(meta, SdkFlag) || truth(agentMeta, SdkFlag)
    val official  = present(v1, "acp") || present(v2, "acp")
    val http      = present(v1, "http") || present(v2, "http")
    val sse       = present(v1, "sse") || present(v2, "sse")
    val named     = Chunk.fromIterable(
      List(
        Option.when(present(v1, "http"))("mcpCapabilities.http"),
        Option.when(present(v1, "sse"))("mcpCapabilities.sse"),
        Option.when(present(v1, "stdio"))("mcpCapabilities.stdio"),
        Option.when(present(v1, "acp"))("mcpCapabilities.acp"),
        Option.when(present(v2, "http"))("session.mcp.http"),
        Option.when(present(v2, "sse"))("session.mcp.sse"),
        Option.when(present(v2, "stdio"))("session.mcp.stdio"),
        Option.when(present(v2, "acp"))("session.mcp.acp"),
        Option.when(sdk)(SdkFlag),
      ).flatten
    )
    Advertised(official, sdk, http, sse, named)

  /** Same-pipe when the agent advertised it. Otherwise streamable HTTP. Legacy SSE is not a server. */
  def choose(advertised: Advertised): Either[String, Transport] =
    if advertised.official then Right(Transport.Official)
    else if advertised.sdk then Right(Transport.Sdk)
    else if advertised.sse && !advertised.http then Left(legacySse(advertised))
    else Right(Transport.Http)

  def legacySse(advertised: Advertised): String =
    val shown = if advertised.named.isEmpty then "none" else advertised.named.mkString(", ")
    s"GitHub tools cannot use legacy SSE without streamable HTTP. Advertised: $shown."

  val listenerMissing: String =
    "GitHub tools need the session HTTP listener, and terret.sessionGh.port is not set."

  def install(params: Json, attachment: Option[Attachment]): Either[String, Json] =
    attachment match
      case None        => Right(params)
      case Some(bound) =>
        JsonFields.obj(params).toRight("session parameters are not an object").flatMap { root =>
          if declaredNames(root).contains(SessionGhPort.serverName) then
            Left(s"workspace MCP server ${SessionGhPort.serverName} conflicts with the session GitHub server")
          else
            bound.transport match
              case Transport.Official => Right(addOfficial(root, bound.id))
              case Transport.Sdk      => Right(addSdk(root, bound.id))
              case Transport.Http     =>
                bound.http.toRight(listenerMissing).map(grant => addHttp(root, grant))
        }

  def answer(port: SessionGhPort, attachment: Attachment, method: String, params: Json): UIO[Dispatch] =
    if method == SdkCall then sdk(port, attachment, params)
    else if method == OfficialCall then official(port, attachment, params)
    else ZIO.succeed(Dispatch.Skip)

  private def sdk(port: SessionGhPort, attachment: Attachment, params: Json): UIO[Dispatch] =
    JsonFields.obj(params) match
      case None       => ZIO.succeed(Dispatch.Fail(InvalidParams, "x.ai/mcp/sdk_call parameters must be an object"))
      case Some(body) =>
        (JsonFields.str(body, "serverId"), JsonFields.field(body, "message")) match
          case (Some(server), _) if server != attachment.id.value =>
            ZIO.succeed(Dispatch.Fail(InvalidParams, "GitHub server id does not belong to this session"))
          case (Some(_), Some(message: Json.Obj)) =>
            port.handle(attachment.id, attachment.connection, message).map {
              case SessionGhOutcome.Reply(json)     => Dispatch.Done(json)
              case SessionGhOutcome.Noted           => Dispatch.Done(Json.Obj())
              case SessionGhOutcome.Refused(detail) => Dispatch.Done(rpcError(message, detail))
            }
          case _ =>
            ZIO.succeed(Dispatch.Fail(InvalidParams, "x.ai/mcp/sdk_call needs serverId and a message object"))

  private def official(port: SessionGhPort, attachment: Attachment, params: Json): UIO[Dispatch] =
    JsonFields.obj(params) match
      case None       => ZIO.succeed(Dispatch.Fail(InvalidParams, "mcp/message parameters must be an object"))
      case Some(body) =>
        val server    = JsonFields.str(body, "serverId")
        val requestId = JsonFields.str(body, "requestId").filter(_.nonEmpty)
        val method    = JsonFields.str(body, "method").filter(_.nonEmpty)
        (server, requestId, method) match
          case (Some(id), _, _) if id != attachment.id.value =>
            ZIO.succeed(Dispatch.Fail(InvalidParams, "GitHub server id does not belong to this session"))
          case (Some(_), _, Some(name)) if name.startsWith("notifications/") =>
            deliver(port, attachment, notification(name, JsonFields.field(body, "params")))
          case (Some(_), Some(id), Some(name)) =>
            deliver(port, attachment, rpcRequest(id, name, JsonFields.field(body, "params")))
          case _ =>
            ZIO.succeed(Dispatch.Fail(InvalidParams, "mcp/message needs serverId, requestId, and method"))

  private def deliver(port: SessionGhPort, attachment: Attachment, request: Json): UIO[Dispatch] =
    port.handle(attachment.id, attachment.connection, request).map {
      case SessionGhOutcome.Refused(detail) => Dispatch.Fail(Unavailable, detail)
      case SessionGhOutcome.Noted           => Dispatch.Done(Json.Obj())
      case SessionGhOutcome.Reply(json)     => unwrap(json)
    }

  private def notification(method: String, params: Option[Json]): Json =
    val base = List("jsonrpc" -> Json.Str("2.0"), "method" -> Json.Str(method))
    Json.Obj((base ++ params.map("params" -> _).toList)*)

  private def unwrap(json: Json): Dispatch =
    JsonFields.obj(json) match
      case Some(body) =>
        (JsonFields.field(body, "result"), JsonFields.field(body, "error")) match
          case (Some(result), _)   => Dispatch.Done(Json.Obj("result" -> result))
          case (None, Some(error)) => Dispatch.Done(Json.Obj("error" -> error))
          case _                   => Dispatch.Fail(Internal, "the GitHub server returned no MCP result")
      case None => Dispatch.Fail(Internal, "the GitHub server returned no MCP result")

  private def rpcRequest(id: String, method: String, params: Option[Json]): Json =
    val base = List(
      "jsonrpc" -> Json.Str("2.0"),
      "id"      -> Json.Str(id),
      "method"  -> Json.Str(method),
    )
    Json.Obj((base ++ params.map("params" -> _).toList)*)

  private def rpcError(message: Json.Obj, detail: String): Json =
    val id    = JsonFields.field(message, "id").filter(_ != Json.Null)
    val error = Json.Obj("code" -> Json.Num(-32000), "message" -> Json.Str(detail))
    Json.Obj((List("jsonrpc" -> Json.Str("2.0"), "error" -> error) ++ id.map("id" -> _).toList)*)

  private def addOfficial(root: Json.Obj, id: SessionGhId): Json =
    val entry = Json.Obj(
      "type"     -> Json.Str("acp"),
      "name"     -> Json.Str(SessionGhPort.serverName),
      "serverId" -> Json.Str(id.value),
    )
    append(root, "mcpServers", entry)

  private def addHttp(root: Json.Obj, grant: HttpGrant): Json =
    val entry = Json.Obj(
      "type"    -> Json.Str("http"),
      "name"    -> Json.Str(SessionGhPort.serverName),
      "url"     -> Json.Str(grant.url),
      "headers" -> Json.Arr(
        Json.Obj(
          "name"  -> Json.Str("Authorization"),
          "value" -> Json.Str(s"Bearer ${grant.credential.value}"),
        )
      ),
    )
    append(root, "mcpServers", entry)

  private def addSdk(root: Json.Obj, id: SessionGhId): Json =
    val entry = Json.Obj(
      "name"     -> Json.Str(SessionGhPort.serverName),
      "serverId" -> Json.Str(id.value),
    )
    val meta = JsonFields.field(root, "_meta").flatMap(JsonFields.obj).getOrElse(Json.Obj())
    upsert(root, "_meta", append(meta, SdkServers, entry))

  private def declaredNames(root: Json.Obj): Set[String] =
    val servers = names(JsonFields.field(root, "mcpServers"))
    val meta    = JsonFields.field(root, "_meta").flatMap(JsonFields.obj)
    val sdk     = names(meta.flatMap(JsonFields.field(_, SdkServers)))
    (servers ++ sdk).toSet

  private def names(json: Option[Json]): Chunk[String] = json match
    case Some(Json.Arr(items)) => items.flatMap(nameOf)
    case _                     => Chunk.empty

  private def nameOf(json: Json): Option[String] =
    JsonFields.obj(json).flatMap(JsonFields.str(_, "name")).filter(_.nonEmpty)

  private def append(obj: Json.Obj, key: String, entry: Json): Json.Obj =
    val current = JsonFields.field(obj, key) match
      case Some(Json.Arr(items)) => items
      case _                     => Chunk.empty
    upsert(obj, key, Json.Arr(current :+ entry))

  private def upsert(obj: Json.Obj, key: String, value: Json): Json.Obj =
    Json.Obj((obj.fields.filterNot(_._1 == key) :+ (key -> value))*)

  private def truth(source: Option[Json.Obj], key: String): Boolean =
    source.flatMap(JsonFields.field(_, key)).contains(Json.Bool(true))

  private def present(source: Option[Json.Obj], key: String): Boolean =
    source.flatMap(JsonFields.field(_, key)) match
      case None | Some(Json.Null) | Some(Json.Bool(false)) => false
      case Some(_)                                         => true
end AcpMcp
