package terret.mcp

import terret.github.GhGrant
import terret.session.SessionGhPort
import zio.json.ast.Json
import zio.{Chunk, IO, UIO, ZIO}

/** MCP JSON-RPC for the session GitHub server. Tool failures are results with `isError`. */
private[mcp] object SessionGhRpc:
  private val Protocol = "2024-11-05"

  def answer(message: Json, granted: Set[GhGrant], call: (SessionTool, Json) => IO[String, String]): UIO[Json] =
    message match
      case obj: Json.Obj =>
        val id     = field(obj, "id").filter(_ != Json.Null)
        val method = field(obj, "method").collect { case Json.Str(name) if name.nonEmpty => name }
        val params = field(obj, "params").getOrElse(Json.Obj())
        method match
          case None                                        => ZIO.succeed(fail(id, -32600, "request has no method"))
          case Some("initialize")                          => ZIO.succeed(ok(id, initialized(params)))
          case Some("ping")                                => ZIO.succeed(ok(id, Json.Obj()))
          case Some(name) if name.startsWith("notifications/") => ZIO.succeed(ok(id, Json.Obj()))
          case Some("tools/list")                          => ZIO.succeed(ok(id, listed(granted)))
          case Some("tools/call")                          => invoked(id, params, granted, call)
          case Some(name)                                  => ZIO.succeed(fail(id, -32601, s"unknown method $name"))
      case _ => ZIO.succeed(fail(None, -32600, "request is not a JSON-RPC object"))

  private def invoked(
      id: Option[Json],
      params: Json,
      granted: Set[GhGrant],
      call: (SessionTool, Json) => IO[String, String],
  ): UIO[Json] =
    params match
      case obj: Json.Obj =>
        field(obj, "name").collect { case Json.Str(name) if name.nonEmpty => name } match
          case None => ZIO.succeed(fail(id, -32602, "tools/call needs a name"))
          case Some(name) =>
            SessionTool.values.find(_.wire == name) match
              case None => ZIO.succeed(toolResult(id, s"unknown tool $name", failed = true))
              case Some(tool) if !granted.contains(tool.grant) =>
                ZIO.succeed(toolResult(id, s"${tool.wire} needs GitHub ${tool.grant.name} on this session", failed = true))
              case Some(tool) =>
                val args = field(obj, "arguments").getOrElse(Json.Obj())
                call(tool, args).fold(error => toolResult(id, error, failed = true), text => toolResult(id, text, failed = false))
      case _ => ZIO.succeed(fail(id, -32602, "tools/call parameters must be an object"))

  private def listed(granted: Set[GhGrant]): Json =
    val tools = Chunk.fromIterable(SessionTool.values).filter(tool => granted.contains(tool.grant)).map { tool =>
      Json.Obj(
        "name"        -> Json.Str(tool.wire),
        "description" -> Json.Str(tool.summary),
        "inputSchema" -> tool.schema,
      )
    }
    Json.Obj("tools" -> Json.Arr(tools*))

  private def initialized(params: Json): Json =
    val version = params match
      case obj: Json.Obj =>
        field(obj, "protocolVersion") match
          case Some(Json.Str(text)) if text.nonEmpty => text
          case _                                     => Protocol
      case _ => Protocol
    Json.Obj(
      "protocolVersion" -> Json.Str(version),
      "capabilities"    -> Json.Obj("tools" -> Json.Obj("listChanged" -> Json.Bool(false))),
      "serverInfo"      -> Json.Obj(
        "name"    -> Json.Str(SessionGhPort.serverName),
        "version" -> Json.Str("0"),
      ),
    )

  private def toolResult(id: Option[Json], text: String, failed: Boolean): Json =
    ok(
      id,
      Json.Obj(
        "content" -> Json.Arr(Json.Obj("type" -> Json.Str("text"), "text" -> Json.Str(text))),
        "isError" -> Json.Bool(failed),
      ),
    )

  private def ok(id: Option[Json], result: Json): Json =
    envelope(id, "result" -> result)

  private def fail(id: Option[Json], code: Int, message: String): Json =
    envelope(
      id,
      "error" -> Json.Obj("code" -> Json.Num(BigDecimal(code)), "message" -> Json.Str(message)),
    )

  private def envelope(id: Option[Json], body: (String, Json)): Json =
    val fields = Chunk("jsonrpc" -> Json.Str("2.0")) ++ id.fold(Chunk.empty[(String, Json)])(value =>
      Chunk("id" -> value)
    ) ++ Chunk(body)
    Json.Obj(fields*)

  private def field(obj: Json.Obj, name: String): Option[Json] =
    obj.fields.collectFirst { case (key, value) if key == name => value }
end SessionGhRpc
