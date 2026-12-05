package terret.grok

import terret.permission.Permission
import terret.session.{
  SessionGhAdmission,
  SessionGhConnection,
  SessionGhCredential,
  SessionGhId,
  SessionGhOutcome,
  SessionGhPort,
}
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, Ref, ZIO}

object AcpMcpSpec extends ZIOSpecDefault:
  private val server = "ab" * 16
  private val pipe   = "cd" * 16

  def spec = suite("ACP session GitHub transport")(
    test("official MCP-over-ACP wins when both same-pipe transports are advertised") {
      val both = capabilities(acp = true, sdk = true, http = true, sse = true)
      val read = AcpMcp.read(both)
      assertTrue(
        AcpMcp.choose(read) == Right(AcpMcp.Transport.Official),
        read.named == Chunk("mcpCapabilities.http", "mcpCapabilities.sse", "mcpCapabilities.acp", AcpMcp.SdkFlag),
      )
    },
    test("Grok's SDK flag is the same-pipe transport when official MCP-over-ACP is absent") {
      val grok = capabilities(acp = false, sdk = true, http = true, sse = true)
      val read = AcpMcp.read(grok)
      assertTrue(AcpMcp.choose(read) == Right(AcpMcp.Transport.Sdk), !read.official, read.sdk)
    },
    test("a draft v2 session.mcp.acp object is official") {
      val draft = Json.Obj(
        "capabilities" -> Json.Obj("session" -> Json.Obj("mcp" -> Json.Obj("acp" -> Json.Obj(), "http" -> Json.Null)))
      )
      val read = AcpMcp.read(draft)
      assertTrue(AcpMcp.choose(read) == Right(AcpMcp.Transport.Official), read.named == Chunk("session.mcp.acp"))
    },
    test("streamable HTTP is the transport when no same-pipe capability is advertised") {
      val http = capabilities(acp = false, sdk = false, http = true, sse = true)
      val read = AcpMcp.read(http)
      val bare = AcpMcp.read(Json.Obj())
      assertTrue(
        AcpMcp.choose(read) == Right(AcpMcp.Transport.Http),
        AcpMcp.choose(bare) == Right(AcpMcp.Transport.Http),
        AcpMcp.choose(AcpMcp.none) == Right(AcpMcp.Transport.Http),
        read.http,
        read.sse,
      )
    },
    test("legacy SSE without streamable HTTP fails and is not a third server") {
      val sse  = capabilities(acp = false, sdk = false, http = false, sse = true)
      val read = AcpMcp.read(sse)
      assertTrue(
        AcpMcp.choose(read) == Left(AcpMcp.legacySse(read)),
        AcpMcp.legacySse(read).contains("legacy SSE"),
        AcpMcp.legacySse(read).contains("mcpCapabilities.sse"),
        !AcpMcp.legacySse(read).contains("http://"),
      )
    },
    test("an HTTP declaration carries the bearer only in the server headers") {
      val url = "http://127.0.0.1:8091/mcp"
      for
        id         <- minted
        credential <- SessionGhCredential.mint
        root       <- workspace
        params = AcpOpen.sessionNew(GrokConfig.stdio, root, Chunk.empty)
        grant  = AcpMcp.HttpGrant(url, credential)
        installed <- ZIO.fromEither(
          AcpMcp.install(
            params,
            Some(AcpMcp.Attachment(id, SessionGhConnection.trusted(pipe), AcpMcp.Transport.Http, Some(grant))),
          )
        )
        entry  = firstNamed(field(installed, "mcpServers"))
        header = entry.flatMap(field(_, "headers"))
        token  = s"Bearer ${credential.value}"
      yield assertTrue(
        entry.flatMap(field(_, "type")).contains(Json.Str("http")),
        entry.flatMap(field(_, "name")).contains(Json.Str("terret-github")),
        entry.flatMap(field(_, "url")).contains(Json.Str(url)),
        entry.exists {
          case obj: Json.Obj => obj.fields.map(_._1).toSet == Set("type", "name", "url", "headers")
          case _             => false
        },
        entry.flatMap(field(_, "command")).isEmpty,
        entry.flatMap(field(_, "env")).isEmpty,
        header.exists(bearer(token)),
        !installed.toJson.replace(credential.value, "").contains(credential.value),
      )
    },
    test("the SDK declaration keeps yoloMode and stays out of mcpServers") {
      declared(AcpMcp.Transport.Sdk).map { (params, id) =>
        assertTrue(
          field(params, "_meta").flatMap(field(_, "yoloMode")).contains(Json.Bool(true)),
          serverId(params).contains(id.value),
          !names(field(params, "mcpServers")).contains(SessionGhPort.serverName),
        )
      }
    },
    test("the official declaration is an acp mcpServers entry and does not use the SDK meta") {
      declared(AcpMcp.Transport.Official).map { (params, id) =>
        val entry = firstNamed(field(params, "mcpServers"))
        assertTrue(
          entry.flatMap(field(_, "type")).contains(Json.Str("acp")),
          entry.flatMap(field(_, "serverId")).contains(Json.Str(id.value)),
          field(params, "_meta").flatMap(field(_, AcpMcp.SdkServers)).isEmpty,
          field(params, "_meta").flatMap(field(_, "yoloMode")).contains(Json.Bool(true)),
        )
      }
    },
    test("a workspace server with the session name is refused") {
      for
        root <- workspace
        id   <- minted
        params = AcpOpen.sessionNew(
          GrokConfig.stdio,
          root,
          Chunk(McpServer.Stdio(SessionGhPort.serverName, "/bin/true", Chunk.empty, Chunk.empty)),
        )
        installed = AcpMcp.install(params, Some(attachment(id, AcpMcp.Transport.Sdk)))
      yield assertTrue(installed.left.exists(_.contains(SessionGhPort.serverName)))
    },
    test("a reverse call for another server id is refused before the binding") {
      for
        port <- recording
        id   <- minted
        bound = attachment(id, AcpMcp.Transport.Sdk)
        other = sdkCall(
          "ee" * 16,
          Json.Obj("jsonrpc" -> Json.Str("2.0"), "id" -> Json.Num(1), "method" -> Json.Str("tools/list")),
        )
        reply <- AcpMcp.answer(port, bound, AcpMcp.SdkCall, other)
        seen  <- port.seen
      yield assertTrue(
        reply == AcpMcp.Dispatch.Fail(-32602, "GitHub server id does not belong to this session"),
        seen.isEmpty,
      )
    },
    test("an SDK call returns the MCP message, and a refusal stays a message the agent can read") {
      for
        port <- recording
        id   <- minted
        bound   = attachment(id, AcpMcp.Transport.Sdk)
        message = Json.Obj("jsonrpc" -> Json.Str("2.0"), "id" -> Json.Num(4), "method" -> Json.Str("tools/list"))
        ok     <- AcpMcp.answer(port, bound, AcpMcp.SdkCall, sdkCall(id.value, message))
        _      <- port.refuse.set(Some("unknown or revoked GitHub server"))
        denied <- AcpMcp.answer(port, bound, AcpMcp.SdkCall, sdkCall(id.value, message))
      yield assertTrue(
        ok == AcpMcp.Dispatch.Done(
          Json.Obj("jsonrpc" -> Json.Str("2.0"), "id" -> Json.Num(4), "result" -> Json.Obj("tools" -> Json.Arr()))
        ),
        field(deniedResult(denied), "error")
          .flatMap(field(_, "message"))
          .contains(Json.Str("unknown or revoked GitHub server")),
      )
    },
    test("mcp/message unwraps a result and turns a refusal into an ACP registration error") {
      for
        port <- recording
        id   <- minted
        bound  = attachment(id, AcpMcp.Transport.Official)
        params = Json.Obj(
          "serverId"  -> Json.Str(id.value),
          "requestId" -> Json.Str("req-1"),
          "method"    -> Json.Str("tools/list"),
        )
        ok     <- AcpMcp.answer(port, bound, AcpMcp.OfficialCall, params)
        _      <- port.refuse.set(Some("GitHub server was declared on a different connection"))
        denied <- AcpMcp.answer(port, bound, AcpMcp.OfficialCall, params)
        other  <- AcpMcp.answer(port, bound, "session/prompt", Json.Obj())
      yield assertTrue(
        ok == AcpMcp.Dispatch.Done(Json.Obj("result" -> Json.Obj("tools" -> Json.Arr()))),
        denied == AcpMcp.Dispatch.Fail(-33001, "GitHub server was declared on a different connection"),
        other == AcpMcp.Dispatch.Skip,
      )
    },
    test("a notification has no MCP body and an empty ACP result") {
      for
        id <- minted
        bound  = attachment(id, AcpMcp.Transport.Official)
        notice = Json.Obj("serverId" -> Json.Str(id.value), "method" -> Json.Str("notifications/initialized"))
        official <- AcpMcp.answer(quiet, bound, AcpMcp.OfficialCall, notice)
        sdk      <- AcpMcp.answer(
          quiet,
          bound.copy(transport = AcpMcp.Transport.Sdk),
          AcpMcp.SdkCall,
          sdkCall(id.value, Json.Obj("jsonrpc" -> Json.Str("2.0"), "method" -> Json.Str("notifications/initialized"))),
        )
      yield assertTrue(official == AcpMcp.Dispatch.Done(Json.Obj()), sdk == AcpMcp.Dispatch.Done(Json.Obj()))
    },
  )

  private def capabilities(acp: Boolean, sdk: Boolean, http: Boolean, sse: Boolean): Json =
    Json.Obj(
      "agentCapabilities" -> Json.Obj(
        "mcpCapabilities" -> Json.Obj(
          "http" -> Json.Bool(http),
          "sse"  -> Json.Bool(sse),
          "acp"  -> Json.Bool(acp),
        )
      ),
      "_meta" -> Json.Obj(AcpMcp.SdkFlag -> Json.Bool(sdk)),
    )

  private def declared(transport: AcpMcp.Transport) =
    for
      root <- workspace
      id   <- minted
      params = AcpOpen.sessionNew(GrokConfig.stdio.withApproval(GrokApproval.Always), root, Chunk.empty)
      installed <- ZIO.fromEither(AcpMcp.install(params, Some(attachment(id, transport))))
    yield (installed, id)

  private def attachment(id: SessionGhId, transport: AcpMcp.Transport) =
    AcpMcp.Attachment(id, SessionGhConnection.trusted(pipe), transport)

  private def minted = ZIO.fromOption(SessionGhId.from(server)).orDieWith(_ => new IllegalArgumentException("server"))

  private def sdkCall(id: String, message: Json): Json =
    Json.Obj("serverId" -> Json.Str(id), "message" -> message)

  private def deniedResult(dispatch: AcpMcp.Dispatch): Json = dispatch match
    case AcpMcp.Dispatch.Done(result)                      => result
    case AcpMcp.Dispatch.Fail(_, _) | AcpMcp.Dispatch.Skip => Json.Obj()

  private def serverId(params: Json): Option[String] =
    field(params, "_meta")
      .flatMap(field(_, AcpMcp.SdkServers))
      .flatMap(namedEntry)
      .flatMap(field(_, "serverId"))
      .collect { case Json.Str(value) => value }

  private def namedEntry(json: Json): Option[Json] = json match
    case Json.Arr(items) =>
      items.collectFirst {
        Function.unlift { item =>
          field(item, "name").collect { case Json.Str(name) if name == SessionGhPort.serverName => item }
        }
      }
    case _ => None

  private def names(json: Option[Json]): Set[String] = json match
    case Some(Json.Arr(items)) =>
      items.flatMap(item => field(item, "name").collect { case Json.Str(name) => name }).toSet
    case _ => Set.empty

  private def firstNamed(json: Option[Json]): Option[Json] =
    json.flatMap(namedEntry)

  private def bearer(token: String)(json: Json): Boolean = json match
    case Json.Arr(Chunk(only)) =>
      field(only, "name").contains(Json.Str("Authorization")) && field(only, "value").contains(Json.Str(token))
    case _ => false

  private def field(json: Json, name: String): Option[Json] = json match
    case obj: Json.Obj => obj.fields.collectFirst { case (key, value) if key == name => value }
    case _             => None

  private def workspace =
    ZIO.fromEither(Workspace.from("/work")).orDieWith(_ => new IllegalArgumentException("workspace"))

  private val quiet: SessionGhPort = new:
    def bind(session: terret.session.SessionId, allow: Set[Permission], connection: SessionGhConnection) = ZIO.none
    def adopt(id: SessionGhId, connection: SessionGhConnection) = ZIO.succeed(false)
    def issue(id: SessionGhId)                                  = ZIO.none
    def admit(credential: SessionGhCredential)                  = ZIO.succeed(SessionGhAdmission.Unavailable)
    def revoke(id: SessionGhId)                                 = ZIO.unit
    def handle(id: SessionGhId, connection: SessionGhConnection, message: Json) = ZIO.succeed(SessionGhOutcome.Noted)

  private def recording: ZIO[Any, Nothing, Recording] =
    Ref.make(Chunk.empty[Json]).zip(Ref.make(Option.empty[String])).map(Recording(_, _))

  private final class Recording(calls: Ref[Chunk[Json]], val refuse: Ref[Option[String]]) extends SessionGhPort:
    def seen: ZIO[Any, Nothing, Chunk[Json]] = calls.get

    def bind(session: terret.session.SessionId, allow: Set[Permission], connection: SessionGhConnection) = ZIO.none

    def adopt(id: SessionGhId, connection: SessionGhConnection) = ZIO.succeed(false)

    def issue(id: SessionGhId) = ZIO.none

    def admit(credential: SessionGhCredential) = ZIO.succeed(SessionGhAdmission.Unavailable)

    def revoke(id: SessionGhId) = ZIO.unit

    def handle(id: SessionGhId, connection: SessionGhConnection, message: Json) =
      refuse.get.flatMap {
        case Some(detail) => ZIO.succeed(SessionGhOutcome.Refused(detail))
        case None         =>
          val reply = Json.Obj(
            "jsonrpc" -> Json.Str("2.0"),
            "id"      -> Json.Num(4),
            "result"  -> Json.Obj("tools" -> Json.Arr()),
          )
          calls.update(_ :+ message).as(SessionGhOutcome.Reply(reply))
      }
  end Recording
end AcpMcpSpec
