package terret.grok

import terret.harness.{HarnessFailure, ProtocolFault}
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy}
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.{Chunk, Scope, ZIO, ZLayer}

trait AcpOpen:
  def open(
      workspace: Workspace,
      policy: PermissionPolicy,
      ceiling: Ceiling,
      mcp: McpPolicy,
      network: NetworkPolicy,
      model: Option[ModelKey] = None,
      home: Option[GrokHome.Prepared] = None,
  ): ZIO[Scope, HarnessFailure, RpcPipe]

object AcpOpen:
  private[grok] val noBinding =
    ZIO.logWarning("Grok WebSocket transport has no configured binding") *>
      ZIO.fail(HarnessFailure.Protocol(ProtocolFault.Incomplete))

  def live(config: GrokConfig, spawner: Spawner): AcpOpen = new:
    def open(
        workspace: Workspace,
        policy: PermissionPolicy,
        ceiling: Ceiling,
        mcp: McpPolicy,
        network: NetworkPolicy,
        model: Option[ModelKey] = None,
        home: Option[GrokHome.Prepared] = None,
    ): ZIO[Scope, HarnessFailure, RpcPipe] =
      config.transport match
        case GrokTransport.AcpStdio =>
          val argv = Launch.stdio(config, policy, ceiling, mcp, network, model)
          for
            prepared <- ZIO.fromOption(home).orElseFail(HarnessFailure.Protocol(ProtocolFault.Incomplete))
            pipe     <- LineRpc
              .stdio(spawner.spawn(argv.command, argv.args, workspace, prepared.path))
              .mapError(_ => HarnessFailure.Protocol(ProtocolFault.Incomplete))
          yield pipe
        case GrokTransport.AcpWebSocket =>
          config.bind match
            case None       => noBinding
            case Some(bind) => WsClient.connect(bind)
        case GrokTransport.Cli =>
          ZIO.fail(HarnessFailure.Protocol(ProtocolFault.Incomplete))

  val layer: ZLayer[GrokConfig & Spawner, Nothing, AcpOpen] =
    ZLayer.fromFunction(live(_, _))

  def initialize: Json =
    Json.Obj(
      "protocolVersion"    -> Json.Num(BigDecimal(1)),
      "clientCapabilities" -> Json.Obj(
        "fs" -> Json.Obj(
          "readTextFile"  -> Json.Bool(false),
          "writeTextFile" -> Json.Bool(false),
        ),
        "terminal" -> Json.Bool(true),
      ),
      "clientInfo" -> Json.Obj(
        "name"    -> Json.Str("terret"),
        "title"   -> Json.Str("Terret"),
        "version" -> Json.Str("0"),
      ),
    )

  def sessionNew(config: GrokConfig, workspace: Workspace, servers: Chunk[McpServer] = Chunk.empty): Json =
    Json.Obj(
      (List(
        "cwd"        -> Json.Str(workspace.path.toString),
        "mcpServers" -> McpServer.encodeAll(servers),
      ) ++ approvalMeta(config))*
    )

  /** `_meta` that `session/new` and `session/load` both send before a session server is installed. */
  def approvalMeta(config: GrokConfig): List[(String, Json)] =
    if config.approval == GrokApproval.Always then List("_meta" -> Json.Obj("yoloMode" -> Json.Bool(true)))
    else Nil
end AcpOpen

private[grok] final case class PromptText(@jsonField("type") kind: String, text: String) derives JsonEncoder

private[grok] final case class SessionPrompt(sessionId: String, prompt: Chunk[PromptText]) derives JsonEncoder

private[grok] final case class SessionRef(sessionId: String) derives JsonEncoder
