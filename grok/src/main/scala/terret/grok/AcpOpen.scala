package terret.grok

import heddle.LinePipe
import terret.harness.{HarnessFailure, ProtocolFault}
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy}
import terret.session.SessionId
import terret.workspace.Workspace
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
      resume: Option[SessionId] = None,
  ): ZIO[Scope, HarnessFailure, RpcPipe]

object AcpOpen:
  def live(config: GrokConfig, spawner: Spawner): AcpOpen = new:
    def open(
        workspace: Workspace,
        policy: PermissionPolicy,
        ceiling: Ceiling,
        mcp: McpPolicy,
        network: NetworkPolicy,
        model: Option[ModelKey] = None,
        resume: Option[SessionId] = None,
    ): ZIO[Scope, HarnessFailure, RpcPipe] =
      config.transport match
        case GrokTransport.AcpStdio =>
          val argv = Launch.stdio(config, policy, ceiling, mcp, network, model, resume)
          for
            spawned <- ZIO.acquireRelease(spawner.spawn(argv.command, argv.args, workspace))(_.destroy)
            // stderr's read ignores interruption. Do not join it from this scope.
            drain <- Spawner.drain(spawned.stderr).forkDaemon
            _     <- ZIO.addFinalizer(drain.interruptFork)
            pipe  <- LineRpc.make(LinePipe.streams(spawned.stdout, spawned.stdin), spawned.destroy)
          yield pipe
        case GrokTransport.AcpWebSocket =>
          config.bind match
            case None       => ZIO.fail(HarnessFailure.Protocol(ProtocolFault.BindMissing))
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
    val fields = List(
      "cwd"        -> Json.Str(workspace.path.toString),
      "mcpServers" -> McpServer.encodeAll(servers),
    )
    val withMeta =
      if config.approval == GrokApproval.Always then fields :+ ("_meta" -> Json.Obj("yoloMode" -> Json.Bool(true)))
      else fields
    Json.Obj(withMeta*)
end AcpOpen
