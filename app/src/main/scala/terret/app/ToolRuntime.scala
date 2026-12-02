package terret.app

import heddle.ChildCommand
import heddle.client.Client
import heddle.http.header.Headers
import heddle.mcp.client.{McpClient, McpSession, McpStdio}
import heddle.mcp.protocol.{CallToolResult, CanonicalArgs, ContentBlock, Implementation, Tool, ToolName}
import terret.find.*
import terret.grok.{McpCatalog, McpDocumentError, McpGrant, McpPolicy, McpServer, RootPaths}
import terret.mcp.{TerretMcp, ToolSurface}
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.{Chunk, Exit, IO, Ref, Scope, Semaphore, ZIO, ZLayer}

/** Search and call against the workspace `.mcp.json`.
  *
  * The ONNX session is opened on the first find that has both a grant and a server, and it stays in the process scope.
  * Each find reconnects and rebuilds the index. A call connects for that one tool. Nothing here runs at bind.
  */
object ToolRuntime:
  def make(
      config: ProcessConfig,
      open: ZIO[Scope, FindError, Embedder] = (ModelHome.live >>> BgeSmall.layer).build.map(_.get[Embedder]),
  ): ZIO[Scope, Nothing, ToolSurface] =
    for
      // Reserve the model lifetime before the listener registers its shutdown finalizer.
      scope  <- ZIO.scopeWith(_.fork)
      cached <- Ref.make(Option.empty[Embedder])
      gate   <- Semaphore.make(1)
      policy = config.passkey.mcpStepUp.policy
      pinned <-
        if policy.enabled && policy.autoAllowReads && config.mcp.grants.nonEmpty then
          resolvedRoot(config.root)
            .flatMap(load)
            .fold(_ => Set.empty[String], servers => servers.map(definitionDigest).toSet)
        else ZIO.succeed(Set.empty[String])
    yield Live(config, scope, cached, gate, open, pinned)

  private final class Live(
      config: ProcessConfig,
      scope: Scope,
      cached: Ref[Option[Embedder]],
      gate: Semaphore,
      open: ZIO[Scope, FindError, Embedder],
      pinned: Set[String],
  ) extends ToolSurface:
    val root: Option[Workspace] = config.root
    private val settings        = McpClient.Settings(Implementation(TerretMcp.name, config.version))
    private val granted         = grants(config.mcp)
    private val names           = granted.map(_.server).toSet
    private val searchable = names.filter(name => granted.find(_.server == name).exists(_.tools.forall(_.nonEmpty)))

    def find(query: String, k: Int): IO[FindError, FindResult] =
      prepareFind(query, k).flatMap(_.run)

    override def prepareFind(query: String, k: Int): IO[FindError, ToolSurface.PreparedFind] =
      def ready(scope: Option[Workspace], result: FindResult) =
        ToolSurface.PreparedFind(scope, ZIO.succeed(result), readOnly = true)
      Find.screen(query, k, Access(granted, Set.empty)).flatMap {
        case Find.Screened.Done(result)                   => ZIO.succeed(ready(root, result))
        case Find.Screened.Query(_) if searchable.isEmpty => ZIO.succeed(ready(root, FindResult.empty))
        case Find.Screened.Query(_)                       =>
          (for
            scope   <- resolvedRoot(root)
            servers <- load(scope)
          yield (scope, servers)).mapError(error => FindError.Remote(document(error))).map { case (scope, servers) =>
            val allowed = servers.filter(server => ServerName.from(server.server).toOption.exists(searchable.contains))
            if allowed.isEmpty then ready(scope, FindResult.empty)
            else
              ToolSurface.PreparedFind(
                scope,
                search(query, k, Access(granted, defined(allowed)), allowed),
                readOnly = allowed.forall(server => pinned.contains(definitionDigest(server))),
                definition =
                  Some(CanonicalArgs.hash(Json.Arr(allowed.map(server => Json.Str(definitionDigest(server)))))),
              )
          }
      }

    def prepareCall(server: Option[String], tool: String, arguments: String): IO[CallError, ToolSurface.PreparedCall] =
      for
        pair <- ZIO.fromEither(Calls.decide(server, tool, Access(granted, names)))
        (name, id) = pair
        args    <- parsed(arguments)
        wire    <- ZIO.fromEither(ToolName.from(id.value)).mapError(_ => CallError.BadTool)
        scope   <- resolvedRoot(root).mapError(error => CallError.Unavailable(document(error)))
        servers <- load(scope).mapError(error => CallError.Unavailable(document(error)))
        target  <- ZIO.fromEither(located(servers, name))
        digest = definitionDigest(target)
      yield ToolSurface.PreparedCall(
        scope,
        name,
        id,
        Some(digest),
        ZIO.scoped(connect(target, CallError.Unavailable(_)).flatMap(connected => invoke(connected, wire, args))),
        pinnedDefinition = pinned.contains(digest),
      )

    private def search(
        query: String,
        k: Int,
        access: Access,
        servers: Chunk[McpServer],
    ): IO[FindError, FindResult] =
      ZIO.scoped {
        for
          embedder <- model
          found    <- (Indexer.load *> Find.find(query, k, access)).provideSome[Scope](
            (ZLayer.succeed(embedder) ++ Catalog.live(listed(servers)) ++ SqliteIndex.temporary) >+> Find.layer
          )
        yield found
      }

    private def model: IO[FindError, Embedder] =
      gate.withPermit:
        cached.get.flatMap:
          case Some(embedder) => ZIO.succeed(embedder)
          case None           =>
            ZIO.uninterruptibleMask: restore =>
              scope.fork.flatMap: attempt =>
                restore(attempt.extend(open))
                  .onExit {
                    case Exit.Success(embedder) => cached.set(Some(embedder))
                    case failed                 => attempt.close(failed)
                  }

    private def listed(servers: Chunk[McpServer]): IO[FindError, Chunk[ToolRef]] =
      ZIO.foreach(servers)(listOne).map(_.flatten)

    private def listOne(server: McpServer): IO[FindError, Chunk[ToolRef]] =
      ServerName.from(server.server).toOption match
        case None       => ZIO.succeed(Chunk.empty)
        case Some(name) =>
          ZIO.scoped {
            connect(server, FindError.Remote(_)).flatMap { connected =>
              connected.listTools.mapBoth(
                error => FindError.Remote(error.message),
                tools => tools.flatMap(tool => Chunk.fromIterable(referenced(name, tool))),
              )
            }
          }

    /** SSE has no client. The detail is diagnostic. */
    private def connect[E](server: McpServer, fail: String => E): ZIO[Scope, E, McpSession] =
      server match
        case McpServer.Sse(_, _, _)                 => ZIO.fail(fail("sse"))
        case McpServer.Stdio(_, command, args, env) =>
          McpStdio
            .spawn(ChildCommand(command, args, Map.from(env)), settings)
            .mapError(error => fail(error.message))
        case McpServer.Http(_, url, headers) =>
          McpClient
            .http(url, settings, headerOf(headers))
            .mapError(error => fail(error.message))
            .provideSomeLayer[Scope](Client.live.mapError(error => fail(error.message)))
  end Live

  private def referenced(server: ServerName, tool: Tool): Option[ToolRef] =
    ToolId.from(tool.name.value).toOption.map { id =>
      val description = tool.description.map(_.trim).filter(_.nonEmpty).getOrElse(id.value)
      ToolRef(Some(server), id, description)
    }

  private def invoke(connected: McpSession, tool: ToolName, arguments: Json.Obj): IO[CallError, String] =
    connected.callTool(tool, arguments).mapError(error => CallError.Unavailable(error.message)).flatMap(rendered)

  private def parsed(raw: String): IO[CallError, Json.Obj] =
    raw.fromJson[Json] match
      case Right(obj: Json.Obj) => ZIO.succeed(obj)
      case _                    => ZIO.fail(CallError.BadArguments)

  private def rendered(result: CallToolResult): IO[CallError, String] =
    val texts = result.content.collect { case ContentBlock.Text(text, _) => text }
    if result.failed then
      val detail = if texts.isEmpty then "tool error" else texts.mkString
      ZIO.fail(CallError.Unavailable(detail))
    else if texts.nonEmpty then ZIO.succeed(texts.mkString)
    else
      result.structuredContent match
        case Some(obj) => ZIO.succeed(obj.toJson)
        case None      => ZIO.succeed("")

  private def headerOf(pairs: Chunk[(String, String)]): Headers =
    pairs.foldLeft(Headers.empty) { (headers, pair) =>
      val (name, value) = pair
      headers.add(name, value)
    }

  private def resolvedRoot(root: Option[Workspace]): IO[McpDocumentError, Option[Workspace]] =
    ZIO.foreach(root) { workspace =>
      RootPaths.resolve(workspace.path).mapError(_ => McpDocumentError.Unreadable).flatMap { roots =>
        ZIO.fromEither(Workspace.from(roots.resolved.text)).mapError(_ => McpDocumentError.Unreadable)
      }
    }

  private def load(root: Option[Workspace]): IO[McpDocumentError, Chunk[McpServer]] =
    root match
      case None            => ZIO.succeed(Chunk.empty)
      case Some(workspace) => McpCatalog.live.load(workspace)

  private def grants(policy: McpPolicy): Chunk[Grant] =
    policy.grants.flatMap { row =>
      Chunk.fromIterable(grant(row))
    }

  private def grant(row: McpGrant): Option[Grant] =
    ServerName.from(row.server).toOption.map { server =>
      Grant(server, row.tools.map(kept => kept.flatMap(raw => ToolId.from(raw).toOption)))
    }

  private def defined(servers: Chunk[McpServer]): Set[ServerName] =
    servers.flatMap(server => Chunk.fromIterable(ServerName.from(server.server).toOption)).toSet

  private def located(servers: Chunk[McpServer], name: ServerName): Either[CallError, McpServer] =
    servers.find(server => ServerName.from(server.server).toOption.contains(name)) match
      case Some(server) => Right(server)
      case None         => Left(CallError.UnknownServer(name))

  private def definitionDigest(server: McpServer): String =
    val pairs = server match
      case McpServer.Stdio(_, _, _, env) => env
      case McpServer.Http(_, _, headers) => headers
      case McpServer.Sse(_, _, headers)  => headers
    val ordered = Json.Arr(pairs.map((name, value) => Json.Arr(Json.Str(name), Json.Str(value))))
    CanonicalArgs.hash(Json.Arr(McpServer.encode(server), ordered))

  private def document(error: McpDocumentError): String =
    error match
      case McpDocumentError.Malformed             => "malformed"
      case McpDocumentError.NotObject             => "not an object"
      case McpDocumentError.ServersMissing        => "mcpServers missing"
      case McpDocumentError.NameEmpty             => "empty server name"
      case McpDocumentError.ServerNotObject(name) => s"$name is not an object"
      case McpDocumentError.CommandMissing(name)  => s"$name has no command"
      case McpDocumentError.UrlMissing(name)      => s"$name has no url"
      case McpDocumentError.Transport(name, kind) => s"$name transport $kind"
      case McpDocumentError.Args(name)            => s"$name args"
      case McpDocumentError.Pair(name)            => s"$name pairs"
      case McpDocumentError.Unreadable            => "unreadable"
end ToolRuntime
