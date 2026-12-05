package terret.mcp

import terret.github.GhGrant
import terret.session.SessionGhPort
import zio.json.ast.Json
import zio.{Chunk, IO, UIO, ZIO}

/** A session tool failed before it could return text. Rendered only by `SessionGhRpc`. */
private[mcp] enum SessionFailure:
  case Argument(error: SessionArg)
  case Job(failure: JobFailure)

/** MCP JSON-RPC for the session GitHub server. Tool failures are results with `isError`. */
private[mcp] object SessionGhRpc:
  private val Protocol = "2024-11-05"

  def answer(message: Json, granted: Set[GhGrant], call: (SessionTool, Json) => IO[SessionFailure, String]): UIO[Json] =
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
      call: (SessionTool, Json) => IO[SessionFailure, String],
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
                call(tool, args).fold(
                  failure => toolResult(id, describe(failure), failed = true),
                  text => toolResult(id, text, failed = false),
                )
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

  private def describe(failure: SessionFailure): String = failure match
    case SessionFailure.Argument(error) => argument(error)
    case SessionFailure.Job(failure)    => job(failure)

  private def argument(error: SessionArg): String = error match
    case SessionArg.NotObject        => "arguments must be an object"
    case SessionArg.BoundSession     => "session is bound to this server and is not a tool argument"
    case SessionArg.Unexpected(name) => s"unexpected argument $name"
    case SessionArg.Duplicate(name)  => s"duplicate argument $name"
    case SessionArg.Missing(name)    => s"$name is required"
    case SessionArg.Empty(name)      => s"$name is empty"
    case SessionArg.NotString(name)  => s"$name is not a string"
    case SessionArg.NotInteger(name) => s"$name is not an integer"
    case SessionArg.NotAllowed(name) => s"$name is not allowed"

  private def job(failure: JobFailure): String = failure match
    case JobFailure.WorkspaceDenied(workspace, root)     => s"$workspace is outside $root"
    case JobFailure.WorkspaceInvalid(problem)            => workspaceProblem(problem)
    case JobFailure.UnknownSession(_)                    => "unknown or revoked session"
    case JobFailure.Busy(id)                             => s"session $id is busy"
    case JobFailure.EmptySession                         => "session id is empty"
    case JobFailure.BadCursor                            => "cursor is not valid"
    case JobFailure.BadLatest                            => "latest is not valid"
    case JobFailure.Harness(failure)                     => harness(failure)
    case JobFailure.UnknownModel(name, known)            =>
      val listed = known.mkString(", ")
      if listed.isEmpty then s"unknown model $name" else s"unknown model $name; known: $listed"
    case JobFailure.ModelsUnreadable(path)               => s"model catalog is unreadable ($path)"
    case JobFailure.ModelsMalformed(path, diagnostic)    => s"model catalog is malformed ($path): $diagnostic"
    case JobFailure.EmptyQuery                           => "query is empty"
    case JobFailure.BadLimit                             => "limit is not valid"
    case JobFailure.NotCallable                          => "that tool cannot be called"
    case JobFailure.NotGranted(server, tool)             => s"$server $tool is not granted"
    case JobFailure.UnknownServer(server)                => s"unknown server $server"
    case JobFailure.BadArguments                         => "arguments are not valid"
    case JobFailure.BadTool                              => "unknown tool"
    case JobFailure.ToolUnavailable(detail)              => detail
    case JobFailure.GhDenied(_, _, message)              => message
    case JobFailure.GhRejected(_, message)               => message
    case JobFailure.GhFailed(code, detail)               => if detail.isEmpty then s"gh exited $code" else detail
    case JobFailure.GhUnavailable                        => "gh is unavailable"
    case JobFailure.GhTooLarge                           => "gh output was too large"
    case JobFailure.WorktreeRefused(problem)             => worktree(problem)
    case JobFailure.WorktreeFailed                       => "worktree command failed"
    case JobFailure.WorktreePruneFailed                  => "worktree prune failed"
    case JobFailure.BadResume                            => "session cannot be resumed"
    case JobFailure.Closed                               => "terret is closed"
    case JobFailure.SessionsUnreadable                   => "session index is unreadable"
    case JobFailure.SessionsUnwritable                   => "session index is unwritable"
    case JobFailure.SessionsMalformed                    => "session index is malformed"

  private def workspaceProblem(problem: WorkspaceProblem): String = problem match
    case WorkspaceProblem.Empty         => "workspace is empty"
    case WorkspaceProblem.Relative(raw) => s"workspace is relative ($raw)"
    case WorkspaceProblem.Invalid(raw)  => s"workspace is invalid ($raw)"

  private def harness(failure: WireFailure): String = failure match
    case WireFailure.UnknownSession(_)    => "unknown or revoked session"
    case WireFailure.Cancelled            => "the turn was cancelled"
    case WireFailure.Exited(code)         => s"the harness exited $code"
    case WireFailure.Protocol(fault)      => protocol(fault)
    case WireFailure.BadResume            => "session cannot be resumed"
    case WireFailure.Unsupported(feature) => s"${featureName(feature)} is not supported"
    case WireFailure.SessionsUnreadable   => "session index is unreadable"
    case WireFailure.SessionsUnwritable   => "session index is unwritable"
    case WireFailure.SessionsMalformed    => "session index is malformed"

  private def protocol(fault: WireFault): String = fault match
    case WireFault.Malformed                  => "the harness sent a malformed message"
    case WireFault.Adapter(message)           => message
    case WireFault.Rejected(_, message, _)    => message
    case WireFault.RestoreRejected(_, message, _) => message
    case WireFault.Incomplete                 => "the harness closed early"
    case WireFault.Refused                    => "the harness refused the turn"
    case WireFault.PermissionDenied           => "the harness denied permission"
    case WireFault.TimedOut(phase)            => s"the harness timed out during $phase"

  private def featureName(feature: WireHarnessFeature): String = feature match
    case WireHarnessFeature.RestrictedExecution => "restricted execution"
    case WireHarnessFeature.ModelSelection      => "model selection"
    case WireHarnessFeature.ToolSelection       => "tool selection"
    case WireHarnessFeature.Continuation        => "continuation"
    case WireHarnessFeature.HistoryReplay       => "history replay"

  private def worktree(problem: WireWorktree): String = problem match
    case WireWorktree.NoRoot            => "no worktree root is configured"
    case WireWorktree.NotRepository     => "the path is not a repository"
    case WireWorktree.BadBranch         => "the branch is not a ref"
    case WireWorktree.BadBase           => "the base is not a ref"
    case WireWorktree.Protected         => "that branch is protected"
    case WireWorktree.Occupied          => "that worktree path is occupied"
    case WireWorktree.BranchTaken       => "that branch already has a worktree"
    case WireWorktree.Escaped           => "the worktree path leaves the root"
    case WireWorktree.MissingBase       => "the base commit is missing"
    case WireWorktree.Detached          => "the repository is detached"
    case WireWorktree.Failed            => "the worktree command failed"
    case WireWorktree.InvalidRoot       => "the worktree root is invalid"
    case WireWorktree.NotManaged        => "the checkout is not managed"
    case WireWorktree.WrongRepository   => "the checkout belongs to another repository"
    case WireWorktree.MainWorktree      => "the main worktree cannot be removed"
    case WireWorktree.NestedCheckout    => "a nested checkout is in the way"
    case WireWorktree.AddIncomplete     => "the worktree add did not finish"
    case WireWorktree.Dirty             => "the worktree is dirty"
    case WireWorktree.Locked            => "the worktree is locked"
    case WireWorktree.UnsafeGitConfig   => "the git config is not safe to use"
    case WireWorktree.InUse             => "the worktree is in use"
    case WireWorktree.RetirementFailed  => "the worktree could not be retired"
end SessionGhRpc
