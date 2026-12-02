package terret.mcp

import heddle.endpoint.Api
import heddle.http.header.Headers
import heddle.mcp.{Mcp, McpBuildError}
import heddle.mcp.approval.StepUp
import heddle.mcp.protocol.{CallToolResult, CanonicalArgs, Tool, ToolName}
import heddle.mcp.server.ToolCall
import terret.milestone.Milestones
import zio.{Chunk, Clock, NonEmptyChunk, ZIO}
import zio.json.ast.Json

private[mcp] object CardStepUp:
  type Approve =
    (StepUpRequest, ToolName, Json.Obj, Headers, Json.Obj) => ZIO[StepUp.Env, CallToolResult, Jobs.Remember]

  def build(
      dispatch: Jobs.Dispatch,
      removal: ToolCall[StepUp.Env],
      approve: Option[Approve],
  ): Either[NonEmptyChunk[McpBuildError], Mcp[Milestones & StepUp.Env]] =
    val api = dispatch.api
    approve match
      case None       => Mcp.from(api).flatMap(_.withTool(removal))
      case Some(gate) =>
        val names    = dispatch.jobs.map(_.name).toSet
        val rest     = api.ops.filterNot(op => names.contains(op.endpoint.doc.toolName))
        val base     = new Api(api.title, api.version, rest, api.subscriptions, api.description)
        val starting = Mcp.from(base).flatMap(_.withTool(removal))
        dispatch.jobs.foldLeft(starting) { (acc, job) =>
          for
            mcp  <- acc
            call <- job.tool(gate).left.map(NonEmptyChunk(_))
            next <- mcp.withTool(call)
          yield next
        }

  def prepared[R](raw: Tool, mark: Boolean = true)(
      run: (Json.Obj, Headers, Json.Obj) => ZIO[R, Nothing, CallToolResult]
  ): ToolCall[R] =
    new ToolCall[R]:
      val tool =
        if !mark then raw
        else
          val fields = raw.meta.getOrElse(Json.Obj()).fields.filterNot(_._1 == StepUp.ApprovalKey)
          raw.copy(meta = Some(Json.Obj(fields :+ (StepUp.ApprovalKey -> Json.Str(StepUp.Mark)))))

      def call(args: Json.Obj, headers: Headers): ZIO[R, Nothing, CallToolResult] =
        call(args, headers, Json.Obj())

      override def call(args: Json.Obj, headers: Headers, meta: Json.Obj): ZIO[R, Nothing, CallToolResult] =
        run(CanonicalArgs.obj(args), headers, meta)

  def fresh(
      mode: TerretMcp.StepUpMode,
      name: ToolName,
      args: Json.Obj,
      bound: Json.Obj,
      headers: Headers,
      meta: Json.Obj,
  ): ZIO[StepUp.Env, CallToolResult, Long] =
    mode match
      case TerretMcp.StepUpMode.Watch(queue)
          if meta.get(StepUp.MetaKey).isEmpty && !meta.get("terret/stepUpMode").contains(Json.Str("inline")) =>
        queue.await(name, args).mapError(queue.failed)
      case _ => verifyInline(name, bound, headers, meta) *> Clock.nanoTime

  def verifyInline(
      name: ToolName,
      args: Json.Obj,
      headers: Headers,
      meta: Json.Obj,
  ): ZIO[StepUp.Env, CallToolResult, Unit] =
    val inner = ToolCall(Tool(name, inputSchema = Json.Obj()))((_, _) => ZIO.succeed(CallToolResult(Chunk.empty)))
    StepUp.guard(TerretMcp.name, inner).call(args, headers, meta).flatMap { result =>
      ZIO.fail(result).when(result.failed).unit
    }
end CardStepUp
