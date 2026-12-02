package terret.mcp

import heddle.endpoint.{Api, Hint}
import heddle.http.header.Headers
import heddle.mcp.{Mcp, McpBuildError}
import heddle.mcp.approval.StepUp
import heddle.mcp.protocol.{CallToolResult, CanonicalArgs}
import heddle.mcp.server.ToolCall
import zio.{NonEmptyChunk, ZIO}
import zio.json.ast.Json

private[mcp] object CardStepUp:
  def build[R, R1](
      api: Api[R],
      removal: ToolCall[R1],
      policy: TerretMcp.StepUpMode,
  ): Either[NonEmptyChunk[McpBuildError], Mcp[R & R1 & StepUp.Env]] =
    policy match
      case TerretMcp.StepUpMode.Disabled => Mcp.from(api).flatMap(_.withTool(removal))
      case enabled                       =>
        val (gated, rest) =
          api.ops.partition(op => op.endpoint.doc.promoted && !op.endpoint.doc.hints.contains(Hint.ReadOnly))
        val base     = new Api(api.title, api.version, rest, api.subscriptions, api.description)
        val starting = Mcp.from(base).flatMap(_.withTool(guard(removal, enabled)))
        gated.foldLeft(starting) { (acc, op) =>
          for
            mcp  <- acc
            call <- ToolCall.bound(op).left.map(NonEmptyChunk(_))
            next <- mcp.withTool(guard(call, enabled))
          yield next
        }

  private def guard[R](inner: ToolCall[R], policy: TerretMcp.StepUpMode): ToolCall[R & StepUp.Env] =
    val inlineGuard = StepUp.guard(TerretMcp.name, inner)
    policy match
      case TerretMcp.StepUpMode.Disabled | TerretMcp.StepUpMode.Inline => inlineGuard
      case TerretMcp.StepUpMode.Watch(queue)                           =>
        new ToolCall[R & StepUp.Env]:
          val tool = inlineGuard.tool

          def call(args: Json.Obj, headers: Headers): ZIO[R & StepUp.Env, Nothing, CallToolResult] =
            call(args, headers, Json.Obj())

          override def call(
              args: Json.Obj,
              headers: Headers,
              meta: Json.Obj,
          ): ZIO[R & StepUp.Env, Nothing, CallToolResult] =
            if meta.get(StepUp.MetaKey).nonEmpty || meta.get("terret/stepUpMode").contains(Json.Str("inline")) then
              inlineGuard.call(args, headers, meta)
            else
              val canonical = CanonicalArgs.obj(args)
              queue
                .await(tool.name, canonical)
                .foldZIO(
                  error => ZIO.succeed(queue.failed(error)),
                  _ => inner.call(canonical, headers, meta),
                )
    end match
  end guard
end CardStepUp
