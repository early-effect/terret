package terret.mcp

import terret.find.{Access, CallError, Calls, Find, FindError, FindResult, Runner, ServerName, ToolId}
import terret.workspace.Workspace
import zio.{IO, ZIO}

/** Search and call, as the MCP jobs see them. The grant is already chosen. */
trait ToolSurface:
  def root: Option[Workspace]
  def find(query: String, k: Int): IO[FindError, FindResult]
  def prepareFind(query: String, k: Int): IO[FindError, ToolSurface.PreparedFind] =
    ZIO.succeed(ToolSurface.PreparedFind(root, find(query, k)))
  def prepareCall(server: Option[String], tool: String, arguments: String): IO[CallError, ToolSurface.PreparedCall]

  final def call(server: Option[String], tool: String, arguments: String): IO[CallError, String] =
    prepareCall(server, tool, arguments).flatMap(_.run)
end ToolSurface

object ToolSurface:
  final case class PreparedFind(
      root: Option[Workspace],
      run: IO[FindError, FindResult],
      readOnly: Boolean = false,
      definition: Option[String] = None,
  )

  final case class PreparedCall(
      root: Option[Workspace],
      server: ServerName,
      tool: ToolId,
      definition: Option[String],
      run: IO[CallError, String],
      pinnedDefinition: Boolean = false,
  )

  /** Empty grant. Search returns `NoGrants`. Call refuses. Nothing is embedded and nothing is spawned. */
  val closed: ToolSurface = new:
    val root: Option[Workspace] = None

    def find(query: String, k: Int): IO[FindError, FindResult] =
      Find.screen(query, k, Access.empty).flatMap {
        case Find.Screened.Done(result) => ZIO.succeed(result)
        case Find.Screened.Query(_)     => ZIO.succeed(FindResult.empty)
      }

    def prepareCall(server: Option[String], tool: String, arguments: String): IO[CallError, PreparedCall] =
      ZIO.fromEither(Calls.decide(server, tool, Access.empty)).flatMap { (name, id) =>
        ZIO.fail(CallError.NotGranted(name, id))
      }

  def direct(search: Find, runner: Runner, access: Access): ToolSurface = new:
    val root: Option[Workspace] = None

    def find(query: String, k: Int): IO[FindError, FindResult] =
      search.find(query, k, access)

    def prepareCall(server: Option[String], tool: String, arguments: String): IO[CallError, PreparedCall] =
      ZIO.fromEither(Calls.decide(server, tool, access)).map { (name, id) =>
        PreparedCall(root, name, id, None, runner.call(name, id, arguments))
      }
end ToolSurface
