package terret.mcp

import zio.{Chunk, UIO, ZIO}

import java.nio.file.{Files, Path}

/** The effect that runs one tool, read from the source that defines it. */
object ToolProgram:
  def of(name: String): UIO[String] =
    spans.get(name) match
      case None        => ZIO.succeed(s"$name has no implementation in the source tree.")
      case Some(found) => load(found)

  private def load(found: Chunk[Span]): UIO[String] =
    ZIO.foreach(found)(one).map(_.mkString("\n\n"))

  private def one(span: Span): UIO[String] =
    read(span.file).map {
      case None       => s"// ${span.file}\n// source is not on this process"
      case Some(text) =>
        excerpt(text, span.anchor) match
          case None       => s"// ${span.file}\n// ${span.anchor} was not found"
          case Some(body) => s"// ${span.file}\n$body"
    }

  private def read(file: String): UIO[Option[String]] =
    ZIO
      .attemptBlocking {
        root(Path.of("").toAbsolutePath.normalize, 32).map { dir =>
          val path = dir.resolve(file)
          if Files.isRegularFile(path) then Some(Files.readString(path)) else None
        }.flatten
      }
      .orElseSucceed(None)

  private def root(start: Path, fuel: Int): Option[Path] =
    if fuel == 0 then None
    else if Files.isRegularFile(start.resolve(Marker)) then Some(start)
    else Option(start.getParent).filter(_ != start).flatMap(parent => root(parent, fuel - 1))

  private def excerpt(text: String, anchor: String): Option[String] =
    val lines = text.split("\n", -1).toList
    val index = lines.indexWhere(_.contains(anchor))
    lines.lift(index).map { start =>
      val width = indentOf(start)
      val rest  = following(lines.drop(index + 1), width, start.trim.endsWith("="))
      (start :: rest).mkString("\n").stripTrailing
    }

  private def following(lines: List[String], width: Int, closed: Boolean): List[String] =
    lines match
      case Nil          => Nil
      case line :: tail =>
        val blank   = line.forall(ch => ch == ' ' || ch == '\t')
        val deeper  = indentOf(line) > width
        val closing = !closed && line.dropWhile(ch => ch == ' ' || ch == '\t').startsWith(")")
        if blank || deeper || closing then line :: following(tail, width, closed || line.trim.endsWith("="))
        else Nil

  private def indentOf(line: String): Int =
    val found = line.indexWhere(ch => ch != ' ' && ch != '\t')
    if found < 0 then 0 else found

  private final case class Span(file: String, anchor: String)

  private val JobsFile   = "mcp/src/main/scala/terret/mcp/Jobs.scala"
  private val GhJobsFile = "mcp/src/main/scala/terret/mcp/GhJobs.scala"
  private val GhFile     = "github/src/main/scala/terret/github/Gh.scala"
  private val ArgsFile   = "github/src/main/scala/terret/github/GhArgs.scala"
  private val Marker     = JobsFile

  private val Perform =
    "def perform(op: GhOp, workspace: Workspace, access: GhAccess): IO[GhError, String] ="
  private val Push =
    "def push(workspace: Workspace, access: GhAccess): IO[GhError, PushResult] ="

  private def job(anchor: String): Chunk[Span] =
    Chunk(Span(JobsFile, anchor))

  private def gh(arm: String): Chunk[Span] =
    Chunk(Span(GhJobsFile, "def invoke("), Span(GhFile, Perform), Span(ArgsFile, arm))

  private val spans: Map[String, Chunk[Span]] = Map(
    "open"             -> job("def prepareOpen"),
    "remove_worktree"  -> job("def removeWorktree("),
    "run"              -> job("def runTurn"),
    "status"           -> Chunk(Span(JobsFile, ".job(status"), Span(JobsFile, "def forSession")),
    "resume"           -> job("def replay"),
    "export"           -> Chunk(Span(JobsFile, "def prepareExport"), Span(JobsFile, "def exported")),
    "cancel"           -> job("def stop("),
    "find"             -> job("def prepareFind"),
    "call"             -> job("def prepareCall"),
    "inspect"          -> job(".job(inspect"),
    "list_sessions"    -> job("def listed("),
    "close"            -> job("def closeSession"),
    "models"           -> job("def prepareModels"),
    "upsert_alias"     -> job("def prepareSave"),
    "delete_alias"     -> job("def prepareDrop"),
    "register_alias"   -> job("def prepareRegister"),
    "gh_pr_list"       -> gh("case GhOp.PrList"),
    "gh_pr_view"       -> gh("case GhOp.PrView"),
    "gh_pr_checks"     -> gh("case GhOp.PrChecks"),
    "gh_issue_list"    -> gh("case GhOp.IssueList"),
    "gh_issue_view"    -> gh("case GhOp.IssueView"),
    "gh_run_view"      -> gh("case GhOp.RunView"),
    "gh_pr_create"     -> gh("case GhOp.PrCreate"),
    "gh_pr_comment"    -> gh("case GhOp.PrComment"),
    "gh_pr_merge"      -> gh("case GhOp.PrMerge"),
    "gh_issue_create"  -> gh("case GhOp.IssueCreate"),
    "gh_issue_comment" -> gh("case GhOp.IssueComment"),
    "gh_push"          -> Chunk(Span(GhJobsFile, "def pushed("), Span(GhFile, Push)),
  )
end ToolProgram
