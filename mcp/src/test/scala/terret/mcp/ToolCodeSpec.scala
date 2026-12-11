package terret.mcp

import zio.test.*

object ToolCodeSpec extends ZIOSpecDefault:
  def spec = suite("tool code")(
    test("the catalog lists tools that can be called, and find's code is the generated function") {
      val pages = ToolCatalog.listed
      val find  = pages.find(_.name == "find")
      val code  = find.map(_.code).getOrElse("")
      assertTrue(
        pages.map(_.name).contains("find"),
        pages.map(_.name).contains("remove_worktree"),
        pages.map(_.name).contains("gh_pr_list"),
        pages.forall(_.name != "follow"),
        code.contains("def find("),
        code.contains("query: String"),
        code.contains("k: Int"),
        code.contains("): Found"),
        code.contains("final case class Found("),
        code.contains("hits: Chunk[FoundTool]"),
        !code.contains("final case class FindJob"),
      )
    },
    test("remove_worktree shows its fields and an optional force") {
      val code = ToolCatalog.listed.find(_.name == "remove_worktree").map(_.code).getOrElse("")
      assertTrue(
        code.contains("def remove_worktree("),
        code.contains("repository: String"),
        code.contains("workspace: String"),
        code.contains("force: Option[Boolean]"),
        code.contains("): RemovedWorktree"),
      )
    },
    test("export is a legal scala name in the generated function") {
      val code = ToolCatalog.listed.find(_.name == "export").map(_.code).getOrElse("")
      assertTrue(code.contains("def `export`("), code.contains("session: String"))
    },
    test("find's implementation is the effect that runs the search") {
      for program <- ToolProgram.of("find")
      yield assertTrue(
        program.contains("def prepareFind"),
        program.contains("prepareFind(job.query, job.k)"),
        !program.contains("def prepareCall"),
      )
    },
    test("creating a pull request shows the gh effect and the create arm") {
      for program <- ToolProgram.of("gh_pr_create")
      yield assertTrue(
        program.contains("def invoke("),
        program.contains("gh.perform"),
        program.contains("def perform("),
        program.contains("case GhOp.PrCreate"),
        program.contains("\"pr\", \"create\""),
      )
    },
  )
