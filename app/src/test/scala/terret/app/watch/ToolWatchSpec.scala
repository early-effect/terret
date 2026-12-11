package terret.app.watch

import heddle.http.QueryParams
import zio.test.*
import zio.Chunk

object ToolWatchSpec extends ZIOSpecDefault:
  def spec = suite("tool catalog view")(
    test("the tools view lists the catalog and a choice shows that tool's code") {
      val tools = WatchQuery.default.copy(view = WatchView.Tools)
      val find  = tools.copy(code = Some("find"))
      for
        list   <- WatchPage.render(Chunk.empty, None, Chunk.empty, tools, None, "csrf", Chunk.empty)
        chosen <- WatchPage.render(Chunk.empty, None, Chunk.empty, find, None, "csrf", Chunk.empty)
        absent <- WatchPage.render(
          Chunk.empty,
          None,
          Chunk.empty,
          tools.copy(code = Some("nope")),
          None,
          "csrf",
          Chunk.empty,
        )
        feed <- WatchPage.render(Chunk.empty, None, Chunk.empty, WatchQuery.default, None, "csrf", Chunk.empty)
      yield assertTrue(
        list.contains("data-mode-choice=\"tools\""),
        list.contains("data-tool=\"find\""),
        list.contains("data-tool=\"remove_worktree\""),
        list.contains("does not have to have called"),
        list.contains("data-tool-code=\"empty\""),
        chosen.contains("data-tool-code=\"find\""),
        chosen.contains("def find("),
        chosen.contains("query: String"),
        chosen.contains("data-tool-program=\"find\""),
        chosen.contains("def prepareFind"),
        chosen.contains("prepareFind(job.query, job.k)"),
        absent.contains("nope is not a tool in this catalog."),
        feed.contains("data-mode-choice=\"tools\""),
        !feed.contains("data-tool-catalog"),
      )
    },
    test("code is a tool name, and seventeen view keys still parse") {
      val raw =
        "kinds=ToolStarted&tool=find&status=ok&q=a&layout=tree&output=20&inactive=show&keys=vim" +
          "&gone=x&open=y&row=z&view=tools&source=xai&region=us-east-1&host=example&profile=dev&code=find"
      val parsed = WatchQuery.parse(QueryParams.decode(raw))
      assertTrue(
        parsed.map(_.view).contains(WatchView.Tools),
        parsed.map(_.code).contains(Some("find")),
        WatchQuery.parse(QueryParams.of("code" -> "find-tool")).isLeft,
        WatchQuery.parse(QueryParams.decode(raw + "&extra=no")).isLeft,
      )
    },
  )
