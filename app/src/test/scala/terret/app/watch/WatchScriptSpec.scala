package terret.app.watch

import heddle.http.Request
import zio.test.*

object WatchScriptSpec extends ZIOSpecDefault:
  def spec = suite("watch script assembly")(
    test("the served bundle includes the pending MCP decision client") {
      WatchRoutes.assets(Request.get("/watch.js")).map { response =>
        val supportsDecisions = response.body.text.exists { script =>
          script.contains(McpDecision.base) && script.contains("data-watch-mcp-error")
        }
        assertTrue(response.status.code == 200, supportsDecisions)
      }
    }
  )
