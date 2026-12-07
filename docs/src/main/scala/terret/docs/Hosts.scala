package terret.docs

import specular.*
import terret.app.WarpLocal
import zio.json.*
import zio.json.ast.Json
import zio.test.*

/** Per-host attach snippets. Attach remains the shared contract. */
object Hosts extends DocSpec:
  private val local    = WarpLocal.url(WarpLocal.Host, WarpLocal.Port)
  private val keyName  = "x-terret-key"
  private val keyValue = "<configured key>"

  def doc = page("Hosts")(
    md"""
[Attach](attach.html) is the shared contract. The local listener is HTTP at `http://127.0.0.1:8080/mcp`,
and `/mcp` requires the header `x-terret-key`. [Config](config.html#key) is how to set that key.
`<configured key>` in a snippet stands for the configured value.

Cursor, Claude Code, and Grok Build use the local listener. Grok Bot does not.

A workspace `.mcp.json` is Terret's downstream catalog for the harness, so Claude Code adds Terret
at user scope and Grok Build adds it in `~/.grok/config.toml`.
""",
    section("Cursor")(
      md"""
The [Agents Window MCP guide](https://docs.grok.com/build/agents-window/mcp) configures a remote
server in `mcp.json`. The global file is `~/.cursor/mcp.json`. A project file is `.cursor/mcp.json`.
The remote entry is a `url` and a `headers` object.
""",
      exampleValue(cursor).assert(checkCursor),
    ),
    section("Claude Code")(
      md"""
The [Claude Code MCP guide](https://code.claude.com/docs/en/mcp) adds a remote HTTP server with
`claude mcp add`. `--scope user` writes the server into `~/.claude.json` for every project on this
machine. An HTTP entry needs `"type": "http"`. A `url` without `type` is skipped.
""",
      exampleValue(claudeAdd).assert(checkClaudeAdd),
      exampleValue(claudeJson).assert(checkClaudeJson),
    ),
    section("Grok Build")(
      md"""
The [Terminal UI MCP guide](https://docs.grok.com/build/features/mcp-servers) adds a remote server
with `grok mcp add`, or as `[mcp_servers.terret]` in `~/.grok/config.toml`.
""",
      exampleValue(grokAdd).assert(checkGrokAdd),
      exampleValue(grokToml).assert(checkGrokToml),
    ),
    section("Grok Bot")(
      md"""
The [Grok Bot MCP guide](https://docs.grok.com/grok-bot/mcp) uses Streamable HTTP for a remote
server and sends a custom HTTP header on the connector.

Grok Bot runs in the cloud. It attaches through the tunnel listener's public HTTPS URL:
`terret.access.port` behind cloudflared, with the `x-terret-key` header. It never uses the
loopback listener. [Watch authentication](config.html#watch-authentication) and
[Operations](operations.html#watch-authentication) cover that listener.
""",
      exampleValue(grokBot).assert(checkGrokBot),
    ),
  )

  private val cursor =
    s"""{
       |  "mcpServers": {
       |    "terret": {
       |      "url": "$local",
       |      "headers": {
       |        "$keyName": "$keyValue"
       |      }
       |    }
       |  }
       |}""".stripMargin

  private val claudeAdd =
    s"""claude mcp add --transport http --scope user terret $local --header "$keyName: $keyValue""""

  private val claudeJson =
    s"""{
       |  "mcpServers": {
       |    "terret": {
       |      "type": "http",
       |      "url": "$local",
       |      "headers": {
       |        "$keyName": "$keyValue"
       |      }
       |    }
       |  }
       |}""".stripMargin

  private val grokAdd =
    s"""grok mcp add --transport http terret $local --header "$keyName: $keyValue""""

  private val grokToml =
    s"""[mcp_servers.terret]
       |url = "$local"
       |headers = { "$keyName" = "$keyValue" }
       |""".stripMargin

  private val grokBot =
    s"""transport: Streamable HTTP
       |url: https://<public host>/mcp
       |header: $keyName: $keyValue
       |""".stripMargin

  private def checkCursor(raw: String): TestResult =
    val got = entry(raw, "terret").map { server =>
      (field(server, "url"), keys(server), header(server))
    }
    assertTrue(
      local == "http://127.0.0.1:8080/mcp",
      got == Right((Some(local), Set("url", "headers"), Some(keyValue))),
    )

  private def checkClaudeAdd(line: String): TestResult =
    assertTrue(
      line == s"""claude mcp add --transport http --scope user terret $local --header "$keyName: $keyValue"""",
      line.contains("--transport http"),
      line.contains("--scope user"),
      !line.contains("--scope project"),
      !line.contains(".mcp.json"),
    )

  private def checkClaudeJson(raw: String): TestResult =
    val got = entry(raw, "terret").map { server =>
      (field(server, "type"), field(server, "url"), keys(server), header(server))
    }
    assertTrue(got == Right((Some("http"), Some(local), Set("type", "url", "headers"), Some(keyValue))))

  private def checkGrokAdd(line: String): TestResult =
    assertTrue(
      line == s"""grok mcp add --transport http terret $local --header "$keyName: $keyValue"""",
      line.contains("--transport http"),
      !line.contains("--scope project"),
      !line.contains(".mcp.json"),
    )

  private def checkGrokToml(raw: String): TestResult =
    assertTrue(
      raw.startsWith("[mcp_servers.terret]"),
      raw.contains(s"""url = "$local""""),
      raw.contains(s"""headers = { "$keyName" = "$keyValue" }"""),
      !raw.contains(".mcp.json"),
    )

  private def checkGrokBot(raw: String): TestResult =
    assertTrue(
      raw.contains("Streamable HTTP"),
      raw.contains("https://<public host>/mcp"),
      raw.contains(s"header: $keyName: $keyValue"),
      !raw.contains("127.0.0.1"),
      !raw.contains("http://"),
    )

  private def entry(raw: String, name: String): Either[String, Json.Obj] =
    raw.fromJson[Json].left.map(_.take(80)).flatMap {
      case root: Json.Obj =>
        root.get("mcpServers") match
          case Some(servers: Json.Obj) =>
            servers.get(name) match
              case Some(server: Json.Obj) => Right(server)
              case _                      => Left(s"missing $name")
          case _ => Left("missing mcpServers")
      case _ => Left("not an object")
    }

  private def field(entry: Json.Obj, name: String): Option[String] =
    entry.get(name) match
      case Some(Json.Str(value)) => Some(value)
      case _                     => None

  private def keys(entry: Json.Obj): Set[String] =
    entry.fields.map(_._1).toSet

  private def header(entry: Json.Obj): Option[String] =
    entry.get("headers") match
      case Some(headers: Json.Obj) => field(headers, keyName)
      case _                       => None
end Hosts
