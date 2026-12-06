package terret.grok

import terret.config.CommandBudget
import terret.permission.{Ceiling, Permission, PermissionPolicy}
import terret.session.{SessionGhPort, SessionGhSide, SessionGhTool}
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, ZIO}

object PermissionChoiceSpec extends ZIOSpecDefault:
  private val options = Json.Arr(
    Json.Obj("optionId" -> Json.Str("allow-once"), "kind"  -> Json.Str("allow_once")),
    Json.Obj("optionId" -> Json.Str("reject-once"), "kind" -> Json.Str("reject_once")),
  )

  private val commands = Ceiling(Set(Permission.ReadWorkspace, Permission.RunCommands))
  private val both     = Ceiling(Set(Permission.ReadWorkspace, Permission.WriteWorkspace, Permission.RunCommands))

  def spec = suite("PermissionChoice")(
    test("inherit allows and a closed ceiling rejects an edit") {
      checked(PermissionPolicy.Inherit, Ceiling.all, params("edit")).flatMap { allowed =>
        checked(PermissionPolicy.Closed, Ceiling.closed, params("edit")).map { denied =>
          assertTrue(
            allowed == PermissionAnswer.Selected("allow-once"),
            denied == PermissionAnswer.Refused(
              "reject-once",
              "",
              "edit needs WriteWorkspace, clamped by server policy",
            ),
          )
        }
      }
    },
    test("spawn_subagent needs SpawnSubagents and stays inside the session") {
      val granted   = Ceiling(both.allow + Permission.SpawnSubagents)
      val plain     = spawn(Json.Obj("prompt" -> Json.Str("look")))
      val wide      = spawn(Json.Obj("prompt" -> Json.Str("look"), "isolation" -> Json.Str("worktree")))
      val shaped    = spawn(Json.Obj("prompt" -> Json.Str("look"), "readRoots" -> Json.Obj("path" -> Json.Str("/etc"))))
      val disguised = Json.Obj(
        "toolCall" -> Json.Obj(
          "toolCallId" -> Json.Str("call_h"),
          "kind"       -> Json.Str("fetch"),
          "title"      -> Json.Str("spawn_subagent"),
          "rawInput"   -> Json.Obj("prompt" -> Json.Str("look")),
        ),
        "options" -> options,
      )
      for
        missing   <- checked(PermissionPolicy.Clamp(both), both, plain)
        allowed   <- checked(PermissionPolicy.Clamp(granted), granted, plain)
        refused   <- checked(PermissionPolicy.Clamp(granted), granted, wide)
        shapedOut <- checked(PermissionPolicy.Clamp(granted), granted, shaped)
        inherited <- checked(PermissionPolicy.Inherit, granted, wide)
        hidden    <- checked(PermissionPolicy.Clamp(both), both, disguised)
      yield assertTrue(
        missing == PermissionAnswer.Refused(
          "reject-once",
          "call_h",
          "spawn_subagent needs SpawnSubagents, clamped by server policy",
        ),
        allowed == PermissionAnswer.Selected("allow-once"),
        refused == PermissionAnswer.Refused(
          "reject-once",
          "call_h",
          "spawn_subagent isolation is wider than the session",
        ),
        shapedOut == PermissionAnswer.Refused(
          "reject-once",
          "call_h",
          "spawn_subagent reads are wider than the session",
        ),
        inherited == PermissionAnswer.Refused(
          "reject-once",
          "call_h",
          "spawn_subagent isolation is wider than the session",
        ),
        hidden == PermissionAnswer.Refused(
          "reject-once",
          "call_h",
          "spawn_subagent needs SpawnSubagents, clamped by server policy",
        ),
      )
    },
    test("an unknown kind under a partial ceiling is denied") {
      val clamped = PermissionPolicy.Clamp(Ceiling.all)
      checked(clamped, Ceiling.all, params("other")).flatMap { unknown =>
        checked(PermissionPolicy.Closed, Ceiling.closed, params("think")).map { thought =>
          assertTrue(
            unknown == PermissionAnswer.Refused("reject-once", "", "other needs a granted permission"),
            thought == PermissionAnswer.Selected("allow-once"),
          )
        }
      }
    },
    test("a shell write needs both grants and a path inside an allowed root") {
      val inside  = shell("echo hi > out.txt")
      val devNull = shell("echo hi > /dev/null")
      val outside = shell("echo hi > /tmp/terret-probe.log")
      val version = shell("./histos --version")
      for
        granted  <- checked(PermissionPolicy.Clamp(both), both, inside)
        readOnly <- checked(PermissionPolicy.Clamp(commands), commands, devNull)
        missing  <- checked(PermissionPolicy.Clamp(commands), commands, inside)
        escaped  <- checked(PermissionPolicy.Clamp(both), both, outside)
        scratch  <- ZIO.fromEither(Workspace.from("/tmp")).orDieWith(_ => new IllegalArgumentException("workspace"))
        rooted   <- checked(PermissionPolicy.Clamp(both), both, outside, Chunk(scratch))
        command  <- checked(PermissionPolicy.Clamp(commands), commands, version)
      yield assertTrue(
        granted == PermissionAnswer.Selected("allow-once"),
        readOnly == PermissionAnswer.Selected("allow-once"),
        missing == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "run_terminal_command needs WriteWorkspace, clamped by server policy",
        ),
        escaped == PermissionAnswer
          .Refused(
            "reject-once",
            "call_1",
            "run_terminal_command writes /tmp/terret-probe.log, outside the workspace; grant it in terret.writeRoots",
          ),
        rooted == PermissionAnswer.Selected("allow-once"),
        command == PermissionAnswer.Selected("allow-once"),
      )
    },
    test("a shell the scan would allow is refused when this host cannot sandbox") {
      val version = shell("./histos --version")
      val outside = shell("echo hi > /tmp/terret-probe.log")
      for
        denied  <- checked(PermissionPolicy.Clamp(commands), commands, version, sandbox = ShellSandbox.missing)
        escaped <- checked(PermissionPolicy.Clamp(both), both, outside, sandbox = ShellSandbox.missing)
      yield assertTrue(
        denied == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "run_terminal_command cannot be sandboxed on this host",
        ),
        escaped == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "run_terminal_command writes /tmp/terret-probe.log, outside the workspace; grant it in terret.writeRoots",
        ),
      )
    },
    test("tee and cp are writes, and an edit outside the workspace is refused") {
      val tee    = shell("echo hi | tee out.txt")
      val copied = shell("cp README.md target/x.md")
      for
        allowed <- checked(PermissionPolicy.Clamp(both), both, tee)
        denied  <- checked(PermissionPolicy.Clamp(commands), commands, copied)
        edit    <- checked(PermissionPolicy.Clamp(both), both, located("edit", "/etc/passwd"))
      yield assertTrue(
        allowed == PermissionAnswer.Selected("allow-once"),
        denied == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "run_terminal_command needs WriteWorkspace, clamped by server policy",
        ),
        edit == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "edit writes /etc/passwd, outside the workspace; grant it in terret.writeRoots",
        ),
      )
    },
    test("a recorded shell permission uses the live option ids") {
      for
        params  <- LiveBodies.json("request-permission.json")
        allowed <- checked(PermissionPolicy.Clamp(both), both, params)
        denied  <- checked(PermissionPolicy.Clamp(commands), commands, params)
      yield assertTrue(
        allowed == PermissionAnswer.Selected("allow-once"),
        denied == PermissionAnswer.Refused(
          "reject-once",
          "call-57c13523-c289-4650-b466-44fc96e26cf1-0",
          "bash needs WriteWorkspace, clamped by server policy",
        ),
      )
    },
    test("an edit checks rawInput paths and ignores file content") {
      val outside = writeFile("/etc/passwd", "class Probe {}")
      val inside  = writeFile("/work/Probe.java", "/etc/passwd")
      val listed  = writePaths("/etc/passwd")
      val nested  = writeNested("/etc/passwd")
      for
        escaped <- checked(PermissionPolicy.Clamp(both), both, outside)
        kept    <- checked(PermissionPolicy.Clamp(both), both, inside)
        paths   <- checked(PermissionPolicy.Clamp(both), both, listed)
        wrapped <- checked(PermissionPolicy.Clamp(both), both, nested)
      yield assertTrue(
        escaped == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "write writes /etc/passwd, outside the workspace; grant it in terret.writeRoots",
        ),
        kept == PermissionAnswer.Selected("allow-once"),
        paths == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "edit writes /etc/passwd, outside the workspace; grant it in terret.writeRoots",
        ),
        wrapped == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "edit writes /etc/passwd, outside the workspace; grant it in terret.writeRoots",
        ),
      )
    },
    test("use_tool names a network tool as Network") {
      val open = Ceiling(Set(Permission.ReadWorkspace, Permission.WriteWorkspace, Permission.RunCommands))
      for
        fetch   <- checked(PermissionPolicy.Clamp(open), open, hosted("web_fetch"))
        search  <- checked(PermissionPolicy.Clamp(open), open, hosted("web_search"))
        image   <- checked(PermissionPolicy.Clamp(open), open, hosted("image_gen"))
        plain   <- checked(PermissionPolicy.Clamp(open), open, hosted("list_dir"))
        granted <- checked(
          PermissionPolicy.Clamp(Ceiling.all),
          Ceiling.all,
          hosted("web_fetch"),
          hosts = NetworkPolicy(Set("example.com")),
        )
      yield assertTrue(
        fetch == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "web_fetch needs Network, clamped by server policy",
        ),
        search == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "web_search needs Network, clamped by server policy",
        ),
        image == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "image_gen needs Network, clamped by server policy",
        ),
        plain == PermissionAnswer.Refused("reject-once", "call_1", "use_tool needs a granted permission"),
        granted == PermissionAnswer.Selected("allow-once"),
      )
    },
    test("a refusal selects reject and carries the reason back") {
      val reason = "web_fetch needs Network, clamped by server policy"
      val answer = PermissionAnswer.Refused("reject-once", "call_1", reason)
      assertTrue(
        PermissionChoice.body(answer) == Json.Obj(
          "outcome" -> Json.Obj("outcome" -> Json.Str("selected"), "optionId" -> Json.Str("reject-once")),
          "_meta"   -> Json.Obj("followup_message" -> Json.Str(reason)),
        )
      )
    },
    test("a fetch without Network names the grant, and a server clamp says so") {
      val open   = Ceiling(Set(Permission.ReadWorkspace, Permission.WriteWorkspace, Permission.RunCommands))
      val domain = Json.Arr(
        Json.Obj("optionId" -> Json.Str("allow-always-domain"), "kind"  -> Json.Str("allow_always_domain")),
        Json.Obj("optionId" -> Json.Str("allow-once"), "kind"           -> Json.Str("allow_once")),
        Json.Obj("optionId" -> Json.Str("reject-once"), "kind"          -> Json.Str("reject_once")),
        Json.Obj("optionId" -> Json.Str("reject-always-domain"), "kind" -> Json.Str("reject_always_domain")),
      )
      for
        granted <- checked(
          PermissionPolicy.Clamp(Ceiling.all),
          Ceiling.all,
          fetch(domain),
          hosts = NetworkPolicy(Set("example.com")),
        )
        clamped <- checked(PermissionPolicy.Clamp(open), open, fetch(domain))
        session <- checked(PermissionPolicy.Clamp(Ceiling.all), open, fetch(domain))
        bare    <- checked(PermissionPolicy.Clamp(open), open, params("fetch"))
      yield assertTrue(
        granted == PermissionAnswer.Selected("allow-once"),
        clamped == PermissionAnswer.Refused(
          "reject-once",
          "",
          "web_fetch needs Network, clamped by server policy",
        ),
        session == PermissionAnswer.Refused("reject-once", "", "web_fetch needs Network"),
        bare == PermissionAnswer.Refused(
          "reject-once",
          "",
          "web_fetch needs Network, clamped by server policy",
        ),
      )
    },
    test("kind search stays a workspace read, and a web search needs Network") {
      val open    = Ceiling(Set(Permission.ReadWorkspace, Permission.WriteWorkspace, Permission.RunCommands))
      val reading = Ceiling(Set(Permission.ReadWorkspace))
      for
        local <- checked(PermissionPolicy.Clamp(reading), reading, params("search"))
        named <- checked(PermissionPolicy.Clamp(open), open, searchTool)
        read  <- checked(
          PermissionPolicy.Clamp(Ceiling(Set(Permission.RunCommands))),
          Ceiling(Set.empty[Permission]),
          params("search"),
        )
      yield assertTrue(
        local == PermissionAnswer.Selected("allow-once"),
        named == PermissionAnswer.Refused(
          "reject-once",
          "",
          "web_search needs Network, clamped by server policy",
        ),
        read == PermissionAnswer.Refused(
          "reject-once",
          "",
          "search needs ReadWorkspace, clamped by server policy",
        ),
      )
    },
    test("an MCP call needs a grant, and a network use_tool stays Network") {
      val version = McpAccess(McpPolicy(Chunk(McpGrant("histos", Some(Set("version"))))), Set("histos"))
      val every   = McpAccess(McpPolicy(Chunk(McpGrant("histos", None))), Set("histos"))
      val absent  = McpAccess(McpPolicy(Chunk(McpGrant("histos", None))), Set.empty)
      for
        search   <- checked(PermissionPolicy.Inherit, Ceiling.all, mcpSearch)
        allowed  <- checked(PermissionPolicy.Closed, Ceiling.closed, hosted("histos__version"), access = version)
        tool     <- checked(PermissionPolicy.Closed, Ceiling.closed, hosted("histos__compile"), access = version)
        server   <- checked(PermissionPolicy.Clamp(Ceiling.all), Ceiling.all, hosted("metals__graph"), access = version)
        prefixed <- checked(PermissionPolicy.Inherit, Ceiling.all, hosted("mcp__histos__cache_clean"), access = every)
        missing  <- checked(PermissionPolicy.Closed, Ceiling.closed, hosted("histos__version"), access = absent)
        unqualified <- checked(PermissionPolicy.Clamp(Ceiling.all), Ceiling.all, hosted("list_dir"), access = every)
        network     <- checked(PermissionPolicy.Closed, Ceiling.closed, hosted("web_fetch"), access = every)
      yield assertTrue(
        search == PermissionAnswer.Refused("reject-once", "call_1", "search_tool needs an MCP grant in terret.mcp"),
        allowed == PermissionAnswer.Selected("allow-once"),
        tool == PermissionAnswer.Refused("reject-once", "call_1", "compile needs an MCP grant on histos"),
        server == PermissionAnswer.Refused("reject-once", "call_1", "metals needs an MCP grant in terret.mcp"),
        prefixed == PermissionAnswer.Selected("allow-once"),
        missing == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "histos is granted but .mcp.json does not define it",
        ),
        unqualified == PermissionAnswer.Refused("reject-once", "call_1", "use_tool needs a granted permission"),
        network == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "web_fetch needs Network, clamped by server policy",
        ),
      )
    },
    test("a session GitHub tool uses the session grant and terret.gh") {
      val writing = Ceiling(Set(Permission.ReadWorkspace, Permission.GitHubWrite))
      val plain   = Ceiling(Set(Permission.ReadWorkspace))
      val granted = Set(SessionGhSide.Read, SessionGhSide.Write)
      val trap    = McpAccess(
        McpPolicy(Chunk(McpGrant(SessionGhPort.serverName, None))),
        Set(SessionGhPort.serverName),
      )
      val push = sessionTool(SessionGhTool.Push)
      val list = sessionTool(SessionGhTool.PrList)
      for
        allowed  <- checked(PermissionPolicy.Inherit, Ceiling.all, push, gh = granted)
        prefixed <- checked(
          PermissionPolicy.Inherit,
          Ceiling.all,
          sessionTool(SessionGhTool.Push, "mcp__"),
          gh = granted,
        )
        read    <- checked(PermissionPolicy.Clamp(writing), writing, list, gh = granted)
        session <- checked(PermissionPolicy.Clamp(plain), plain, push, access = trap, gh = granted)
        process <- checked(PermissionPolicy.Inherit, Ceiling.all, push, access = trap)
        unknown <- checked(
          PermissionPolicy.Inherit,
          Ceiling.all,
          hosted(s"${SessionGhPort.serverName}__gh_force"),
          gh = granted,
        )
        other <- checked(PermissionPolicy.Inherit, Ceiling.all, hosted("metals__graph"), access = trap, gh = granted)
      yield assertTrue(
        allowed == PermissionAnswer.Selected("allow-once"),
        prefixed == PermissionAnswer.Selected("allow-once"),
        read == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          s"${SessionGhTool.PrList.wire} needs GitHubRead, clamped by server policy",
        ),
        session == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          s"${SessionGhTool.Push.wire} needs GitHubWrite, clamped by server policy",
        ),
        process == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          s"${SessionGhTool.Push.wire} needs a gh ${SessionGhSide.Write.name} grant in terret.gh",
        ),
        unknown == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          s"gh_force is not a ${SessionGhPort.serverName} tool",
        ),
        other == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "metals needs an MCP grant in terret.mcp",
        ),
      )
    },
    test("a host must be granted, and a missing Network still names Network") {
      val open    = Ceiling(Set(Permission.ReadWorkspace, Permission.WriteWorkspace, Permission.RunCommands))
      val example = NetworkPolicy(Set("example.com"))
      for
        allowed  <- checked(PermissionPolicy.Clamp(Ceiling.all), Ceiling.all, hosted("web_fetch"), hosts = example)
        other    <- checked(PermissionPolicy.Inherit, Ceiling.all, hosted("web_fetch"), hosts = example)
        missing  <- checked(PermissionPolicy.Clamp(Ceiling.all), Ceiling.all, hosted("web_fetch"))
        hostless <- checked(PermissionPolicy.Clamp(Ceiling.all), Ceiling.all, searchTool, hosts = example)
        closed   <- checked(PermissionPolicy.Clamp(open), open, hosted("web_fetch"), hosts = example)
      yield assertTrue(
        allowed == PermissionAnswer.Selected("allow-once"),
        other == PermissionAnswer.Selected("allow-once"),
        missing == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "example.com needs a network grant in terret.network",
        ),
        hostless == PermissionAnswer.Refused(
          "reject-once",
          "",
          "web_search needs a host grant in terret.network",
        ),
        closed == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          "web_fetch needs Network, clamped by server policy",
        ),
      )
    },
    test("a watch is refused under inherit and under a command grant") {
      val follow     = shell("tail -F target/assembly.log | grep done")
      val tool       = named("monitor")
      val background = shell("echo hi", "block_until_ms" -> Json.Num(java.math.BigDecimal.ZERO))
      val capped     = shell(
        "echo hi",
        "timeout_ms" -> Json.Num(java.math.BigDecimal.valueOf(CommandBudget.commandDefault.toMillis + 1)),
      )
      val textual = shell("echo hi", "timeout_ms" -> Json.Str("999999999"))
      val hidden  = shell("echo hi", "block_until_ms" -> Json.Str("soon"))
      val finite  = shell("echo hi", "block_until_ms" -> Json.Num(java.math.BigDecimal.valueOf(1000)))
      for
        command <- checked(PermissionPolicy.Inherit, Ceiling.all, follow)
        watched <- checked(PermissionPolicy.Inherit, Ceiling.all, tool)
        zero    <- checked(PermissionPolicy.Clamp(commands), commands, background)
        over    <- checked(PermissionPolicy.Clamp(commands), commands, capped)
        text    <- checked(PermissionPolicy.Clamp(commands), commands, textual)
        bad     <- checked(PermissionPolicy.Clamp(commands), commands, hidden)
        kept    <- checked(PermissionPolicy.Clamp(commands), commands, finite)
      yield assertTrue(
        reason(command).exists(text => text.contains("foreground") && text.contains("exit code")),
        reason(watched).exists(_.contains("monitor")),
        reason(zero).exists(_.contains("background")),
        reason(over).exists(_.contains("terret") == false) && reason(over).exists(_.contains("foreground")),
        reason(text).exists(_.contains("foreground")),
        reason(bad).exists(_.contains("hides")),
        kept == PermissionAnswer.Selected("allow-once"),
      )
    },
    test("a watch tool is the tool id, not the execute title") {
      val titled = Json.Obj(
        "toolCall" -> Json.Obj(
          "toolCallId" -> Json.Str("call_1"),
          "kind"       -> Json.Str("other"),
          "title"      -> Json.Str("Execute `monitor`"),
          "name"       -> Json.Str("read_file"),
        ),
        "options" -> options,
      )
      val titleOnly = Json.Obj(
        "toolCall" -> Json.Obj(
          "toolCallId" -> Json.Str("call_1"),
          "kind"       -> Json.Str("other"),
          "title"      -> Json.Str("monitor"),
        ),
        "options" -> options,
      )
      val wrapped = Json.Obj(
        "toolCall" -> Json.Obj(
          "toolCallId" -> Json.Str("call_1"),
          "kind"       -> Json.Str("other"),
          "title"      -> Json.Str("Execute `echo hi`"),
          "rawInput"   -> Json.Obj(
            "variant"   -> Json.Str("UseTool"),
            "tool_name" -> Json.Str("get_command_or_subagent_output"),
          ),
          "_meta" -> Json.Obj("x.ai/tool" -> Json.Obj("name" -> Json.Str("use_tool"))),
        ),
        "options" -> options,
      )
      val shell = Json.Obj(
        "toolCall" -> Json.Obj(
          "toolCallId" -> Json.Str("call_1"),
          "kind"       -> Json.Str("execute"),
          "title"      -> Json.Str("Execute `monitor`"),
          "rawInput"   -> Json.Obj("command" -> Json.Str("echo hi")),
        ),
        "options" -> options,
      )
      for
        file    <- checked(PermissionPolicy.Inherit, Ceiling.all, titled)
        bare    <- checked(PermissionPolicy.Inherit, Ceiling.all, titleOnly)
        watched <- checked(PermissionPolicy.Inherit, Ceiling.all, wrapped)
        ran     <- checked(PermissionPolicy.Inherit, Ceiling.all, shell)
      yield assertTrue(
        file == PermissionAnswer.Selected("allow-once"),
        bare == PermissionAnswer.Selected("allow-once"),
        reason(watched).exists(_.contains("get_command_or_subagent_output")),
        ran == PermissionAnswer.Selected("allow-once"),
      )
    },
    test("a missing matching option cancels") {
      val allowOnly = Json.Obj(
        "toolCall" -> Json.Obj("kind" -> Json.Str("edit")),
        "options"  -> Json.Arr(Json.Obj("optionId" -> Json.Str("allow-once"), "kind" -> Json.Str("allow_once"))),
      )
      checked(PermissionPolicy.Closed, Ceiling.closed, allowOnly).map { answer =>
        assertTrue(
          answer == PermissionAnswer.Cancelled,
          PermissionChoice.body(answer) == Json.Obj("outcome" -> Json.Obj("outcome" -> Json.Str("cancelled"))),
        )
      }
    },
  )

  private def spawn(raw: Json.Obj): Json =
    Json.Obj(
      "toolCall" -> Json.Obj(
        "toolCallId" -> Json.Str("call_h"),
        "kind"       -> Json.Str("other"),
        "title"      -> Json.Str("spawn_subagent"),
        "rawInput"   -> raw,
      ),
      "options" -> options,
    )

  private def params(kind: String): Json =
    Json.Obj("toolCall" -> Json.Obj("kind" -> Json.Str(kind)), "options" -> options)

  private def fetch(choices: Json.Arr): Json =
    Json.Obj(
      "toolCall" -> Json.Obj(
        "kind"     -> Json.Str("fetch"),
        "rawInput" -> Json.Obj("variant" -> Json.Str("WebFetch"), "url" -> Json.Str("https://example.com")),
        "_meta"    -> Json.Obj("x.ai/tool" -> Json.Obj("name" -> Json.Str("web_fetch"))),
      ),
      "options" -> choices,
    )

  private val searchTool: Json =
    Json.Obj(
      "toolCall" -> Json.Obj(
        "kind"     -> Json.Str("search"),
        "rawInput" -> Json.Obj("variant" -> Json.Str("WebSearch")),
      ),
      "options" -> options,
    )

  private def shell(command: String, extra: (String, Json)*): Json =
    Json.Obj(
      "toolCall" -> Json.Obj(
        "toolCallId" -> Json.Str("call_1"),
        "kind"       -> Json.Str("execute"),
        "rawInput"   -> Json.Obj(("command" -> Json.Str(command)) +: extra.toList*),
      ),
      "options" -> options,
    )

  private def named(tool: String): Json =
    Json.Obj(
      "toolCall" -> Json.Obj(
        "toolCallId" -> Json.Str("call_1"),
        "kind"       -> Json.Str("other"),
        "name"       -> Json.Str(tool),
      ),
      "options" -> options,
    )

  private def reason(answer: PermissionAnswer): Option[String] =
    answer match
      case PermissionAnswer.Refused(_, _, text) => Some(text)
      case _                                    => None

  private def writeFile(path: String, content: String): Json =
    Json.Obj(
      "toolCall" -> Json.Obj(
        "toolCallId" -> Json.Str("call_1"),
        "kind"       -> Json.Str("edit"),
        "rawInput"   -> Json.Obj(
          "variant"   -> Json.Str("Write"),
          "file_path" -> Json.Str(path),
          "content"   -> Json.Str(content),
        ),
      ),
      "options" -> options,
    )

  private def writePaths(path: String): Json =
    Json.Obj(
      "toolCall" -> Json.Obj(
        "toolCallId" -> Json.Str("call_1"),
        "kind"       -> Json.Str("edit"),
        "rawInput"   -> Json.Obj("paths" -> Json.Arr(Json.Str(path))),
      ),
      "options" -> options,
    )

  private def writeNested(path: String): Json =
    Json.Obj(
      "toolCall" -> Json.Obj(
        "toolCallId" -> Json.Str("call_1"),
        "kind"       -> Json.Str("edit"),
        "rawInput"   -> Json.Obj("wrapper" -> Json.Obj("path" -> Json.Str(path))),
      ),
      "options" -> options,
    )

  private def sessionTool(tool: SessionGhTool, prefix: String = ""): Json =
    hosted(s"$prefix${SessionGhPort.serverName}__${tool.wire}")

  private def hosted(tool: String): Json =
    Json.Obj(
      "toolCall" -> Json.Obj(
        "toolCallId" -> Json.Str("call_1"),
        "kind"       -> Json.Str("other"),
        "title"      -> Json.Str(tool),
        "rawInput"   -> Json.Obj(
          "variant"    -> Json.Str("UseTool"),
          "tool_name"  -> Json.Str(tool),
          "tool_input" -> Json.Obj(
            "url"   -> Json.Str("https://example.com"),
            "query" -> Json.Str("/etc/passwd"),
          ),
        ),
        "_meta" -> Json.Obj("x.ai/tool" -> Json.Obj("name" -> Json.Str("use_tool"))),
      ),
      "options" -> options,
    )

  private def located(kind: String, path: String): Json =
    Json.Obj(
      "toolCall" -> Json.Obj(
        "toolCallId" -> Json.Str("call_1"),
        "kind"       -> Json.Str(kind),
        "locations"  -> Json.Arr(Json.Obj("path" -> Json.Str(path))),
      ),
      "options" -> options,
    )

  private val mcpSearch: Json =
    Json.Obj(
      "toolCall" -> Json.Obj(
        "toolCallId" -> Json.Str("call_1"),
        "kind"       -> Json.Str("other"),
        "title"      -> Json.Str("search_tool"),
        "_meta"      -> Json.Obj("x.ai/tool" -> Json.Obj("name" -> Json.Str("search_tool"))),
      ),
      "options" -> options,
    )

  private def checked(
      policy: PermissionPolicy,
      ceiling: Ceiling,
      params: Json,
      roots: Chunk[Workspace] = Chunk.empty,
      access: McpAccess = McpAccess.closed,
      hosts: NetworkPolicy = NetworkPolicy.empty,
      sandbox: ShellSandbox = ShellSandbox.ready,
      gh: Set[SessionGhSide] = Set.empty,
  ) =
    ZIO
      .fromEither(Workspace.from("/work"))
      .flatMap { root =>
        PermissionChoice.decide(
          policy,
          ceiling,
          root,
          Chunk.empty,
          roots,
          params,
          FileRoots.unchanged,
          access,
          hosts,
          sandbox = sandbox,
          gh = gh,
        )
      }
      .orDieWith(_ => new IllegalArgumentException("workspace"))
end PermissionChoiceSpec
