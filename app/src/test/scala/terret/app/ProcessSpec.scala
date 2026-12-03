package terret.app

import heddle.mcp.approval.StepUp
import heddle.mcp.protocol.{ClientRequest, Message, Methods, ProtocolVersion, RequestId, ToolName}
import heddle.mcp.transport.Http
import terret.mcp.{EventsKey, Opened, RunJob}
import terret.memory.{InMemory, Script}
import terret.model.ModelCatalog
import terret.permission.PermissionPolicy
import terret.proc.WritableTmp
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.json.*
import zio.test.*
import terret.config.{CommandBudget, CommandBudgetError}
import zio.durationInt
import zio.{Chunk, ConfigProvider, Exit, Scope, ZIO, ZLayer}
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermissions
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*

object ProcessSpec extends ZIOSpecDefault:
  def spec = suite("process")(
    test("an empty config is the local Warp default") {
      ZIO
        .config(ProcessConfig.raw)
        .mapError(ProcessError.Config(_))
        .flatMap(raw => ProcessConfig.load(raw))
        .withConfigProvider(ConfigProvider.fromMap(Map.empty))
        .map { config =>
          assertTrue(
            config == ProcessConfig.local,
            config.budget == CommandBudget.default,
            config.listen match
              case http: Listen.Http =>
                WarpLocal
                  .url(http.host, http.port) == "http://127.0.0.1:8080/mcp"
              case Listen.Stdio => false,
          )
        }
    },
    test("passkey configuration starts closed and validates the relying party and credential file") {
      val base = defaults.copy(transport = None)
      for
        closed   <- ProcessConfig.load(base)
        relative <- ProcessConfig.load(base.copy(passkeyFile = Some("passkeys.json"))).either
        invalid  <- ProcessConfig.load(base.copy(passkeyFile = Some("/var/passkeys\u0000.json"))).either
        blank    <- ProcessConfig.load(base.copy(passkeyRpId = " ")).either
        unknown  <- ProcessConfig.load(base.copy(passkeyUserVerification = "sometimes")).either
        config   <- ZIO
          .config(ProcessConfig.raw)
          .flatMap(ProcessConfig.load)
          .withConfigProvider(
            ConfigProvider.fromMap(
              Map(
                "terret.passkey.rpId"             -> "terret.example",
                "terret.passkey.origins"          -> "https://terret.example, https://other.terret.example",
                "terret.passkey.userVerification" -> "preferred",
                "terret.passkey.file"             -> "/var/passkeys.json",
              )
            )
          )
      yield assertTrue(
        closed.passkey == PasskeySettings.closed,
        relative == Left(ProcessError.Passkey(PasskeyError.File)),
        invalid == Left(ProcessError.Passkey(PasskeyError.File)),
        blank == Left(ProcessError.Passkey(PasskeyError.RpId)),
      ) && assertTrue(
        unknown == Left(ProcessError.Passkey(PasskeyError.UserVerification("sometimes"))),
        config.passkey.rpId == "terret.example",
        config.passkey.origins == Set("https://terret.example", "https://other.terret.example"),
        config.passkey.userVerification == heddle.oauth.passkey.UserVerification.Preferred,
      ) && assertTrue(
        config.passkey.file.contains(Path.of("/var/passkeys.json"))
      )
    },
    test("command timeout, stall, and progress reject a non-positive duration") {
      val base     = defaults.copy(transport = None)
      val provided = ZIO
        .config(ProcessConfig.raw)
        .mapError(ProcessError.Config(_))
        .flatMap(raw => ProcessConfig.load(raw))
        .withConfigProvider(
          ConfigProvider.fromMap(Map("terret.command.timeout" -> "20 minutes", "terret.command.stall" -> "0 seconds"))
        )
        .either
      val decodedPace = ZIO
        .config(ProcessConfig.raw)
        .mapError(ProcessError.Config(_))
        .flatMap(raw => ProcessConfig.load(raw))
        .withConfigProvider(ConfigProvider.fromMap(Map("terret.command.progress" -> "2 minutes")))
      for
        zero     <- ProcessConfig.load(base.copy(commandTimeout = zio.Duration.Zero)).either
        negative <- ProcessConfig.load(base.copy(commandStall = (-1).seconds)).either
        pace     <- ProcessConfig.load(base.copy(commandProgress = zio.Duration.Zero)).either
        decoded  <- provided
        config   <- decodedPace
      yield assertTrue(
        zero == Left(ProcessError.Command(CommandBudgetError.NonPositive("command.timeout"))),
        negative == Left(ProcessError.Command(CommandBudgetError.NonPositive("command.stall"))),
        pace == Left(ProcessError.Command(CommandBudgetError.NonPositive("command.progress"))),
        decoded == Left(ProcessError.Command(CommandBudgetError.NonPositive("command.stall"))),
      ) && assertTrue(
        config.budget.progress == 2.minutes,
        config.budget.command == CommandBudget.commandDefault,
      )
    },
    test("stdio, a clamp, and a socket bind decode") {
      ProcessConfig
        .load(
          ProcessConfig.Raw(
            listen = "stdio",
            host = WarpLocal.Host,
            port = WarpLocal.Port,
            policy = "Clamp",
            allow = "ReadWorkspace, Network",
            root = Some("/work"),
            version = "dev",
            harness = "grok",
            command = Some("grok"),
            profile = None,
            transport = Some("AcpWebSocket"),
            approval = Some("Always"),
            bindHost = Some("127.0.0.1"),
            bindPort = Some(6767),
            bindSecret = Some("secret"),
          )
        )
        .either
        .map { parsed =>
          assertTrue(
            parsed.map(_.listen) == Right(Listen.Stdio),
            parsed.map(_.policy) == Right(
              PermissionPolicy.Clamp(
                terret.permission.Ceiling(
                  Set(
                    terret.permission.Permission.ReadWorkspace,
                    terret.permission.Permission.Network,
                  )
                )
              )
            ),
            parsed.map(_.root) == Workspace.from("/work").map(Some(_)),
            parsed.map(_.harness) == terret.grok.AcpBind
              .make("127.0.0.1", 6767, "secret")
              .map { bind =>
                ProcessHarness.Grok(
                  terret.grok.GrokConfig
                    .socket(bind)
                    .withApproval(terret.grok.GrokApproval.Always)
                )
              }
              .left
              .map(ProcessError.Grok(_)),
          )
        }
    },
    test("dsh is the other harness, and the other harness's keys are refused") {
      val made = terret.dsh.DshConfig
        .make("dsh", "sdk")
        .map(ProcessHarness.Dsh(_))
        .left
        .map(ProcessError.Dsh(_))
      for
        selected <- ProcessConfig
          .load(
            defaults.copy(
              harness = "dsh",
              command = None,
              profile = Some("sdk"),
              transport = None,
              approval = None,
            )
          )
          .either
        blank <- ProcessConfig
          .load(
            defaults.copy(
              harness = "dsh",
              command = None,
              profile = Some(""),
              transport = None,
              approval = None,
            )
          )
          .either
        profile <- ProcessConfig.load(defaults.copy(profile = Some("headless"))).either
        keys    <- ProcessConfig.load(defaults.copy(harness = "dsh")).either
        unknown <- ProcessConfig.load(defaults.copy(harness = "codex")).either
      yield assertTrue(
        selected.map(_.harness) == made,
        blank == Left(ProcessError.Dsh(terret.dsh.DshConfigError.EmptyProfile)),
        profile == Left(ProcessError.ProfileUnexpected),
        keys == Left(ProcessError.GrokKeys),
      ) && assertTrue(
        unknown == Left(ProcessError.Harness("codex"))
      )
    },
    test("ask under a ceiling uses stdio, and an explicit cli ask is refused") {
      for
        dir       <- scratch("process-extra-roots")
        omitted   <- ProcessConfig.load(defaults.copy(transport = None)).either
        explicit  <- ProcessConfig.load(defaults).either
        inherited <- ProcessConfig.load(defaults.copy(policy = "Inherit", transport = None)).either
        roots     <- ProcessConfig.load(defaults.copy(transport = None, writeRoots = Some("work"))).either
        writes    <- ProcessConfig.load(defaults.copy(transport = None, writeRoots = Some(dir.toString))).either
        readWork  <- ProcessConfig.load(defaults.copy(transport = None, readRoots = Some("work"))).either
        reads     <- ProcessConfig.load(defaults.copy(transport = None, readRoots = Some(dir.toString))).either
      yield assertTrue(
        omitted.map(_.harness) == Right(
          ProcessHarness.Grok(terret.grok.GrokConfig.stdio)
        ),
        explicit == Left(ProcessError.CliAsk),
        inherited.map(_.harness) == Right(
          ProcessHarness.Grok(terret.grok.GrokConfig.cli)
        ),
        roots == Left(
          ProcessError.Root(
            RootSetting.WriteRoots,
            terret.grok.RootPathError.InvalidLiteral("work", terret.grok.AbsPathError.NotAbsolute),
          )
        ),
      ) && assertTrue(
        writes.map(_.writeRoots.map(_.path)) == Right(Chunk(dir)),
        writes.map(_.readRoots.map(_.path)) == Right(Chunk(dir)),
        readWork ==
          Left(
            ProcessError.Root(
              RootSetting.ReadRoots,
              terret.grok.RootPathError.InvalidLiteral("work", terret.grok.AbsPathError.NotAbsolute),
            )
          ),
        reads.map(_.readRoots.map(_.path)) == Right(Chunk(dir)),
      ) && assertTrue(
        reads.map(_.writeRoots) == Right(Chunk.empty)
      )
    },
    test("configured roots reject controls before trimming and populated CSV rejects empty components") {
      val base  = defaults.copy(transport = None)
      val cases = Chunk(
        (base.copy(root = Some("/tmp/root\n")), "terret.root"),
        (base.copy(readRoots = Some("\t/tmp/root")), "terret.readRoots"),
        (base.copy(writeRoots = Some("/tmp/root\u007f")), "terret.writeRoots"),
        (base.copy(writeRoots = Some("/tmp/root\u0000")), "terret.writeRoots"),
        (base.copy(readRoots = Some("/tmp/root,,/tmp/other")), "terret.readRoots"),
        (base.copy(writeRoots = Some("/tmp/root,")), "terret.writeRoots"),
        (base.copy(readRoots = Some(",/tmp/root")), "terret.readRoots"),
        (base.copy(writeRoots = Some("/tmp/root, ,/tmp/other")), "terret.writeRoots"),
      )
      ZIO
        .foreach(cases) { (raw, setting) =>
          ProcessConfig.load(raw).either.map(result => assertTrue(result.left.exists(_.render.contains(setting))))
        }
        .map(results => results.foldLeft(assertTrue(true))(_ && _))
    },
    test("unset and intentionally empty root lists stay empty") {
      for
        unset <- ProcessConfig.load(defaults.copy(transport = None))
        empty <- ProcessConfig.load(defaults.copy(transport = None, readRoots = Some(""), writeRoots = Some("   ")))
      yield assertTrue(
        unset.readRoots.isEmpty,
        unset.writeRoots.isEmpty,
        empty.readRoots.isEmpty,
        empty.writeRoots.isEmpty,
      )
    },
    test("root validation fails on cycles and retains valid aliases without caching their targets") {
      ZIO.scoped {
        for
          dir   <- scratch("process-roots")
          paths <- ZIO.attempt {
            val root   = dir.toAbsolutePath
            val target = Files.createDirectory(root.resolve("real"))
            val alias  = Files.createSymbolicLink(root.resolve("alias"), target)
            val cycle  = Files.createSymbolicLink(root.resolve("cycle"), Path.of("cycle"))
            (alias, cycle)
          }
          (alias, cycle) = paths
          base           = defaults.copy(transport = None)
          loaded <- ProcessConfig.load(
            base.copy(root = Some(alias.toString), readRoots = Some(alias.toString), writeRoots = Some(alias.toString))
          )
          failed <- ProcessConfig.load(base.copy(root = Some(cycle.toString), state = Some("relative"))).either
          _      <- ZIO.attempt {
            Files.delete(alias)
            Files.createSymbolicLink(alias, cycle)
          }
          changed <- ProcessConfig.load(base.copy(writeRoots = Some(alias.toString))).either
        yield assertTrue(
          loaded.root.map(_.path).contains(alias),
          loaded.readRoots.map(_.path) == Chunk(alias),
          loaded.writeRoots.map(_.path) == Chunk(alias),
          failed.left.exists(error => error.render.contains("terret.root") && error.render.contains(cycle.toString)),
        ) && assertTrue(
          changed.left.exists(_.render.contains("terret.writeRoots"))
        )
      }
    },
    test("startup rejects a root beneath a regular file for every root setting") {
      ZIO.scoped {
        for
          dir  <- scratch("process-file-prefix")
          file <- ZIO.attemptBlocking {
            Files.writeString(dir.resolve(".gitconfig"), "").toRealPath()
          }
          invalid = file.resolve("missing/child").toString
          base    = defaults.copy(transport = None)
          cases   = Chunk(
            (base.copy(root = Some(invalid)), RootSetting.Root),
            (base.copy(readRoots = Some(invalid)), RootSetting.ReadRoots),
            (base.copy(writeRoots = Some(invalid)), RootSetting.WriteRoots),
          )
          results <- ZIO.foreach(cases) { (raw, setting) =>
            ProcessConfig.load(raw).either.map { result =>
              assertTrue(result == Left(ProcessError.Root(setting, terret.grok.RootPathError.NotDirectory(file))))
            }
          }
        yield results.foldLeft(assertTrue(true))(_ && _)
      }
    },
    test("startup rejects a link target that traverses a regular file before parent traversal") {
      ZIO.scoped {
        for
          dir   <- scratch("process-link-parent")
          paths <- ZIO.attemptBlocking {
            val root  = dir.toRealPath()
            val file  = Files.writeString(root.resolve("regular-file"), "")
            val alias = Files.createSymbolicLink(root.resolve("alias"), Path.of("regular-file/../future"))
            (file, alias)
          }
          (file, alias) = paths
          base          = defaults.copy(transport = None)
          cases         = Chunk(
            (base.copy(root = Some(alias.toString)), RootSetting.Root),
            (base.copy(readRoots = Some(alias.toString)), RootSetting.ReadRoots),
            (base.copy(writeRoots = Some(alias.toString)), RootSetting.WriteRoots),
          )
          results <- ZIO.foreach(cases) { (raw, setting) =>
            ProcessConfig.load(raw).either.map { result =>
              assertTrue(result == Left(ProcessError.Root(setting, terret.grok.RootPathError.NotDirectory(file))))
            }
          }
        yield results.foldLeft(assertTrue(true))(_ && _)
      }
    },
    test("startup rejects aliases that skip search permission through dot or parent traversal") {
      ZIO.scoped {
        for
          dir   <- scratch("process-search-permission")
          paths <- ZIO.attemptBlocking {
            val root    = dir.toRealPath()
            val blocked = Files.createDirectory(root.resolve("blocked"))
            Files.createDirectory(root.resolve("granted"))
            val parent = Files.createSymbolicLink(root.resolve("parent"), Path.of("blocked/../granted"))
            val dot    = Files.createSymbolicLink(root.resolve("dot"), Path.of("blocked/."))
            (blocked, parent, dot)
          }
          (blocked, parent, dot) = paths
          _ <- ZIO.acquireRelease(
            ZIO.attemptBlocking {
              val permissions = Files.getPosixFilePermissions(blocked)
              Files.setPosixFilePermissions(blocked, PosixFilePermissions.fromString("r--------"))
              permissions
            }
          )(permissions => ZIO.attemptBlocking(Files.setPosixFilePermissions(blocked, permissions)).orDie)
          base = defaults.copy(transport = None)
          results <- ZIO.foreach(Chunk((parent, blocked.resolve("..")), (dot, blocked.resolve(".")))) {
            (alias, denied) =>
              val cases = Chunk(
                (base.copy(root = Some(alias.toString)), RootSetting.Root),
                (base.copy(readRoots = Some(alias.toString)), RootSetting.ReadRoots),
                (base.copy(writeRoots = Some(alias.toString)), RootSetting.WriteRoots),
              )
              ZIO.foreach(cases) { (raw, setting) =>
                ProcessConfig.load(raw).either.map { result =>
                  assertTrue(result == Left(ProcessError.Root(setting, terret.grok.RootPathError.AccessDenied(denied))))
                }
              }
          }
        yield results.flatten.foldLeft(assertTrue(true))(_ && _)
      }
    },
    test("all root settings reject aliases whose resolved spelling contains controls") {
      ZIO.scoped {
        for
          dir   <- scratch("process-root-controls")
          paths <- ZIO.attemptBlocking {
            val root   = dir.toRealPath()
            val target = Files.createDirectory(root.resolve("control\n"))
            val alias  = Files.createSymbolicLink(root.resolve("alias"), target)
            (alias, target.toRealPath())
          }
          (alias, target) = paths
          base            = defaults.copy(transport = None)
          cases           = Chunk(
            (base.copy(root = Some(alias.toString)), RootSetting.Root),
            (base.copy(readRoots = Some(alias.toString)), RootSetting.ReadRoots),
            (base.copy(writeRoots = Some(alias.toString)), RootSetting.WriteRoots),
          )
          results <- ZIO.foreach(cases) { (raw, setting) =>
            ProcessConfig.load(raw).either.map { result =>
              assertTrue(
                result == Left(
                  ProcessError.Root(
                    setting,
                    terret.grok.RootPathError.InvalidResolved(target.toString, terret.grok.AbsPathError.Illegal),
                  )
                )
              )
            }
          }
        yield results.foldLeft(assertTrue(true))(_ && _)
      }
    },
    test("a write root is readable, normalized, and not duplicated") {
      for
        dir <- scratch("process-readable-roots")
        read  = dir.resolve("r")
        write = dir.resolve("w")
        both <- ProcessConfig
          .load(
            defaults.copy(transport = None, readRoots = Some(read.toString), writeRoots = Some(write.toString))
          )
          .either
        same <- ProcessConfig
          .load(
            defaults.copy(transport = None, readRoots = Some(write.toString), writeRoots = Some(write.toString))
          )
          .either
        normalized <- ProcessConfig
          .load(
            defaults.copy(transport = None, writeRoots = Some(dir.resolve("foo/../bar").toString))
          )
          .either
        tilde <- ProcessConfig.load(defaults.copy(transport = None, root = Some("~/.grok"))).either
      yield assertTrue(
        both.map(_.readRoots.map(_.path)) == Right(Chunk(read, write)),
        both.map(_.writeRoots.map(_.path)) == Right(Chunk(write)),
        same.map(_.readRoots.map(_.path)) == Right(Chunk(write)),
        same.map(_.writeRoots.map(_.path)) == Right(Chunk(write)),
      ) && assertTrue(
        normalized.map(_.readRoots.map(_.path)) == Right(Chunk(dir.resolve("bar"))),
        normalized.map(_.writeRoots.map(_.path)) == Right(Chunk(dir.resolve("bar"))),
        tilde == Left(
          ProcessError.Root(
            RootSetting.Root,
            terret.grok.RootPathError.InvalidLiteral("~/.grok", terret.grok.AbsPathError.NotAbsolute),
          )
        ),
      )
    },
    test("an empty version and a relative root are refused") {
      for
        empty    <- ProcessConfig.load(defaults.copy(version = "")).either
        relative <- ProcessConfig.load(defaults.copy(root = Some("work"))).either
      yield assertTrue(
        empty == Left(ProcessError.Version),
        relative == Left(
          ProcessError.Root(
            RootSetting.Root,
            terret.grok.RootPathError.InvalidLiteral("work", terret.grok.AbsPathError.NotAbsolute),
          )
        ),
      )
    },
    test("terret.grok.config selects and validates the Grok source file path") {
      val stdio      = defaults.copy(transport = None)
      val overridden = ZIO
        .config(ProcessConfig.raw)
        .mapError(ProcessError.Config(_))
        .flatMap(raw => ProcessConfig.load(raw))
        .withConfigProvider(
          ConfigProvider.fromMap(
            Map("terret.grok.config" -> "/var/terret/grok.toml")
          )
        )
      for
        selected <- ProcessConfig.load(stdio.copy(grokConfig = Some("/var/terret/grok.toml"))).either
        empty    <- ProcessConfig.load(stdio.copy(grokConfig = Some(""))).either
        invalid  <- ProcessConfig.load(stdio.copy(grokConfig = Some("broken\u0000path"))).either
        chosen   <- overridden
      yield assertTrue(
        selected.map(_.grokConfig) == Right(
          java.nio.file.Path.of("/var/terret/grok.toml")
        ),
        empty == Left(ProcessError.GrokConfigPath),
        invalid == Left(ProcessError.GrokConfigPath),
        chosen.grokConfig == java.nio.file.Path.of("/var/terret/grok.toml"),
      )
    },
    test(
      "journal limit must be positive, and access is team, audience, and owner or none"
    ) {
      for
        open <- ProcessConfig.load(defaults.copy(transport = None)).either
        zero <- ProcessConfig.load(defaults.copy(transport = None, journalLimit = 0)).either
        half <- ProcessConfig
          .load(
            defaults.copy(transport = None, accessTeam = Some("example.cloudflareaccess.com"))
          )
          .either
        pair <- ProcessConfig
          .load(
            defaults.copy(
              transport = None,
              accessTeam = Some("example.cloudflareaccess.com"),
              accessAudience = Some("aud"),
            )
          )
          .either
        bad <- ProcessConfig
          .load(
            defaults.copy(
              transport = None,
              accessTeam = Some("https://example.cloudflareaccess.com"),
              accessAudience = Some("aud"),
              accessOwner = Some("owner@example.com"),
            )
          )
          .either
        enabled <- ProcessConfig
          .load(
            defaults.copy(
              transport = None,
              journalLimit = 128,
              accessTeam = Some("example.cloudflareaccess.com"),
              accessAudience = Some("aud"),
              accessOwner = Some("owner@example.com"),
            )
          )
          .either
        spaced <- ProcessConfig
          .load(
            defaults.copy(
              transport = None,
              accessTeam = Some("example.cloudflareaccess.com"),
              accessAudience = Some("two words"),
              accessOwner = Some("owner@example.com"),
            )
          )
          .either
        mailbox <- ProcessConfig
          .load(
            defaults.copy(
              transport = None,
              accessTeam = Some("example.cloudflareaccess.com"),
              accessAudience = Some("aud"),
              accessOwner = Some("not-an-email"),
            )
          )
          .either
        samePort <- ProcessConfig
          .load(
            defaults.copy(
              transport = None,
              accessTeam = Some("example.cloudflareaccess.com"),
              accessAudience = Some("aud"),
              accessOwner = Some("owner@example.com"),
              accessPort = Some(8080),
            )
          )
          .either
      yield assertTrue(
        open.map(_.journal.limit) == Right(4096),
        open.map(_.access) == Right(None),
        zero == Left(
          ProcessError.Journal(
            terret.transcript.JournalBoundError.NonPositive(0)
          )
        ),
        half == Left(ProcessError.Access(AccessConfigError.Incomplete)),
      ) &&
        assertTrue(
          pair == Left(ProcessError.Access(AccessConfigError.Incomplete)),
          bad == Left(ProcessError.Access(AccessConfigError.Team)),
          spaced == Left(ProcessError.Access(AccessConfigError.Audience)),
          mailbox == Left(ProcessError.Access(AccessConfigError.Owner)),
        ) &&
        assertTrue(
          enabled.map(_.journal.limit) == Right(128),
          enabled.map(_.access.map(_.team.value)) == Right(
            Some("example.cloudflareaccess.com")
          ),
          enabled.map(_.access.map(_.audience.value)) == Right(Some("aud")),
          enabled.map(_.access.map(_.owner.value)) == Right(
            Some("owner@example.com")
          ),
        ) &&
        assertTrue(
          enabled.map(_.access.map(_.port)) == Right(
            Some(AccessConfig.TunnelPort)
          ),
          samePort.left.exists(_.render.contains("8080")),
          !ProcessError
            .Journal(terret.transcript.JournalBoundError.NonPositive(-3))
            .render
            .contains("secret"),
          !ProcessError.Access(AccessConfigError.Owner).render.contains("@"),
        )
    },
    test("subscriptions sit beside the pid file") {
      assertTrue(
        Subscriptions.file == Subscriptions.beside(PidFile.defaultPath),
        Subscriptions.beside(Path.of("target", "state", "server.pid")) ==
          Path.of("target", "state", "subscriptions.json"),
        Subscriptions.beside(Path.of("server.pid")) == Path.of(
          ".terret",
          "subscriptions.json",
        ),
      )
    },
    test("the Warp file names the local HTTP endpoint") {
      val doc = WarpLocal.http(WarpLocal.url("0.0.0.0", 8080))
      assertTrue(
        WarpLocal.url("0.0.0.0", 8080) == "http://127.0.0.1:8080/mcp",
        WarpLocal.url("::1", 9) == "http://[::1]:9/mcp",
        endpoint(doc) == Some(Json.Str("http://127.0.0.1:8080/mcp")),
      )
    },
    test("HTTP serves the jobs on the bound port") {
      ZIO.scoped {
        for
          memory <- InMemory.make(Script.echo)
          dir    <- scratch("process-subscriptions")
          source <- keyFile(dir, "rw-------")
          config = ProcessConfig.local.copy(
            listen = Listen.Http("127.0.0.1", 0),
            subscriptions = dir.resolve("subscriptions.json"),
            key = Some(source),
          )
          server <- Process
            .bind(config, memory)
            .provideSome[Scope](ZLayer.succeed(ModelCatalog.empty))
          port   <- server.port
          status <- listed(port, HttpSecret)
        yield assertTrue(
          status == Right(
            Set(
              "open",
              "remove_worktree",
              "run",
              "status",
              "resume",
              "export",
              "cancel",
              "find",
              "call",
              "gh_pr_list",
              "gh_pr_view",
              "gh_pr_checks",
              "gh_issue_list",
              "gh_issue_view",
              "gh_run_view",
              "gh_pr_create",
              "gh_pr_comment",
              "gh_pr_merge",
              "gh_issue_create",
              "gh_issue_comment",
              "gh_push",
            )
          )
        )
      }
    },
    test(
      "GitHub configuration alone opens the configured watch listener without exposing watch on the local listener"
    ) {
      ZIO.scoped {
        for
          memory <- InMemory.make(Script.echo)
          dir    <- scratch("process-watch-auth")
          source <- keyFile(dir, "rw-------")
          tunnel <- freePort
          raw    <- ZIO
            .config(ProcessConfig.raw)
            .withConfigProvider(
              ConfigProvider.fromMap(
                Map(
                  "terret.port"                    -> "0",
                  "terret.watch.port"              -> tunnel.toString,
                  "terret.watch.origin"            -> s"http://127.0.0.1:$tunnel",
                  "terret.githubAuth.clientId"     -> "client",
                  "terret.githubAuth.clientSecret" -> "secret",
                  "terret.githubAuth.owner"        -> "owner",
                )
              )
            )
          config <- ProcessConfig.load(raw)
          live = config.copy(subscriptions = dir.resolve("subscriptions.json"), key = Some(source))
          server   <- Process.bind(live, memory).provideSome[Scope](ZLayer.succeed(ModelCatalog.empty))
          port     <- server.port
          local    <- exchange(port, "GET", "/watch/login", None)
          login    <- exchange(tunnel, "GET", "/watch/login", None)
          style    <- exchange(tunnel, "GET", "/watch.css", None)
          mcp      <- exchange(tunnel, "POST", "/mcp", Some("{}"), "Content-Type" -> "application/json")
          disabled <- ProcessConfig.load(raw.copy(watchAuth = WatchAuthSettings.Raw(port = Some(tunnel))))
          native   <- ProcessConfig.load(raw.copy(watchAuth = raw.watchAuth.copy(native = true))).either
        yield assertTrue(
          config.access.isEmpty,
          config.watchAuth.listener(config.access).contains(tunnel),
          disabled.watchAuth.listener(disabled.access).isEmpty,
          native == Left(ProcessError.WatchAuth(WatchAuthError.NativePolicy)),
        ) && assertTrue(
          local.status == 404,
          login.status == 200,
          login.body.contains("Sign in with GitHub"),
          style.status == 200,
        ) && assertTrue(
          mcp.status == 401
        )
      }
    },
    test(
      "the local listener stays open and the tunnel listener requires a JWT"
    ) {
      ZIO.scoped {
        for
          memory <- InMemory.make(Script.echo)
          dir    <- scratch("process-subscriptions")
          source <- keyFile(dir, "rw-------")
          tunnel <- freePort
          access <- ZIO.fromEither(tunnelAccess(tunnel))
          config = ProcessConfig.local.copy(
            listen = Listen.Http("127.0.0.1", 0),
            subscriptions = dir.resolve("subscriptions.json"),
            access = Some(access),
            key = Some(source),
          )
          server <- Process
            .bind(config, memory)
            .provideSome[Scope](ZLayer.succeed(ModelCatalog.empty))
          local   <- server.port
          open    <- sessions(local)
          denied  <- sessions(tunnel)
          bareMcp <- exchange(
            tunnel,
            "POST",
            "/mcp",
            Some("{}"),
            "Content-Type" -> "application/json",
            "Accept"       -> "application/json",
          )
          localWatch <- exchange(
            local,
            "GET",
            "/watch",
            None,
            "CF-Connecting-IP" -> "203.0.113.4",
          )
          tunnelWatch <- exchange(
            tunnel,
            "GET",
            "/watch",
            None,
            "CF-Connecting-IP" -> "203.0.113.4",
          )
          mcp <- listed(tunnel, HttpSecret)
        yield assertTrue(
          open.status == 200,
          open.body.contains("["),
          open.headers.get("X-Content-Type-Options").contains("nosniff"),
          open.headers.get("X-Frame-Options").contains("DENY"),
        ) && assertTrue(
          open.headers.get("Referrer-Policy").contains("strict-origin"),
          open.headers.get("Strict-Transport-Security").isEmpty,
          open.headers.get("Access-Control-Allow-Origin").isEmpty,
          denied.status == 401,
        ) && assertTrue(
          denied.body.contains("access denied"),
          denied.headers
            .get("Strict-Transport-Security")
            .exists(_.contains("max-age=31536000")),
          localWatch.status == 404,
          localWatch.headers.get("Strict-Transport-Security").isEmpty,
        ) && assertTrue(
          localWatch.headers.get("X-Content-Type-Options").contains("nosniff"),
          tunnelWatch.status == 401,
          tunnelWatch.body.contains("access denied"),
          tunnelWatch.headers.get("X-Content-Type-Options").contains("nosniff"),
        ) && assertTrue(
          tunnelWatch.headers.get("X-Frame-Options").contains("DENY"),
          tunnelWatch.headers.get("Referrer-Policy").contains("strict-origin"),
          tunnelWatch.headers
            .get("Content-Security-Policy")
            .exists(_.contains("frame-ancestors 'none'")),
          tunnelWatch.headers
            .get("Strict-Transport-Security")
            .exists(_.contains("max-age=31536000")),
        ) && assertTrue(
          tunnelWatch.headers.get("Access-Control-Allow-Origin").isEmpty,
          bareMcp.status == 401,
          bareMcp.body.contains("access denied"),
          !bareMcp.body.contains(HttpSecret),
        ) && assertTrue(
          mcp == Right(
            Set(
              "open",
              "remove_worktree",
              "run",
              "status",
              "resume",
              "export",
              "cancel",
              "find",
              "call",
              "gh_pr_list",
              "gh_pr_view",
              "gh_pr_checks",
              "gh_issue_list",
              "gh_issue_view",
              "gh_run_view",
              "gh_pr_create",
              "gh_pr_comment",
              "gh_pr_merge",
              "gh_issue_create",
              "gh_issue_comment",
              "gh_push",
            )
          )
        )
      }
    },
    test("HTTP job mutations require passkeys and reject cross-site requests while MCP open defaults to no approval") {
      ZIO.scoped {
        for
          memory <- InMemory.make(Script.echo)
          dir    <- scratch("process-subscriptions")
          source <- keyFile(dir, "rw-------")
          space  <- ZIO.attemptBlocking(Files.createDirectory(dir.resolve("workspace")))
          root   <- ZIO.fromEither(Workspace.from(space.toString))
          config = ProcessConfig.local.copy(
            listen = Listen.Http("127.0.0.1", 0),
            root = Some(root),
            subscriptions = dir.resolve("subscriptions.json"),
            key = Some(source),
          )
          server <- Process
            .bind(config, memory)
            .provideSome[Scope](ZLayer.succeed(ModelCatalog.empty))
          port <- server.port
          openArgs = Json.Obj("workspace" -> Json.Str(root.path.toString), "allow" -> Json.Arr())
          opened <- exchange(
            port,
            "POST",
            "/sessions",
            Some(openArgs.toJson),
            "Content-Type" -> "application/json",
            "Accept"       -> "application/json",
          )
          run = RunJob("unapproved", "go").toJson
          refused <- exchange(
            port,
            "POST",
            "/sessions/run",
            Some(run),
            "Content-Type"   -> "application/json",
            "Origin"         -> "https://evil.example",
            "Sec-Fetch-Site" -> "cross-site",
          )
          unapproved <- exchange(
            port,
            "POST",
            "/sessions/run",
            Some(run),
            "Content-Type" -> "application/json",
            "Accept"       -> "application/json",
          )
          sessions <- exchange(port, "GET", "/sessions", None, "Accept" -> "application/json")
          mcp      <- callTool(port, ToolName("open"), openArgs, Some(HttpSecret))
        yield assertTrue(
          opened.status == 403,
          opened.body.contains("approval_required"),
          refused.status == 403,
          refused.body.contains("access denied"),
        ) && assertTrue(
          unapproved.status == 403,
          unapproved.body.contains("approval_required"),
          sessions.body == "[]",
          mcp.status == 200,
        ) && assertTrue(
          toolResult(mcp).exists { result =>
            !result.get("isError").contains(Json.Bool(true)) &&
            result.get("structuredContent").exists(_.as[Opened].isRight)
          }
        )
      }
    },
    test("HTTP refuses to bind when no key is configured") {
      ZIO.scoped {
        for
          memory <- InMemory.make(Script.echo)
          dir    <- scratch("process-subscriptions")
          config = ProcessConfig.local.copy(
            listen = Listen.Http("127.0.0.1", 0),
            subscriptions = dir.resolve("subscriptions.json"),
          )
          failed <- Process
            .bind(config, memory)
            .provideSome[Scope](ZLayer.succeed(ModelCatalog.empty))
            .exit
        yield assertTrue(
          failed == Exit.fail(ProcessError.KeyMissing),
          ProcessError.KeyMissing.render.contains("terret.key.file"),
          !ProcessError.KeyMissing.render.contains("TERRET_EVENTS_KEY"),
          !ProcessError.KeyMissing.render.contains(HttpSecret),
        )
      }
    },
    test("a world-readable key file refuses HTTP startup") {
      ZIO.scoped {
        for
          memory <- InMemory.make(Script.echo)
          dir    <- scratch("process-subscriptions")
          source <- keyFile(dir, "rw-r--r--")
          config = ProcessConfig.local.copy(
            listen = Listen.Http("127.0.0.1", 0),
            subscriptions = dir.resolve("subscriptions.json"),
            key = Some(source),
          )
          failed <- Process
            .bind(config, memory)
            .provideSome[Scope](ZLayer.succeed(ModelCatalog.empty))
            .exit
        yield assertTrue(
          failed == Exit.fail(ProcessError.Key(KeyError.Exposed)),
          ProcessError
            .Key(KeyError.Exposed)
            .render == "key file must be mode 600",
          !ProcessError.Key(KeyError.Exposed).render.contains(HttpSecret),
        )
      }
    },
    test("HTTP remove_worktree requires the MCP key and opted-in passkey approval, with no direct removal route") {
      ZIO.scoped {
        for
          memory <- InMemory.make(Script.echo)
          dir    <- scratch("process-subscriptions")
          source <- keyFile(dir, "rw-------")
          config = ProcessConfig.local.copy(
            listen = Listen.Http("127.0.0.1", 0),
            subscriptions = dir.resolve("subscriptions.json"),
            key = Some(source),
            passkey = PasskeySettings.closed.copy(
              mcpStepUp = McpStepUpSettings(policy = terret.mcp.McpStepUpPolicy(enabled = true))
            ),
          )
          server <- Process.bind(config, memory).provideSome[Scope](ZLayer.succeed(ModelCatalog.empty))
          port   <- server.port
          tool = ToolName("remove_worktree")
          args = Json.Obj(
            "repository" -> Json.Str("/work/repo"),
            "workspace"  -> Json.Str("/checkouts/repo/feature"),
            "force"      -> Json.Bool(true),
          )
          missing <- callTool(port, tool, args, None)
          wrong   <- callTool(port, tool, args, Some(WrongSecret))
          granted <- callTool(port, tool, args, Some(HttpSecret))
          absent  <- exchange(
            port,
            "POST",
            "/worktrees/remove",
            Some(args.toJson),
            "Content-Type" -> "application/json",
          )
        yield assertTrue(
          missing.status == 401,
          wrong.status == 401,
          granted.status == 200,
          toolResult(granted).exists { result =>
            result.get("isError").contains(Json.Bool(true)) && result.get("structuredContent").exists {
              case content: Json.Obj => content.get("error").contains(Json.Str(StepUp.ApprovalRequired))
              case _                 => false
            }
          },
        ) && assertTrue(
          absent.status == 404
        )
      }
    },
    test(
      "HTTP mcp requires the configured key and a cross-site post stays forbidden"
    ) {
      ZIO.scoped {
        for
          memory <- InMemory.make(Script.echo)
          dir    <- scratch("process-subscriptions")
          source <- keyFile(dir, "rw-------")
          config = ProcessConfig.local.copy(
            listen = Listen.Http("127.0.0.1", 0),
            subscriptions = dir.resolve("subscriptions.json"),
            key = Some(source),
          )
          server <- Process
            .bind(config, memory)
            .provideSome[Scope](ZLayer.succeed(ModelCatalog.empty))
          port    <- server.port
          missing <- mcpPost(port, None)
          wrong   <- mcpPost(port, Some(WrongSecret))
          opened  <- exchange(
            port,
            "GET",
            "/mcp",
            None,
            EventsKey.Header -> HttpSecret,
          )
          closed  <- exchange(port, "GET", "/mcp", None)
          removed <- exchange(
            port,
            "DELETE",
            "/mcp",
            None,
            "Content-Type"   -> "application/json",
            EventsKey.Header -> HttpSecret,
          )
          kept <- exchange(
            port,
            "DELETE",
            "/mcp",
            None,
            "Content-Type" -> "application/json",
          )
          tools   <- listed(port, HttpSecret)
          crossed <- exchange(
            port,
            "POST",
            "/mcp",
            Some("{}"),
            "Content-Type"   -> "application/json",
            "Accept"         -> "application/json",
            EventsKey.Header -> HttpSecret,
            "Origin"         -> "https://evil.example",
            "Sec-Fetch-Site" -> "cross-site",
          )
        yield assertTrue(
          missing.status == 401,
          wrong.status == 401,
          missing.body == wrong.body,
          missing.body.contains("access denied"),
        ) && assertTrue(
          !missing.body.contains(HttpSecret),
          !missing.body.contains(WrongSecret),
          !wrong.body.contains(HttpSecret),
          closed.status == 401,
        ) && assertTrue(
          opened.status == 400,
          !opened.body.contains(HttpSecret),
          kept.status == 401,
          removed.status == 200,
        ) && assertTrue(
          !removed.body.contains(HttpSecret),
          tools.isRight,
          crossed.status == 403,
          crossed.body.contains("access denied"),
        ) && assertTrue(
          !crossed.body.contains(HttpSecret)
        )
      }
    },
  ) @@ TestAspect.timeout(20.seconds) @@ TestAspect.withLiveClock

  private def endpoint(doc: Json): Option[Json] =
    doc match
      case root: Json.Obj =>
        root.get("mcpServers") match
          case Some(servers: Json.Obj) =>
            servers.get("terret") match
              case Some(entry: Json.Obj) => entry.get("url")
              case _                     => None
          case _ => None
      case _ => None

  private val defaults: ProcessConfig.Raw = ProcessConfig.Raw(
    listen = "http",
    host = WarpLocal.Host,
    port = WarpLocal.Port,
    policy = "Closed",
    allow = "",
    root = None,
    version = "dev",
    harness = "grok",
    command = Some("grok"),
    profile = None,
    transport = Some("Cli"),
    approval = Some("Ask"),
    bindHost = None,
    bindPort = None,
    bindSecret = None,
  )

  private def tunnelAccess(port: Int): Either[ProcessError, AccessConfig] =
    for
      team <- TeamHost
        .from("example.cloudflareaccess.com")
        .left
        .map(ProcessError.Access(_))
      tag   <- Audience.from("aud").left.map(ProcessError.Access(_))
      owner <- OwnerEmail
        .from("owner@example.com")
        .left
        .map(ProcessError.Access(_))
    yield AccessConfig(team, tag, owner, port)

  private def freePort: ZIO[Any, Throwable, Int] =
    ZIO.attempt {
      val socket = new java.net.ServerSocket(0)
      val port   = socket.getLocalPort
      socket.close()
      port
    }

  private final case class HttpText(
      status: Int,
      body: String,
      headers: Map[String, String],
  )

  private def sessions(port: Int): ZIO[Any, Throwable, HttpText] =
    exchange(
      port,
      "GET",
      "/sessions",
      None,
      "Accept"           -> "application/json",
      "CF-Connecting-IP" -> "203.0.113.4",
    )

  private def exchange(
      port: Int,
      method: String,
      path: String,
      body: Option[String],
      headers: (String, String)*
  ): ZIO[Any, Throwable, HttpText] =
    ZIO.scoped {
      ZIO
        .acquireRelease(ZIO.attempt(HttpClient.newHttpClient()))(client => ZIO.attempt(client.close()).ignore)
        .flatMap { client =>
          ZIO.attemptBlocking {
            val builder =
              HttpRequest.newBuilder(URI.create(s"http://127.0.0.1:$port$path"))
            headers.foreach((name, value) => builder.header(name, value))
            val publisher = body match
              case Some(text) => HttpRequest.BodyPublishers.ofString(text)
              case None       => HttpRequest.BodyPublishers.noBody()
            method match
              case "GET"  => builder.GET()
              case "POST" => builder.POST(publisher)
              case other  => builder.method(other, publisher)
            val response =
              client.send(builder.build(), HttpResponse.BodyHandlers.ofString())
            val kept = List(
              "X-Content-Type-Options",
              "X-Frame-Options",
              "Referrer-Policy",
              "Content-Security-Policy",
              "Strict-Transport-Security",
              "Access-Control-Allow-Origin",
            ).flatMap(name => response.headers().firstValue(name).toScala.map(name -> _)).toMap
            HttpText(
              response.statusCode(),
              Option(response.body()).getOrElse(""),
              kept,
            )
          }
        }
    }

  private val HttpSecret  = "terret-http-key"
  private val WrongSecret = "terret-http-kez"

  private def scratch(prefix: String): ZIO[Scope, Throwable, Path] =
    ZIO.acquireRelease(
      ZIO.attemptBlocking {
        Files.createTempDirectory(WritableTmp.directory(), prefix).toAbsolutePath.normalize
      }
    )(root => ZIO.attemptBlocking(deleteTree(root)).ignore)

  private def keyFile(dir: Path, mode: String): ZIO[Any, Throwable, KeySource] =
    ZIO.attempt {
      val path = dir.resolve("key.env")
      Files.writeString(path, s"TERRET_KEY=$HttpSecret\n")
      Files.setPosixFilePermissions(path, PosixFilePermissions.fromString(mode))
      KeySource.File(path)
    }

  private def mcpPost(
      port: Int,
      key: Option[String],
  ): ZIO[Any, Throwable, HttpText] =
    val headers = List(
      "Content-Type" -> "application/json",
      "Accept"       -> "application/json",
    ) ++ key.map(EventsKey.Header -> _)
    exchange(port, "POST", "/mcp", Some("{}"), headers*)

  private val toolRequestId = RequestId.Num(1)

  private def callTool(port: Int, tool: ToolName, args: Json.Obj, key: Option[String]): ZIO[Any, Throwable, HttpText] =
    val headers = List(
      "Content-Type"      -> "application/json",
      "Accept"            -> "application/json",
      Http.ProtocolHeader -> ProtocolVersion.Current.value,
      Http.MethodHeader   -> Methods.CallTool,
      Http.NameHeader     -> tool.value,
    ) ++ key.map(EventsKey.Header -> _)
    val call = Message.stateless(toolRequestId, ClientRequest.CallTool(tool, args))
    exchange(port, "POST", "/mcp", Some(call.json.toJson), headers*)

  private def toolResult(reply: HttpText): Option[Json.Obj] =
    reply.body.fromJson[Json].toOption.flatMap(json => Message.decode(json).toOption).collect {
      case Message.Result(`toolRequestId`, result) => result
    }

  private def listed(
      port: Int,
      key: String,
  ): ZIO[Any, Throwable, Either[String, Set[String]]] =
    ZIO.scoped:
      ZIO
        .acquireRelease(ZIO.attempt(HttpClient.newHttpClient()))(client => ZIO.attempt(client.close()).ignore)
        .flatMap: client =>
          ZIO.attemptBlocking:
            val tool =
              Message.stateless(RequestId.Num(1), ClientRequest.ListTools(None))
            val request = HttpRequest
              .newBuilder(URI.create(s"http://127.0.0.1:$port/mcp"))
              .header("Content-Type", "application/json")
              .header("Accept", "application/json")
              .header(EventsKey.Header, key)
              .header(Http.ProtocolHeader, ProtocolVersion.Current.value)
              .header(Http.MethodHeader, Methods.ListTools)
              .POST(HttpRequest.BodyPublishers.ofString(tool.json.toJson))
              .build()
            val response =
              client.send(request, HttpResponse.BodyHandlers.ofString())
            val body = Option(response.body()).getOrElse("")
            if response.statusCode() != 200 then Left(body)
            else names(body)

  private def names(body: String): Either[String, Set[String]] =
    for
      json    <- body.fromJson[Json]
      message <- Message.decode(json).left.map(_.json.toJson)
      result  <- message match
        case Message.Result(_, result) => Right(result)
        case other                     => Left(other.json.toJson)
      tools <- result.get("tools") match
        case Some(Json.Arr(values)) => Right(values)
        case _                      => Left("missing tools")
    yield tools.flatMap {
      case obj: Json.Obj =>
        obj.get("name") match
          case Some(Json.Str(name)) => Set(name)
          case _                    => Set.empty
      case _ => Set.empty
    }.toSet

  private def deleteTree(root: Path): Unit =
    if Files.exists(root) then
      val walked = Files.walk(root)
      try
        val paths = walked.iterator.asScala.toVector
          .sortBy(_.getNameCount)(using Ordering[Int].reverse)
        paths.foreach(Files.deleteIfExists(_))
      finally walked.close()
end ProcessSpec
