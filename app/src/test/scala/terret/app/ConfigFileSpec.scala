package terret.app

import terret.config.CommandBudgetError
import terret.git.{WorktreeRoot, WorktreeRootError}
import terret.mcp.EventPolicyError
import terret.grok.{AcpAuthStrategy, McpGrant, McpPolicy}
import terret.proc.WritableTmp
import terret.permission.{Ceiling, Permission, PermissionPolicy}
import zio.json.*
import zio.test.*
import zio.{Chunk, Config, Duration, Exit, ZIO, durationInt}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

object ConfigFileSpec extends ZIOSpecDefault:
  private val clamp = PermissionPolicy.Clamp(
    Ceiling(
      Set(
        Permission.ReadWorkspace,
        Permission.WriteWorkspace,
        Permission.RunCommands,
        Permission.Network,
      )
    )
  )

  private def fileOnly(root: Path): String =
    s"""terret {
      |  port = 9
      |  policy = Clamp
      |  allow = "ReadWorkspace,WriteWorkspace,RunCommands,Network"
      |  writeRoots = ${root.toString.toJson}
      |  mcp = histos
      |}
      |""".stripMargin

  def spec =
    WritableTmp.install()
    suite("config file")(
      test("a file supplies settings, and a write root is readable") {
        withHome { home =>
          val root = home.resolve("write root \"quoted\"")
          for
            path   <- write(home, "file.conf", fileOnly(root))
            loaded <- ConfigFile.loadFrom(Some(path.toString), None, home)
          yield assertTrue(
            portOf(loaded.process.listen) == Some(9),
            loaded.process.policy == clamp,
            loaded.process.writeRoots.map(_.path) == Chunk(root),
            loaded.process.readRoots.map(_.path) == Chunk(root),
          ) && assertTrue(
            loaded.process.mcp == McpPolicy(Chunk(McpGrant("histos", None))),
            loaded.process.key.isEmpty,
          )
        }
      },
      test("a configured root failure propagates with its setting and path") {
        withHome { home =>
          for
            cycle  <- ZIO.attempt(Files.createSymbolicLink(home.resolve("cycle"), Path.of("cycle"))).orDie
            path   <- write(home, "root.conf", s"terret { writeRoots = ${cycle.toString.toJson} }\n")
            result <- ConfigFile.loadFrom(Some(path.toString), None, home).either
          yield assertTrue(
            result.left.exists {
              case AppFailure.Process(error) =>
                error.render.contains("terret.writeRoots") && error.render.contains(cycle.toString)
              case _ => false
            }
          )
        }
      },
      test("an environment variable overrides the file") {
        withHome { home =>
          for
            path   <- write(home, "file.conf", "terret { policy = Closed }\n")
            _      <- TestSystem.putEnv("TERRET_POLICY", "Inherit")
            loaded <- ConfigFile.loadFrom(Some(path.toString), None, home)
          yield assertTrue(loaded.process.policy == PermissionPolicy.Inherit)
        }
      },
      test("TERRET_WORKTREEROOT overrides terret.worktreeRoot") {
        withHome { home =>
          val fileRoot = home.resolve("file-worktrees")
          val envRoot  = home.resolve("env-worktrees")
          for
            path <- write(home, "file.conf", s"terret { worktreeRoot = ${fileRoot.toString.toJson} }\n")
            file <- ConfigFile.loadFrom(Some(path.toString), None, home)
            _    <- TestSystem.putEnv("TERRET_WORKTREEROOT", envRoot.toString)
            env  <- ConfigFile.loadFrom(Some(path.toString), None, home)
          yield assertTrue(file.process.worktreeRoot.path == fileRoot, env.process.worktreeRoot.path == envRoot)
        }
      },
      test("TERRET_GROK_IDLE_TIMEOUT overrides terret.grok.idleTimeout in the harness config") {
        withHome { home =>
          for
            path <- write(home, "idle.conf", "terret.grok.idleTimeout = 30 seconds\n")
            file <- ConfigFile.loadFrom(Some(path.toString), None, home)
            _    <- TestSystem.putEnv("TERRET_GROK_IDLE_TIMEOUT", "2 minutes")
            env  <- ConfigFile.loadFrom(Some(path.toString), None, home)
          yield assertTrue(idleTimeoutOf(file).contains(30.seconds), idleTimeoutOf(env).contains(2.minutes))
        }
      },
      test("an invalid Grok idle timeout override fails without exposing the value or falling back to the file") {
        withHome { home =>
          val invalid = List("private-duration-value", "", "Inf", "99999999999 days")
          for
            path    <- write(home, "idle.conf", "terret.grok.idleTimeout = 30 seconds\n")
            results <- ZIO.foreach(invalid) { value =>
              TestSystem.putEnv("TERRET_GROK_IDLE_TIMEOUT", value) *>
                ConfigFile.loadFrom(Some(path.toString), None, home).either
            }
          yield assertTrue(results.forall(_.left.exists {
            case AppFailure.Process(ProcessError.Config(Config.Error.InvalidData(path, detail))) =>
              path == Chunk("terret", "grok", "idleTimeout") && detail == "expected a positive finite duration"
            case _ => false
          }))
        }
      },
      test("a malformed Grok idle timeout in the file fails startup even with a valid override") {
        withHome { home =>
          val invalid = List("[\"private\"]", "{ private = true }", "null", "\"private-duration-value\"")
          for
            _       <- TestSystem.putEnv("TERRET_GROK_IDLE_TIMEOUT", "2 minutes")
            results <- ZIO.foreach(invalid) { value =>
              for
                path <- write(home, "idle.conf", s"terret.grok.idleTimeout = $value\n")
                load <- ConfigFile.loadFrom(Some(path.toString), None, home).exit
              yield fileError(load).contains(
                ConfigFileError.Malformed(path, "terret.grok.idleTimeout", "expected a positive finite duration")
              )
            }
          yield assertTrue(results.forall(identity))
        }
      },
      test("Grok ACP auth defaults to automatic and TERRET_GROK_AUTH overrides the file") {
        withHome { home =>
          for
            bare <- ConfigFile.loadFrom(None, None, home)
            path <- write(home, "auth.conf", "terret.grok.auth = cached_token\n")
            file <- ConfigFile.loadFrom(Some(path.toString), None, home)
            _    <- TestSystem.putEnv("TERRET_GROK_AUTH", "vendor.custom-auth")
            env  <- ConfigFile.loadFrom(Some(path.toString), None, home)
          yield assertTrue(
            authOf(bare).contains(AcpAuthStrategy.Automatic),
            authOf(file).exists(AcpAuthStrategy.from("cached_token").contains),
            authOf(env).exists(AcpAuthStrategy.from("vendor.custom-auth").contains),
          )
        }
      },
      test("an invalid TERRET_GROK_AUTH fails before a valid file can take effect") {
        withHome { home =>
          val invalid = List("" -> AcpAuthStrategy.Error.InvalidId, "grok.com" -> AcpAuthStrategy.Error.BrowserLogin)
          for
            path    <- write(home, "auth.conf", "terret.grok.auth = cached_token\n")
            results <- ZIO.foreach(invalid) { (value, error) =>
              TestSystem.putEnv("TERRET_GROK_AUTH", value) *>
                ConfigFile.loadFrom(Some(path.toString), None, home).either.map { load =>
                  load.left.exists {
                    case AppFailure.Process(ProcessError.Config(Config.Error.InvalidData(path, detail))) =>
                      path == Chunk("terret", "grok", "auth") && detail == error.message
                    case _ => false
                  }
                }
            }
          yield assertTrue(results.forall(identity))
        }
      },
      test("Grok auth rejects malformed file settings even with a valid environment override") {
        withHome { home =>
          val badAuth = List("null", "[cached_token]", "{ id = cached_token }", "false", "42").map { value =>
            ("terret.grok.auth", value, "expected a string auth method id")
          }
          val badSection = List("null", "[]", "false", "42", "grok").map { value =>
            ("terret.grok", value, "expected a settings object")
          }
          val badId = ("terret.grok.auth", "grok.com", AcpAuthStrategy.Error.BrowserLogin.message)
          for
            _       <- TestSystem.putEnv("TERRET_GROK_AUTH", "cached_token")
            results <- ZIO.foreach(badAuth ++ badSection :+ badId) { (key, value, detail) =>
              for
                path <- write(home, "auth.conf", s"$key = $value\n")
                load <- ConfigFile.loadFrom(Some(path.toString), None, home).exit
              yield fileError(load).contains(ConfigFileError.Malformed(path, key, detail))
            }
          yield assertTrue(results.forall(identity))
        }
      },
      test("a reserved path separator in a HOCON key cannot bypass setting shape validation") {
        withHome { home =>
          val separator = "\\" + "uFEFF"
          for
            path <- write(home, "settings.conf", s"""terret { "grok${separator}auth" = false }""")
            load <- ConfigFile.loadFrom(Some(path.toString), None, home).exit
          yield assertTrue(
            fileError(load).contains(ConfigFileError.Malformed(path, "terret", "settings keys must not contain U+FEFF"))
          )
        }
      },
      test("TERRET_PASSKEY_MCP_STEP_UP overrides terret.passkey.mcpStepUp") {
        withHome { home =>
          for
            path <- write(home, "step-up.conf", "terret.passkey.mcpStepUp = true\n")
            file <- ConfigFile.loadFrom(Some(path.toString), None, home)
            _    <- TestSystem.putEnv("TERRET_PASSKEY_MCP_STEP_UP", "false")
            off  <- ConfigFile.loadFrom(Some(path.toString), None, home)
            _    <- TestSystem.putEnv("TERRET_PASSKEY_MCP_STEP_UP", "true")
            on   <- ConfigFile.loadFrom(None, None, home)
          yield assertTrue(
            file.process.passkey.mcpStepUp.policy.enabled,
            !off.process.passkey.mcpStepUp.policy.enabled,
            on.process.passkey.mcpStepUp.policy.enabled,
          )
        }
      },
      test("the MCP approval timeout defaults to 120 seconds, honors overrides, and rejects out-of-range durations") {
        withHome { home =>
          for
            bare      <- ConfigFile.loadFrom(None, None, home)
            path      <- write(home, "approval.conf", "terret.passkey.approvalTimeout = 45 seconds\n")
            file      <- ConfigFile.loadFrom(Some(path.toString), None, home)
            _         <- TestSystem.putEnv("TERRET_PASSKEY_APPROVAL_TIMEOUT", "30 seconds")
            env       <- ConfigFile.loadFrom(Some(path.toString), None, home)
            _         <- TestSystem.putEnv("TERRET_PASSKEY_APPROVAL_TIMEOUT", "6 minutes")
            bad       <- ConfigFile.loadFrom(Some(path.toString), None, home).either
            malformed <- ZIO.foreach(List("invalid", "99999999999 days")) { value =>
              TestSystem.putEnv("TERRET_PASSKEY_APPROVAL_TIMEOUT", value) *>
                ConfigFile.loadFrom(Some(path.toString), None, home).either
            }
          yield assertTrue(
            bare.process.passkey.approvalTimeout.duration.toSeconds == 120,
            file.process.passkey.approvalTimeout.duration.toSeconds == 45,
            env.process.passkey.approvalTimeout.duration.toSeconds == 30,
            bad.left.exists {
              case AppFailure.Process(ProcessError.Passkey(PasskeyError.ApprovalTimeout(_))) => true
              case _                                                                         => false
            },
          ) && assertTrue(
            malformed.forall(_.left.exists {
              case AppFailure.Process(ProcessError.Config(Config.Error.InvalidData(path, detail))) =>
                path == Chunk("terret", "passkey", "approvalTimeout") && detail == "expected a duration value"
              case _ => false
            })
          )
        }
      },
      test("a malformed MCP step-up value is redacted in both file and environment diagnostics") {
        withHome { home =>
          val secret = "private-malformed-boolean"
          for
            invalid    <- write(home, "invalid.conf", s"terret.passkey.mcpStepUp = $secret\n")
            file       <- ConfigFile.loadFrom(Some(invalid.toString), None, home).exit
            syntax     <- write(home, "unresolved.conf", "terret.passkey.mcpStepUp = ${" + secret + "}\n")
            unresolved <- ConfigFile.loadFrom(Some(syntax.toString), None, home).exit
            path       <- write(home, "step-up.conf", "terret.passkey.mcpStepUp = true\n")
            _          <- TestSystem.putEnv("TERRET_PASSKEY_MCP_STEP_UP", secret)
            load       <- ConfigFile.loadFrom(Some(path.toString), None, home).either
          yield assertTrue(
            fileError(file).contains(
              ConfigFileError.Malformed(invalid, "terret.passkey.mcpStepUp", "expected a boolean value")
            ),
            fileError(unresolved).exists {
              case ConfigFileError.Syntax(_, detail) =>
                detail.contains("unresolved HOCON substitution") && !detail.contains(secret)
              case _ => false
            },
            load.left.exists {
              case AppFailure.Process(ProcessError.Config(error)) =>
                error.toString.contains("terret.passkey.mcpStepUp") && !error.toString.contains(secret)
              case _ => false
            },
          )
        }
      },
      test("an MCP step-up setting with an invalid shape fails startup") {
        withHome { home =>
          ZIO
            .foreach(
              List(
                "[true]",
                "null",
                "{ enabled = [] }",
                "{ approvedReadRoots = null }",
                "{ alwaysRequire = [null] }",
                "{ readOnlyCalls = [{ server = histos }] }",
              )
            ) { value =>
              for
                path <- write(home, "step-up.conf", s"terret.passkey.mcpStepUp = $value\n")
                load <- ConfigFile.loadFrom(Some(path.toString), None, home).exit
              yield fileError(load).exists {
                case ConfigFileError.Malformed(_, key, _) => key.startsWith("terret.passkey.mcpStepUp")
                case _                                    => false
              }
            }
            .map(results => assertTrue(results.forall(identity)))
        }
      },
      test("the structured MCP policy decodes typed action names, roots, and exact tool pairs") {
        withHome { home =>
          for
            project <- ZIO.attemptBlocking(Files.createDirectory(home.resolve("project"))).orDie
            path    <- write(
              home,
              "scoped.conf",
              s"""
              terret.root = "$project"
              terret.passkey.mcpStepUp {
                enabled = true
                autoAllowReads = true
                approvedReadRoots = ["$project"]
                readOnlyCalls = [{ server = "histos", tool = "version" }]
                alwaysRequire = ["gh_pr_view"]
                sessionGrantTtl = 45 seconds
                classifier = rules
                classifierTimeout = 2 seconds
              }
            """,
            )
            loaded <- ConfigFile.loadFrom(Some(path.toString), None, home)
            _      <- TestSystem.putEnv("TERRET_PASSKEY_MCP_STEP_UP", "false")
            off    <- ConfigFile.loadFrom(Some(path.toString), None, home)
            stepUp = loaded.process.passkey.mcpStepUp
          yield assertTrue(
            stepUp.policy.enabled,
            stepUp.policy.autoAllowReads,
            stepUp.policy.sessionGrantTtl.toSeconds == 45,
            stepUp.policy.alwaysRequire == Set(terret.mcp.McpStepUpAction.GhPrView),
          ) && assertTrue(
            stepUp.policy.readOnlyCalls.map(row => row.server.value -> row.tool.value) == Set("histos" -> "version"),
            stepUp.approvedReadRoots.map(_.path).toList == List(project),
            stepUp.classifier == McpStepUpSettings.Classifier.Rules,
            stepUp.classifierTimeout.toSeconds == 2,
          ) && assertTrue(
            !off.process.passkey.mcpStepUp.policy.enabled,
            off.process.passkey.mcpStepUp.policy.autoAllowReads,
          )
        }
      },
      test("step-up startup rejects broad and protected roots and symlink aliases to them") {
        withHome { home =>
          for
            desktop <- ZIO.attemptBlocking(Files.createDirectory(home.resolve("Desktop"))).orDie
            alias   <- ZIO.attemptBlocking(Files.createSymbolicLink(home.resolve("alias"), desktop)).orDie
            invalid = List(
              "/",
              home.toString,
              "/Users/another",
              desktop.toString,
              alias.toString,
              s"$home/Library/Mobile Documents",
              "/Volumes/network/project",
              s"$home/Library/Application Support/Google/Chrome/Default",
            )
            denied <- ZIO.foreach(invalid) { root =>
              for
                path <- write(home, "blocked.conf", s"terret.passkey.mcpStepUp.approvedReadRoots = [\"$root\"]")
                load <- ConfigFile.loadFrom(Some(path.toString), None, home).either
              yield load.left.exists {
                case AppFailure.Process(
                      ProcessError.ApprovedReadRoot(terret.mcp.ApprovedReadRoots.Error.BroadOrProtected(_))
                    ) =>
                  true
                case _ => false
              }
            }
            path <- write(
              home,
              "tools.conf",
              s"""
              terret.root = "$home"
              terret.passkey.mcpStepUp { enabled = true, autoAllowReads = true }
            """,
            )
            tools <- ConfigFile.loadFrom(Some(path.toString), None, home).either
          yield assertTrue(
            denied.forall(identity),
            tools.left.exists {
              case AppFailure.Process(ProcessError.ApprovedReadRoot(_)) => true
              case _                                                    => false
            },
          )
        }
      },
      test("invalid command and event duration literals fail in the file and in environment overrides") {
        withHome { home =>
          val settings =
            List("COMMAND_TIMEOUT", "COMMAND_STALL", "COMMAND_PROGRESS", "EVENTS_FLOOR", "EVENTS_DEFAULT", "EVENTS_CAP")
          ZIO
            .foreach(settings) { setting =>
              val key = s"terret.${setting.toLowerCase.replace('_', '.')}"
              ZIO
                .foreach(List("invalid duration", "99999999999 days")) { value =>
                  for
                    good <- write(home, "good.conf", s"$key = 2 minutes\n")
                    bad  <- write(home, "bad.conf", s"$key = $value\n")
                    file <- ConfigFile.loadFrom(Some(bad.toString), None, home).exit
                    _    <- TestSystem.putEnv(s"TERRET_$setting", value)
                    env  <- ConfigFile.loadFrom(Some(good.toString), None, home).either
                    _    <- TestSystem.clearEnv(s"TERRET_$setting")
                  yield assertTrue(
                    fileError(file).contains(ConfigFileError.Malformed(bad, key, "expected a duration value")),
                    env.left.exists {
                      case AppFailure.Process(ProcessError.Config(Config.Error.InvalidData(path, detail))) =>
                        path.mkString(".") == key && detail == "expected a duration value"
                      case _ => false
                    },
                  )
                }
                .map(_.reduce(_ && _))
            }
            .map(_.reduce(_ && _))
        }
      },
      test("command and event durations must fit the scheduler precision and range") {
        withHome { home =>
          val cases = List(
            ("command.timeout", "Inf", ProcessError.Command(CommandBudgetError.Oversized("command.timeout"))),
            (
              "command.timeout",
              "PT9223372036.854775807S",
              ProcessError.Command(CommandBudgetError.Oversized("command.timeout")),
            ),
            ("command.stall", "PT9223372037S", ProcessError.Command(CommandBudgetError.Oversized("command.stall"))),
            (
              "command.progress",
              "100 microseconds",
              ProcessError.Command(CommandBudgetError.SubMillisecond("command.progress")),
            ),
            ("events.cap", "PT9223372037S", ProcessError.Events(EventPolicyError.Duration("cap"))),
            ("events.cap", "PT9223372036854776S", ProcessError.Events(EventPolicyError.Duration("cap"))),
          )
          ZIO
            .foreach(cases) { (key, value, error) =>
              for
                path   <- write(home, "bound.conf", s"terret.$key = $value\n")
                result <- ConfigFile.loadFrom(Some(path.toString), None, home).either
              yield assertTrue(result == Left(AppFailure.Process(error)))
            }
            .map(_.reduce(_ && _))
        }
      },
      test("a malformed passkey section does not revert step-up to the default") {
        withHome { home =>
          ZIO
            .foreach(List("null", "false", "[]")) { value =>
              for
                path   <- write(home, "bad-section.conf", s"terret.passkey = $value\n")
                result <- ConfigFile.loadFrom(Some(path.toString), None, home).exit
              yield assertTrue(
                fileError(result)
                  .contains(ConfigFileError.Malformed(path, "terret.passkey", "expected a settings object"))
              )
            }
            .map(_.reduce(_ && _))
        }
      },
      test("only the Terret namespace is resolved, along with the values it references") {
        withHome { home =>
          val input = """|other.unused = ${unresolved.value}
                         |shared.port = 4012
                         |terret.port = ${shared.port}
                         |terret.version = "preview"
                         |terret.harness = dsh
                         |terret.command = "/usr/bin/true"
                         |""".stripMargin
          for
            path   <- write(home, "shared.conf", input)
            result <- ConfigFile.loadFrom(Some(path.toString), None, home)
          yield assertTrue(
            portOf(result.process.listen).contains(4012),
            result.process.version == "preview",
            result.process.harness match
              case ProcessHarness.Dsh(config) => config.command == "/usr/bin/true"
              case ProcessHarness.Grok(_)     => false,
          )
        }
      },
      test("session GitHub listens on its own loopback port") {
        withHome { home =>
          val input =
            """terret.port = 8080
              |terret.sessionGh.port = 8091
              |""".stripMargin
          for
            path   <- write(home, "session-gh.conf", input)
            result <- ConfigFile.loadFrom(Some(path.toString), None, home)
            _      <- TestSystem.putEnv("TERRET_SESSIONGH_PORT", "8092")
            bumped <- ConfigFile.loadFrom(Some(path.toString), None, home)
            _      <- TestSystem.clearEnv("TERRET_SESSIONGH_PORT")
          yield assertTrue(
            result.process.sessionGh.map(_.port).contains(8091),
            result.process.sessionGhUrl.contains("http://127.0.0.1:8091/mcp"),
            result.process.closedPorts == Chunk(8080, 8091),
            bumped.process.sessionGh.map(_.port).contains(8092),
            bumped.process.closedPorts == Chunk(8080, 8092),
          )
        }
      },
      test("session GitHub port cannot reuse the main listen port") {
        withHome { home =>
          val input =
            """terret.port = 8080
              |terret.sessionGh.port = 8080
              |""".stripMargin
          for
            path   <- write(home, "session-gh-same.conf", input)
            result <- ConfigFile.loadFrom(Some(path.toString), None, home).either
          yield assertTrue(
            result.left.exists {
              case AppFailure.Process(ProcessError.SessionGh(error)) =>
                error.message.contains("8080") && error.message.contains("own port")
              case _ => false
            }
          )
        }
      },
      test("passkey config accepts only valid relying-party domains and exact compatible browser origins") {
        withHome { home =>
          val invalid = List(
            "rpId"    -> "https://terret.earlyeffect.rocks",
            "rpId"    -> "terret.earlyeffect.rocks:443",
            "rpId"    -> "-terret.earlyeffect.rocks",
            "rpId"    -> "terret..earlyeffect.rocks",
            "rpId"    -> "127.0.0.1",
            "origins" -> "https://terret.earlyeffect.rocks/",
            "origins" -> "https://terret.earlyeffect.rocks:443",
            "origins" -> "https://terret.earlyeffect.rocks?x=1",
            "origins" -> "https://user@terret.earlyeffect.rocks",
            "origins" -> "http://terret.earlyeffect.rocks",
            "origins" -> "https://terret.earlyeffect.rocks,",
          )
          for
            bad <- ZIO.foreach(invalid) { (key, literal) =>
              for
                path   <- write(home, "bad-passkey.conf", s"terret.passkey.$key = ${literal.toJson}\n")
                result <- ConfigFile.loadFrom(Some(path.toString), None, home).exit
              yield fileError(result).exists {
                case ConfigFileError.Malformed(_, field, detail) =>
                  field == s"terret.passkey.$key" && !detail.contains(literal)
                case _ => false
              }
            }
            path <- write(
              home,
              "origins.conf",
              "terret.passkey.origins = \"https://terret.earlyeffect.rocks, https://nightly.earlyeffect.rocks:8443\"\n",
            )
            _         <- TestSystem.putEnv("TERRET_PASSKEY_RPID", "earlyeffect.rocks")
            valid     <- ConfigFile.loadFrom(Some(path.toString), None, home)
            _         <- TestSystem.putEnv("TERRET_PASSKEY_ORIGINS", "https://notearlyeffect.rocks")
            mismatch  <- ConfigFile.loadFrom(Some(path.toString), None, home).either
            _         <- TestSystem.putEnv("TERRET_PASSKEY_ORIGINS", "https://terret.earlyeffect.rocks/path")
            malformed <- ConfigFile.loadFrom(Some(path.toString), None, home).either
          yield assertTrue(
            bad.forall(identity),
            valid.process.passkey.rpId == "earlyeffect.rocks",
            valid.process.passkey.origins == Set(
              "https://terret.earlyeffect.rocks",
              "https://nightly.earlyeffect.rocks:8443",
            ),
            List(mismatch, malformed).forall(_.left.exists {
              case AppFailure.Process(ProcessError.Config(Config.Error.InvalidData(path, _))) =>
                path == Chunk("terret", "passkey", "origins")
              case _ => false
            }),
          )
        }
      },
      test("watch provider environment variables enable all three providers on the configured port") {
        withHome { home =>
          val settings = List(
            "TERRET_WATCH_PORT"              -> "8281",
            "TERRET_WATCH_ORIGIN"            -> "https://watch.example",
            "TERRET_WATCH_NATIVEPASSKEY"     -> "true",
            "TERRET_PASSKEY_RPID"            -> "watch.example",
            "TERRET_PASSKEY_ORIGINS"         -> "https://watch.example",
            "TERRET_PASSKEY_FILE"            -> home.resolve("passkeys.json").toString,
            "TERRET_GITHUBAUTH_CLIENTID"     -> "client",
            "TERRET_GITHUBAUTH_CLIENTSECRET" -> "secret",
            "TERRET_GITHUBAUTH_OWNER"        -> "Owner",
            "TERRET_ACCESS_TEAM"             -> "example.cloudflareaccess.com",
            "TERRET_ACCESS_AUDIENCE"         -> "audience",
            "TERRET_ACCESS_OWNER"            -> "owner@example.com",
            "TERRET_ACCESS_PORT"             -> "8181",
          )
          for
            _      <- ZIO.foreachDiscard(settings)((name, value) => TestSystem.putEnv(name, value))
            loaded <- ConfigFile.loadFrom(None, None, home)
          yield
            val config = loaded.process
            assertTrue(
              config.watchAuth.native,
              config.watchAuth.github.exists(_.owner == "owner"),
              config.access.exists(_.owner.value == "owner@example.com"),
              config.watchAuth.listener(config.access).contains(8281),
            )
        }
      },
      test("a worktree root that resolves into the project fails startup") {
        withHome { home =>
          for
            project <- ZIO.attempt(Files.createDirectory(home.resolve("project"))).orDie
            alias   <- ZIO.attempt(Files.createSymbolicLink(home.resolve("alias"), project)).orDie
            path    <- write(
              home,
              "overlap.conf",
              s"terret { root = ${project.toString.toJson}, worktreeRoot = ${alias.resolve("worktrees").toString.toJson} }\n",
            )
            result <- ConfigFile.loadFrom(Some(path.toString), None, home).either
          yield assertTrue(
            result.left.exists {
              case AppFailure.Process(error @ ProcessError.WorktreeRoot(WorktreeRootError.OverlapsProject)) =>
                error.render.startsWith("terret.worktreeRoot:")
              case _ => false
            }
          )
        }
      },
      test("--config wins over TERRET_CONFIG") {
        withHome { home =>
          for
            flag   <- write(home, "flag.conf", "terret { port = 9 }\n")
            env    <- write(home, "env.conf", "terret { port = 8 }\n")
            loaded <- ConfigFile.loadFrom(Some(flag.toString), Some(env.toString), home)
          yield assertTrue(portOf(loaded.process.listen) == Some(9))
        }
      },
      test("a missing explicit path is an error, and a missing default file is empty") {
        withHome { home =>
          val missing = home.resolve("missing.conf")
          for
            flag <- ConfigFile.loadFrom(Some(missing.toString), None, home).exit
            env  <- ConfigFile.loadFrom(None, Some(missing.toString), home).exit
            bare <- ConfigFile.loadFrom(None, None, home)
          yield assertTrue(
            fileError(flag) == Some(ConfigFileError.Missing(missing.normalize)),
            fileError(env) == Some(ConfigFileError.Missing(missing.normalize)),
            bare.process.policy == PermissionPolicy.Closed,
            idleTimeoutOf(bare).contains(15.minutes),
          ) && assertTrue(
            bare.process.mcp == McpPolicy.empty,
            !bare.process.passkey.mcpStepUp.policy.enabled,
            bare.process.readRoots.isEmpty,
            bare.process.key.isEmpty,
          ) && assertTrue(
            bare.process.worktreeRoot == WorktreeRoot.default,
            ConfigFile.source(None, None, home) == Right(ConfigFile.Source.Default(ConfigFile.defaultPath(home))),
          )
        }
      },
      test("a malformed value names the key") {
        withHome { home =>
          for
            path <- write(home, "bad.conf", "terret { port = \"nope\" }\n")
            exit <- ConfigFile.loadFrom(Some(path.toString), None, home).exit
          yield assertTrue(
            fileError(exit) match
              case Some(ConfigFileError.Malformed(file, "terret.port", _)) => file == path
              case _                                                       => false
          )
        }
      },
      test("a file that does not parse is a typed error") {
        withHome { home =>
          for
            path <- write(home, "syntax.conf", "terret { port = \n")
            exit <- ConfigFile.loadFrom(Some(path.toString), None, home).exit
          yield assertTrue(
            fileError(exit) match
              case Some(ConfigFileError.Syntax(file, detail)) => file == path && detail.nonEmpty
              case _                                          => false
          )
        }
      },
      test("a tilde in the config path is not expanded") {
        withHome { home =>
          val raw = "~/.config/terret/terret.conf"
          for exit <- ConfigFile.loadFrom(Some(raw), None, home).exit
          yield assertTrue(fileError(exit) == Some(ConfigFileError.NotAbsolute(raw)))
        }
      },
    )

  private def portOf(listen: Listen): Option[Int] =
    listen match
      case Listen.Http(_, port) => Some(port)
      case Listen.Stdio         => None

  private def idleTimeoutOf(loaded: ConfigFile.Loaded): Option[Duration] =
    loaded.process.harness match
      case ProcessHarness.Grok(config) => Some(config.idleTimeout.duration)
      case ProcessHarness.Dsh(_)       => None

  private def authOf(loaded: ConfigFile.Loaded): Option[AcpAuthStrategy] =
    loaded.process.harness match
      case ProcessHarness.Grok(config) => Some(config.auth)
      case ProcessHarness.Dsh(_)       => None

  private def fileError(exit: Exit[AppFailure, ConfigFile.Loaded]): Option[ConfigFileError] =
    exit.causeOption.flatMap(_.failureOption).flatMap {
      case AppFailure.Process(ProcessError.File(error)) => Some(error)
      case _                                            => None
    }

  private def withHome[A](use: Path => ZIO[TestEnvironment, AppFailure, A]): ZIO[TestEnvironment, AppFailure, A] =
    ZIO.scoped {
      ZIO
        .acquireRelease(ZIO.attempt(Files.createTempDirectory(WritableTmp.directory(), "terret-conf")).orDie)(remove)
        .flatMap(use)
    }

  private def write(dir: Path, name: String, text: String): ZIO[Any, AppFailure, Path] =
    ZIO.attempt {
      val path = dir.resolve(name)
      Files.writeString(path, text)
      path
    }.orDie

  private def remove(path: Path): ZIO[Any, Nothing, Unit] =
    ZIO.scoped {
      ZIO
        .acquireRelease(ZIO.attempt(Files.walk(path)))(stream => ZIO.attempt(stream.close()).ignore)
        .flatMap { stream =>
          ZIO.attempt(stream.iterator.asScala.toList.reverse.foreach(Files.deleteIfExists))
        }
        .ignore
    }
end ConfigFileSpec
