package terret.app

import terret.git.{WorktreeRoot, WorktreeRootError}
import terret.grok.{McpGrant, McpPolicy}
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
      test("TERRET_PASSKEY_MCP_STEP_UP overrides terret.passkey.mcpStepUp") {
        withHome { home =>
          for
            path <- write(home, "step-up.conf", "terret.passkey.mcpStepUp = true\n")
            file <- ConfigFile.loadFrom(Some(path.toString), None, home)
            _    <- TestSystem.putEnv("TERRET_PASSKEY_MCP_STEP_UP", "false")
            off  <- ConfigFile.loadFrom(Some(path.toString), None, home)
            _    <- TestSystem.putEnv("TERRET_PASSKEY_MCP_STEP_UP", "true")
            on   <- ConfigFile.loadFrom(None, None, home)
          yield assertTrue(file.process.passkey.mcpStepUp, !off.process.passkey.mcpStepUp, on.process.passkey.mcpStepUp)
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
            malformed.forall(_.left.exists {
              case AppFailure.Process(ProcessError.Config(Config.Error.InvalidData(path, detail))) =>
                path == Chunk("terret", "passkey", "approvalTimeout") && detail == "expected a duration value"
              case _ => false
            }),
          )
        }
      },
      test("a malformed MCP step-up environment override fails even when the file has a valid value") {
        withHome { home =>
          for
            path <- write(home, "step-up.conf", "terret.passkey.mcpStepUp = true\n")
            _    <- TestSystem.putEnv("TERRET_PASSKEY_MCP_STEP_UP", "invalid")
            load <- ConfigFile.loadFrom(Some(path.toString), None, home).either
          yield assertTrue(load.left.exists {
            case AppFailure.Process(ProcessError.Config(error)) => error.toString.contains("terret.passkey.mcpStepUp")
            case _                                              => false
          })
        }
      },
      test("a non-scalar MCP step-up setting fails startup") {
        withHome { home =>
          ZIO
            .foreach(List("[true]", "{ enabled = true }", "null")) { value =>
              for
                path <- write(home, "step-up.conf", s"terret.passkey.mcpStepUp = $value\n")
                load <- ConfigFile.loadFrom(Some(path.toString), None, home).exit
              yield fileError(load).exists {
                case ConfigFileError.Malformed(_, "terret.passkey.mcpStepUp", _) => true
                case _                                                           => false
              }
            }
            .map(results => assertTrue(results.forall(identity)))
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
            bare.process.mcp == McpPolicy.empty,
            !bare.process.passkey.mcpStepUp,
            bare.process.readRoots.isEmpty,
            bare.process.key.isEmpty,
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
