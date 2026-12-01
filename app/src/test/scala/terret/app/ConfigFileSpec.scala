package terret.app

import terret.git.{WorktreeRoot, WorktreeRootError}
import terret.grok.{McpGrant, McpPolicy}
import terret.proc.WritableTmp
import terret.permission.{Ceiling, Permission, PermissionPolicy}
import zio.json.*
import zio.test.*
import zio.{Chunk, Exit, ZIO}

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
            bare.process.mcp == McpPolicy.empty,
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
