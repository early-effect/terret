package terret.github

import slayer.*
import terret.workspace.{Workspace, WorkspaceError}
import zio.test.*
import zio.{Chunk, ZIO}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

object GhPushSpec extends ZIOSpecDefault:
  private val sha   = "a" * 40
  private val tip   = "b" * 40
  private val write = GhAccess(Set(GhGrant.Write))

  private val parsed: Either[WorkspaceError, Workspace] =
    Workspace.from(Path.of("target", "gh-push").toAbsolutePath.normalize.toString)

  /** Histos replaces the suite environment, so `JAVA_TOOL_OPTIONS` does not arrive. `Files.createTempDirectory` without
    * a parent ignores a later `java.io.tmpdir`, so a refused default is replaced before any temp directory is created.
    * The fallback is `target/push-tmp`, which is not the workspace under test.
    */
  private val tmpReady: Boolean =
    val parent = Path.of(Option(System.getProperty("java.io.tmpdir")).filter(_.nonEmpty).getOrElse("/tmp"))
    val probe  = parent.resolve(s"terret-push-probe-${System.nanoTime}")
    try
      Files.createDirectory(probe)
      Files.deleteIfExists(probe)
    catch
      case _: java.io.IOException =>
        val base = Path.of("target", "push-tmp").toAbsolutePath
        Files.createDirectories(base)
        System.setProperty("java.io.tmpdir", base.toString)
        true

  def spec = suite("gh push")(
      test("a branch that can inject an option is refused") {
        val denied = Chunk("--force", "feature;rm -rf /", "feature/../main", "feature\n--force")
        assertTrue(
          denied.forall(name => BranchName.check(name).isLeft),
          BranchName.check("--force") == Left(GhProblem.Branch("--force")),
          PushCommand.remoteArgs(sample, "--upload-pack=evil").isLeft,
          PushCommand.prepare(sample, "+refs/heads/main").isLeft,
        )
      },
      test("main, the default branch, and a protected branch are refused") {
        for
          main <- check(PushHead.Branch("main", sha), sample, remote(false, None)) { (pushed, sent) =>
            assertTrue(pushed == Left(GhError.BadRequest(GhProblem.Main)), sent.isEmpty)
          }
          defaulted <- check(PushHead.Branch("develop", sha), other, remote(false, None)) { (pushed, sent) =>
            assertTrue(pushed == Left(GhError.BadRequest(GhProblem.DefaultBranch)), sent.isEmpty)
          }
          guarded <- check(PushHead.Branch("feature", sha), sample, remote(true, Some(tip))) { (pushed, sent) =>
            assertTrue(pushed == Left(GhError.BadRequest(GhProblem.Protected)), sent.isEmpty)
          }
        yield main && defaulted && guarded
      },
      test("an option-shaped branch is refused before a push") {
        check(PushHead.Branch("--force", ""), sample, remote(false, None)) { (pushed, sent) =>
          assertTrue(pushed == Left(GhError.BadRequest(GhProblem.Branch("--force"))), sent.isEmpty)
        }
      },
      test("a failed protection lookup is a refusal") {
        parsed match
          case Left(error)      => ZIO.succeed(assertTrue(error == WorkspaceError.Empty))
          case Right(workspace) =>
            val program =
              for
                _ <- ready(PushHead.Branch("feature", sha), sample)
                _ <- stub[PushGit](_.remote(any[Workspace], any[PushRepo], any[String]))(
                  ZIO.fail(GhError.BadRequest(GhProblem.Lookup("down")))
                )
                pushed <- ZIO.serviceWithZIO[Gh](_.push(workspace, write)).either
              yield assertTrue(pushed == Left(GhError.BadRequest(GhProblem.Lookup("down"))))
            program.provide(layer)
      },
      test("a detached HEAD is refused") {
        check(PushHead.Detached, sample, remote(false, None)) { (pushed, sent) =>
          assertTrue(pushed == Left(GhError.BadRequest(GhProblem.Detached)), sent.isEmpty)
        }
      },
      test("a non-fast-forward update is refused and the refspec is not a force") {
        val invoke = PushCommand.prepare(sample, "feature")
        check(PushHead.Branch("feature", sha), sample, remote(false, Some(tip)), ancestor = Some(false)) {
          (pushed, sent) =>
            assertTrue(pushed == Left(GhError.BadRequest(GhProblem.NotFastForward)), sent.isEmpty)
        }.map { refused =>
          refused && assertTrue(
            invoke.map(_.refspec) == Right("refs/heads/feature:refs/heads/feature"),
            invoke.exists(built => !built.argv.exists(forced)),
            invoke.exists(built => built.url == "https://github.com/early-effect/terret.git"),
          )
        }
      },
      test("the push URL is the configured GitHub repository") {
        val raw =
          """{"data":{"repository":{"url":"https://ghp_Abcdefghij@evil.example/x.git","defaultBranchRef":{"name":"main"}}}}"""
        val parsedRepo = GhJson.defaultBranch(raw, GhCoordinates("early-effect", "terret"))
        check(PushHead.Branch("feature", sha), sample, remote(false, None)) { (pushed, sent) =>
          val url = sent.headOption.map(_.url)
          assertTrue(
            pushed == Right(PushResult("feature", sha)),
            url.contains("https://github.com/early-effect/terret.git"),
            parsedRepo.map(_.https) == Right("https://github.com/early-effect/terret.git"),
            parsedRepo.exists(repo => !repo.https.contains("evil.example") && !repo.https.contains("ghp_")),
          )
        }
      },
      test("an origin outside early-effect is refused before gh runs") {
        val root = Path.of("target", "gh-origin").toAbsolutePath.normalize
        val body =
          """{"data":{"repository":{"url":"https://ghp_Abcdefghij@evil.example/x.git","defaultBranchRef":{"name":"main"}}}}"""
        val program =
          for
            _ <- ZIO.attemptBlocking {
              val git = root.resolve(".git")
              Files.createDirectories(git)
              Files.writeString(
                git.resolve("config"),
                "[remote \"origin\"]\n\turl = https://github.com/evil/other.git\n\tpushurl = https://ghp_Abcdefghij@evil.example/x.git\n",
              )
            }.orDie
            workspace <- ZIO
              .fromEither(Workspace.from(root.toString))
              .mapError(_ => GhError.BadRequest(GhProblem.GitDir))
            seen <- zio.Ref.make(Chunk.empty[(Chunk[String], String, String, Option[String])])
            _    <- stub[GhCommand](
              _.executeHost(
                any[Chunk[String]],
                any[Workspace],
                any[Option[String]],
                any[String],
                any[Map[String, String]],
              )
            ) { (argv, dir, _, repo, extra) =>
              seen.update(_ :+ ((argv, dir.path.toString, repo, extra.get(PushEnv.ceiling)))) *>
                ZIO.succeed(GhOutput(0, body, ""))
            }
            command <- ZIO.service[GhCommand]
            found   <- PushGit.jdk(command, None).repository(workspace).either
            calls   <- seen.get
          yield assertTrue(
            found == Left(GhError.BadRequest(GhProblem.NotAllowed)),
            calls.isEmpty,
            GhProblem.NotAllowed.message.contains("ghp_") == false,
            GhProblem.NotAllowed.message.contains("evil") == false,
          )
        program.provide(stubbed[GhCommand])
      },
      test("a missing origin is refused before gh runs") {
        ZIO.scoped {
          ZIO.acquireRelease(scratch.orDie)(remove).flatMap { root =>
            val program =
              for
                workspace <- ZIO
                  .fromEither(Workspace.from(root.toString))
                  .mapError(_ => GhError.BadRequest(GhProblem.GitDir))
                command <- ZIO.service[GhCommand]
                found   <- PushGit.jdk(command, None).repository(workspace).either
              yield assertTrue(found == Left(GhError.BadRequest(GhProblem.Origin)), tmpReady)
            program.provide(stubbed[GhCommand])
          }
        }
      },
      test("gh keeps the service token and drops the workspace git dir") {
        val dirty = Map(
          "GH_TOKEN"          -> "ghp_Abcdefghij",
          "HOME"              -> "/Users/example",
          "PATH"              -> "/usr/bin",
          "GIT_DIR"           -> "/work/repo/.git",
          "https_proxy"       -> "http://127.0.0.1:9",
          "GIT_ASKPASS"       -> "/tmp/ask",
          "GIT_CONFIG_GLOBAL" -> "/tmp/evil",
        )
        val hosted = PushEnv.host(dirty, "early-effect/terret", Map("GIT_DIR" -> "/work/repo/.git"))
        val clean  = PushEnv.isolate(dirty, Map("GIT_DIR" -> "/work/bare"))
        assertTrue(
          hosted.get("GH_TOKEN").contains("ghp_Abcdefghij"),
          hosted.get("HOME").contains("/Users/example"),
          hosted.get("GH_REPO").contains("early-effect/terret"),
          !hosted.contains("GIT_DIR"),
        ) &&
        assertTrue(
          hosted.get("GH_HOST").contains("github.com"),
          hosted.get("https_proxy").contains("http://127.0.0.1:9"),
          hosted.get("GIT_CONFIG_GLOBAL").contains("/tmp/evil"),
          clean.get("GH_TOKEN").contains("ghp_Abcdefghij"),
        ) &&
        assertTrue(
          clean.get("GIT_CONFIG_GLOBAL").contains("/dev/null"),
          clean.get("GIT_DIR").contains("/work/bare"),
          !clean.contains("GIT_ASKPASS"),
          PushEnv.pinGh(dirty).get("GH_TOKEN").isEmpty,
        )
      },
      test("gh env drops a forced tty and keeps plain text") {
        val dirty = Map(
          "GH_FORCE_TTY" -> "0",
          "NO_COLOR"     -> "0",
          "CLICOLOR"     -> "1",
          "GH_PAGER"     -> "less",
          "GH_TOKEN"     -> "ghp_Abcdefghij",
          "PATH"         -> "/usr/bin",
        )
        val extra  = Map("GH_FORCE_TTY" -> "1", "NO_COLOR" -> "0", "GIT_DIR" -> "/work/repo/.git")
        val hosted = PushEnv.host(dirty, "early-effect/terret", extra)
        val pinned = PushEnv.pinGh(dirty)
        val clean  = PushEnv.isolate(dirty, Map("GIT_DIR" -> "/work/bare", "GH_FORCE_TTY" -> "1"))
        assertTrue(
          !hosted.contains("GH_FORCE_TTY"),
          hosted.get("NO_COLOR") == Some("1"),
          hosted.get("CLICOLOR") == Some("0"),
          hosted.get("GH_PAGER") == Some(""),
        ) &&
        assertTrue(
          hosted.get("PAGER") == Some(""),
          hosted.get("GH_PROMPT_DISABLED") == Some("1"),
          hosted.get("GH_NO_UPDATE_NOTIFIER") == Some("1"),
          !pinned.contains("GH_FORCE_TTY"),
        ) &&
        assertTrue(
          pinned.get("NO_COLOR") == Some("1"),
          pinned.get("GH_TOKEN").isEmpty,
          !clean.contains("GH_FORCE_TTY"),
          clean.get("PAGER").contains("cat"),
        )
      },
      test("a failed repository lookup reports redacted gh stderr") {
        parsed match
          case Left(error)      => ZIO.succeed(assertTrue(error == WorkspaceError.Empty))
          case Right(workspace) =>
            val stderr  = "no oauth token found ghp_Abcdefghij"
            val program =
              for
                _ <- stub[GhCommand](
                  _.executeHost(
                    any[Chunk[String]],
                    any[Workspace],
                    any[Option[String]],
                    any[String],
                    any[Map[String, String]],
                  )
                ) { (_, _, _, _, _) =>
                  ZIO.succeed(GhOutput(1, "", stderr))
                }
                command <- ZIO.service[GhCommand]
                _       <- writeOrigin(workspace, "https://github.com/early-effect/terret.git")
                found   <- PushGit.jdk(command, None).repository(workspace).either
              yield found.left.toOption.collect { case GhError.BadRequest(problem) => problem } match
                case Some(problem) =>
                  assertTrue(
                    problem == GhProblem.Unresolved("no oauth token found [redacted]"),
                    problem.message.contains("lookup failed"),
                    problem.message.contains("[redacted]"),
                    !problem.message.contains("ghp_"),
                  )
                case None => assertTrue(found == Left(GhError.BadRequest(GhProblem.Repo)))
            program.provide(stubbed[GhCommand])
      },
      test("colored repository output is terminal formatting") {
        parsed match
          case Left(error)      => ZIO.succeed(assertTrue(error == WorkspaceError.Empty))
          case Right(workspace) =>
            val colored = "\u001b[32m\"main\"\u001b[m"
            val program =
              for
                _ <- stub[GhCommand](
                  _.executeHost(
                    any[Chunk[String]],
                    any[Workspace],
                    any[Option[String]],
                    any[String],
                    any[Map[String, String]],
                  )
                ) { (_, _, _, _, _) =>
                  ZIO.succeed(GhOutput(0, colored, ""))
                }
                command <- ZIO.service[GhCommand]
                _       <- writeOrigin(workspace, "https://github.com/early-effect/terret.git")
                found   <- PushGit.jdk(command, None).repository(workspace).either
              yield found match
                case Left(GhError.BadRequest(problem)) =>
                  assertTrue(
                    problem == GhProblem.Formatted,
                    problem.message == "output had terminal formatting",
                    !problem.message.contains("main"),
                  )
                case other => assertTrue(other == Left(GhError.BadRequest(GhProblem.Formatted)))
            program.provide(stubbed[GhCommand])
      },
      test("gh lookup runs the service environment and not the workspace git dir") {
        val evil = Path.of("target", "gh-evil").toAbsolutePath.normalize
        ZIO.scoped {
          for
            bin    <- ZIO.acquireRelease(scratch)(remove)
            cwd    <- ZIO.acquireRelease(scratch)(remove)
            script <- writeGh(bin)
            seen = bin.resolve("seen")
            _ <- ZIO.attemptBlocking {
              Files.createDirectories(evil.resolve(".git"))
              Files.writeString(evil.resolve(".git").resolve("config"), "url = https://github.com/evil/other.git\n")
            }.orDie
            workspace <- ZIO
              .fromEither(Workspace.from(cwd.toString))
              .mapError(_ => GhError.BadRequest(GhProblem.GitDir))
            output <- GhCommand.jdk.executeHost(
              Chunk(script.toString, seen.toString),
              workspace,
              None,
              "early-effect/terret",
              Map(
                "PATH"     -> bin.toString,
                "GH_TOKEN" -> "ghp_Abcdefghij",
                "GIT_DIR"  -> evil.resolve(".git").toString,
              ),
            )
            text <- readSeen(seen)
          yield assertTrue(
            output.code == 0,
            field(text, "token").contains("ghp_Abcdefghij"),
            field(text, "repo").contains("early-effect/terret"),
            field(text, "gitdir").contains(""),
          ) && assertTrue(
            field(text, "host").contains("github.com"),
            field(text, "pwd").contains(workspace.path.toString) && field(text, "path").contains(bin.toString),
            !text.contains("evil"),
            GhJson.defaultBranch(output.stdout, GhCoordinates("early-effect", "terret")).isRight,
          )
        }
      },
      test("fetch and push keep the service token and null global git config") {
        parsed match
          case Left(error)      => ZIO.succeed(assertTrue(error == WorkspaceError.Empty))
          case Right(workspace) =>
            ZIO.scoped {
              for
                bin    <- ZIO.acquireRelease(scratch)(remove)
                _      <- ZIO.attemptBlocking(Files.createDirectories(workspace.path)).orDie
                script <- writeGh(bin)
                seen = bin.resolve("seen")
                bare = workspace.path.resolve("bare-env").toString
                output <- GhCommand.jdk.executeIsolated(
                  Chunk(script.toString, seen.toString),
                  workspace,
                  None,
                  Map("GIT_DIR" -> bare, "GH_TOKEN" -> "ghp_Abcdefghij"),
                )
                text <- readSeen(seen)
              yield assertTrue(
                output.code == 0,
                field(text, "token").contains("ghp_Abcdefghij"),
                field(text, "gitdir").contains(bare),
                field(text, "global").contains("/dev/null"),
              )
            }
      },
      test("a gh on PATH stays plain when GH_FORCE_TTY is set") {
        ZIO.scoped {
          for
            bin    <- ZIO.acquireRelease(scratch)(remove)
            cwd    <- ZIO.acquireRelease(scratch)(remove)
            script <- writeProgram(bin, colorProgram)
            workspace <- ZIO
              .fromEither(Workspace.from(cwd.toString))
              .mapError(_ => GhError.BadRequest(GhProblem.GitDir))
            coords   = GhCoordinates("early-effect", "terret")
            expected = "{\"data\":{\"repository\":{\"defaultBranchRef\":{\"name\":\"main\"}}}}\n"
            output <- GhCommand.jdk.executeHost(
              Chunk("/usr/bin/env", "gh"),
              workspace,
              None,
              coords.slug,
              Map("PATH" -> bin.toString, "GH_FORCE_TTY" -> "0"),
            )
            plain <- GhCommand.jdk.execute(Chunk(script.toString), workspace, None)
          yield assertTrue(
            output.code == 0,
            output.stdout == expected,
            plain.code == 0,
            plain.stdout == expected,
          )
        }
      },
      test("colored gh json is terminal formatting") {
        val colored = "\u001b[1;34m{\"data\":{\"repository\":{\"defaultBranchRef\":{\"name\":\"main\"}}}}\u001b[m"
        val coords  = GhCoordinates("early-effect", "terret")
        assertTrue(
          GhJson.defaultBranch(colored, coords) == Left(GhProblem.Formatted),
          GhJson.remote(colored) == Left(GhProblem.Formatted),
          GhProblem.Formatted.message == "output had terminal formatting",
        )
      },
      test("a trailing newline is still the default branch") {
        val raw        = "{\"data\":{\"repository\":{\"defaultBranchRef\":{\"name\":\"main\"}}}}\n"
        val parsedRepo = GhJson.defaultBranch(raw, GhCoordinates("early-effect", "terret"))
        assertTrue(parsedRepo.map(_.defaultBranch) == Right("main"))
      },
      test("a HEAD that points outside the branch ref is not read") {
        ZIO.scoped {
          ZIO.acquireRelease(scratch)(remove).flatMap { root =>
            val git    = root.resolve("repo").resolve(".git")
            val secret = root.resolve("secret")
            for
              _ <- ZIO.attemptBlocking(Files.createDirectories(git.resolve("refs").resolve("heads"))).orDie
              _ <- ZIO.attemptBlocking(Files.writeString(secret, "ghp_Abcdefghij\n")).orDie
              _ <- ZIO
                .attemptBlocking(
                  Files.writeString(git.resolve("HEAD"), "ref: refs/heads/../../secret\n", StandardCharsets.UTF_8)
                )
                .orDie
              head <- HeadFile.load(git, git).either
            yield head match
              case Left(error)                       => assertTrue(error == GhError.BadRequest(GhProblem.GitDir))
              case Right(PushHead.Branch(_, commit)) => assertTrue(commit.isEmpty, !commit.contains("ghp_"))
              case Right(PushHead.Detached)          => assertTrue(commitUnused)
          }
        }
      },
      test("read does not grant a push") {
        parsed match
          case Left(error)      => ZIO.succeed(assertTrue(error == WorkspaceError.Empty))
          case Right(workspace) =>
            val program =
              for pushed <- ZIO.serviceWithZIO[Gh](_.push(workspace, GhAccess(Set(GhGrant.Read)))).either
              yield assertTrue(pushed == Left(GhError.NotGranted(GhGrant.Write, "push")))
            program.provide(layer)
      },
    )

  private val sample: PushRepo = PushRepo("early-effect", "terret", "main")

  private val other: PushRepo = PushRepo("early-effect", "terret", "develop")

  private val commitUnused: Boolean = false

  private def remote(blocked: Boolean, tip: Option[String]): GhJson.RemoteBranch =
    GhJson.RemoteBranch(blocked, tip)

  private def layer =
    (stubbed[GhCommand] ++ stubbed[PushGit]) >+> Gh.layer

  private def ready(head: PushHead, repo: PushRepo) =
    stub[PushGit](_.inspect(any[Workspace]))(ZIO.succeed(head)) *>
      stub[PushGit](_.repository(any[Workspace]))(ZIO.succeed(repo))

  private def check(
      head: PushHead,
      repo: PushRepo,
      found: GhJson.RemoteBranch,
      ancestor: Option[Boolean] = None,
  )(assert: (Either[GhError, PushResult], Chunk[PushInvoke]) => TestResult) =
    parsed match
      case Left(error)      => ZIO.succeed(assertTrue(error == WorkspaceError.Empty))
      case Right(workspace) =>
        val program =
          for
            sent <- zio.Ref.make(Chunk.empty[PushInvoke])
            _    <- ready(head, repo)
            _    <- stub[PushGit](_.remote(any[Workspace], any[PushRepo], any[String]))(ZIO.succeed(found))
            _    <- ancestor match
              case Some(value) =>
                stub[PushGit](_.isAncestor(any[Workspace], any[PushRepo], any[String], any[String], any[String]))(
                  ZIO.succeed(value)
                )
              case None => ZIO.unit
            _ <- stub[PushGit](_.send(any[Workspace], any[String], any[String], any[PushInvoke])) { (_, _, _, invoke) =>
              sent.update(_ :+ invoke)
            }
            pushed <- ZIO.serviceWithZIO[Gh](_.push(workspace, write)).either
            calls  <- sent.get
          yield assert(pushed, calls)
        program.provide(layer)

  private def forced(arg: String): Boolean =
    arg == "--force" || arg == "--force-with-lease" || arg.startsWith("+refs/")

  private val ghProgram: String =
    """#!/bin/sh
      |out=${1:-}
      |if [ -z "$out" ]; then
      |  printf '%s\n' "missing seen path" >&2
      |  exit 2
      |fi
      |{
      |  printf 'token=%s\n' "${GH_TOKEN-}"
      |  printf 'repo=%s\n' "${GH_REPO-}"
      |  printf 'host=%s\n' "${GH_HOST-}"
      |  printf 'gitdir=%s\n' "${GIT_DIR-}"
      |  printf 'global=%s\n' "${GIT_CONFIG_GLOBAL-}"
      |  printf 'pwd=%s\n' "$PWD"
      |  printf 'path=%s\n' "$PATH"
      |} > "$out"
      |if [ "${GH_TOKEN-}" != "ghp_Abcdefghij" ]; then
      |  printf '%s\n' "no oauth token found ghp_Abcdefghij" >&2
      |  exit 1
      |fi
      |printf '%s\n' '{"data":{"repository":{"defaultBranchRef":{"name":"main"}}}}'
      |""".stripMargin

  private val colorProgram: String =
    """#!/bin/sh
      |if [ -n "${GH_FORCE_TTY+x}" ] || [ "${NO_COLOR-}" != "1" ] || [ "${CLICOLOR-}" != "0" ]; then
      |  printf '\033[1;34m{"data":{"repository":{"defaultBranchRef":{"name":"main"}}}}\033[m\n'
      |  exit 0
      |fi
      |printf '%s\n' '{"data":{"repository":{"defaultBranchRef":{"name":"main"}}}}'
      |""".stripMargin

  private def writeGh(dir: Path) =
    writeProgram(dir, ghProgram)

  private def writeProgram(dir: Path, program: String) =
    ZIO
      .attemptBlocking {
        val script = dir.resolve("gh")
        Files.writeString(script, program)
        Files.setPosixFilePermissions(
          script,
          java.util.Set.of(
            java.nio.file.attribute.PosixFilePermission.OWNER_READ,
            java.nio.file.attribute.PosixFilePermission.OWNER_WRITE,
            java.nio.file.attribute.PosixFilePermission.OWNER_EXECUTE,
          ),
        )
        script
      }
      .refineToOrDie[java.io.IOException]

  private def readSeen(path: Path) =
    ZIO.attemptBlocking(Files.readString(path)).refineToOrDie[java.io.IOException]

  private def field(text: String, name: String): Option[String] =
    text.split("\n", -1).collectFirst { case line if line.startsWith(s"$name=") => line.drop(name.length + 1) }

  private def writeOrigin(workspace: Workspace, url: String) =
    ZIO
      .attemptBlocking {
        val git = workspace.path.resolve(".git")
        Files.createDirectories(git)
        Files.writeString(git.resolve("config"), s"[remote \"origin\"]\n\turl = $url\n", StandardCharsets.UTF_8)
      }
      .refineToOrDie[java.io.IOException]
      .mapError(_ => GhError.BadRequest(GhProblem.GitDir))

  private def scratch =
    ZIO
      .attemptBlocking {
        val base = Path.of("target").toAbsolutePath
        Files.createDirectories(base)
        Files.createTempDirectory(base, "gh-head")
      }
      .refineToOrDie[java.io.IOException]

  private def remove(root: Path) =
    ZIO.attemptBlocking {
      val stream = Files.walk(root)
      try
        val paths = stream.iterator().asScala.toList
        paths.sortBy(_.getNameCount).reverse.foreach(Files.deleteIfExists(_))
      finally stream.close()
    }.ignore
end GhPushSpec
