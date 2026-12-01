package terret.github

import slayer.*
import terret.workspace.Workspace
import zio.test.*
import zio.{Chunk, IO, Ref, ZIO, ZLayer}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, LinkOption, Path}
import scala.jdk.CollectionConverters.*

object SessionRepoSpec extends ZIOSpecDefault:
  private val sha    = "b" * 40
  private val histos = GhCoordinates("early-effect", "histos")
  private val read   = GhAccess(Set(GhGrant.Read))
  private val write  = GhAccess(Set(GhGrant.Write))

  private val branchJson =
    """{"data":{"repository":{"defaultBranchRef":{"name":"main"}}}}"""

  def spec = suite("session repository")(
    test("https and ssh forms name the session repository") {
      assertTrue(
        RemoteUrl.parse("https://github.com/early-effect/histos.git") == Right(histos),
        RemoteUrl.parse("https://GitHub.com/Early-Effect/Histos") == Right(histos),
        RemoteUrl.parse("git@github.com:early-effect/histos.git") == Right(histos),
        RemoteUrl.parse("ssh://git@github.com/early-effect/histos.git") == Right(histos),
      )
    },
    test("a credential, a port, or an extra path is not a repository") {
      val token = "https://user:ghp_Abcdefghij@github.com/early-effect/histos.git"
      assertTrue(
        RemoteUrl.parse(token) == Left(GhProblem.Origin),
        GhProblem.Origin.message.contains("ghp_") == false,
        RemoteUrl.parse("https://github.com:443/early-effect/histos.git") == Left(GhProblem.Origin),
        RemoteUrl.parse("https://github.com/early-effect/histos/pull/1") == Left(GhProblem.Origin),
      )
    },
    test("a repository outside early-effect is not allowed") {
      assertTrue(
        RemoteUrl.parse("https://github.com/evil/histos.git") == Left(GhProblem.NotAllowed),
        RemoteUrl.parse("git@github.com:evil/histos.git") == Left(GhProblem.NotAllowed),
        GhArgs.prepare(GhOp.PrList(1, PrState.Open), GhCoordinates("evil", "other")) ==
          Left(GhProblem.NotAllowed),
        PushCommand.prepare(PushRepo("evil", "other", "main"), "feature") == Left(GhProblem.NotAllowed),
      )
    },
    test("merge without a 40 hex sha is refused") {
      val merge = (head: String) => GhArgs.prepare(GhOp.PrMerge(4, MergeMethod.Squash, head), histos)
      assertTrue(
        merge("a" * 39) == Left(GhProblem.Sha),
        merge("a" * 64) == Left(GhProblem.Sha),
        merge(("c" * 40) + "\n") == Left(GhProblem.Sha),
        merge("ghp_" + ("a" * 36)) == Left(GhProblem.Sha),
      )
    },
    test("merge pins the repository and the head sha") {
      val built = GhArgs.prepare(GhOp.PrMerge(4, MergeMethod.Squash, sha.toUpperCase(java.util.Locale.ROOT)), histos)
      assertTrue(
        built.map(_.argv) == Right(
          Chunk(
            "gh",
            "--repo",
            "early-effect/histos",
            "pr",
            "merge",
            "4",
            "--squash",
            "--match-head-commit",
            sha,
          )
        ),
        built.map(_.stdin).contains(None),
      )
    },
    test("a url rewrite in git config is not allowed") {
      val text =
        "[url \"https://github.com/early-effect/terret/\"]\n\tinsteadOf = https://github.com/early-effect/histos/\n" +
          "[remote \"origin\"]\n\turl = https://github.com/early-effect/histos.git\n"
      assertTrue(GitConfigUrl.origin(text) == Left(GhProblem.NotAllowed))
    },
    test("a push remote or an alias is not allowed") {
      val base = "[remote \"origin\"]\n\turl = https://github.com/early-effect/histos.git\n"
      assertTrue(
        GitConfigUrl.origin(base + "[branch \"feature\"]\n\tpushRemote = upstream\n") == Left(GhProblem.NotAllowed),
        GitConfigUrl.origin(base + "[branch \"feature\"]\n\tremote = upstream\n") == Left(GhProblem.NotAllowed),
        GitConfigUrl.origin("[alias]\n\tpush = !true\n" + base) == Left(GhProblem.NotAllowed),
        GitConfigUrl.origin(base + "[branch \"feature\"]\n\tremote = origin\n") ==
          Right(OriginUrls("https://github.com/early-effect/histos.git", None)),
      )
    },
    test("a command or proxy in git config is not allowed") {
      val base = "[remote \"origin\"]\n\turl = https://github.com/early-effect/histos.git\n"
      assertTrue(
        GitConfigUrl.origin(base + "[core]\n\tsshCommand = ssh\n") == Left(GhProblem.NotAllowed),
        GitConfigUrl.origin(base + "[credential]\n\thelper = !true\n") == Left(GhProblem.NotAllowed),
        GitConfigUrl.origin(base + "[http]\n\tproxy = http://127.0.0.1:9\n") == Left(GhProblem.NotAllowed),
        GitConfigUrl.origin(base + "[remote \"origin\"]\n\tpush = refs/heads/*:refs/heads/main\n") ==
          Left(GhProblem.NotAllowed),
      )
    },
    test("a missing origin does not call gh") {
      sandbox { root =>
        act(root, "", GhOp.PrList(5, PrState.Open), read).map { (result, calls) =>
          assertTrue(
            result == Left(GhError.BadRequest(GhProblem.Origin)),
            calls.isEmpty,
          )
        }
      }
    },
    test("an unknown origin does not open a pull request") {
      sandbox { root =>
        val text = origin("https://github.com/evil/other.git", None)
        act(root, text, GhOp.PrCreate("title", "body", None, Some("feature")), write).map { (result, calls) =>
          assertTrue(
            result == Left(GhError.BadRequest(GhProblem.NotAllowed)),
            calls.isEmpty,
            GhProblem.NotAllowed.message.contains("evil") == false,
          )
        }
      }
    },
    test("a session in histos does not list another repository") {
      sandbox { root =>
        act(root, histosConfig, GhOp.PrList(5, PrState.Open), read).map { (result, calls) =>
          assertTrue(
            result == Right("ok\n"),
            calls.exists(_.contains("early-effect/histos")),
            calls.forall(argv => !argv.exists(_.contains("terret"))),
          )
        }
      }
    },
    test("a session in histos does not open a pull request on terret") {
      sandbox { root =>
        act(root, histosConfig, GhOp.PrCreate("title", "body", None, Some("feature")), write).map { (result, calls) =>
          assertTrue(
            result == Right("ok\n"),
            calls.length == 1,
            calls.forall(_.lift(2).contains("early-effect/histos")),
            calls.forall(argv => !argv.exists(_.contains("terret"))),
          )
        }
      }
    },
    test("a session in histos does not merge in terret") {
      sandbox { root =>
        act(root, histosConfig, GhOp.PrMerge(9, MergeMethod.Merge, sha), write).map { (result, calls) =>
          assertTrue(
            result == Right("ok\n"),
            calls.forall(_.lift(2).contains("early-effect/histos")),
            calls.forall(argv => argv.contains("--match-head-commit") && argv.contains(sha)),
            calls.forall(argv => !argv.exists(_.contains("terret"))),
          )
        }
      }
    },
    test("merge without a valid sha does not call gh") {
      sandbox { root =>
        act(root, histosConfig, GhOp.PrMerge(9, MergeMethod.Merge, "a" * 64), write).map { (result, calls) =>
          assertTrue(
            result == Left(GhError.BadRequest(GhProblem.Sha)),
            calls.isEmpty,
          )
        }
      }
    },
    test("a session in histos does not push to terret") {
      sandbox { root =>
        pushed(root, histosConfig).map { (result, sent, hosts) =>
          assertTrue(
            result == Right(PushResult("feature", sha)),
            sent.map(_.url) == Chunk("https://github.com/early-effect/histos.git"),
            hosts == Chunk("early-effect/histos"),
            sent.forall(invoke => invoke.argv.forall(arg => !arg.contains("terret"))),
          )
        }
      }
    },
    test("an unknown origin does not push") {
      sandbox { root =>
        pushed(root, origin("https://github.com/evil/other.git", None)).map { (result, sent, hosts) =>
          assertTrue(
            result == Left(GhError.BadRequest(GhProblem.NotAllowed)),
            sent.isEmpty,
            hosts.isEmpty,
          )
        }
      }
    },
    test("a pushurl to another repository is not the target") {
      sandbox { root =>
        val text = origin(
          "https://github.com/early-effect/histos.git",
          Some("https://github.com/early-effect/terret.git"),
        )
        act(root, text, GhOp.PrCreate("title", "body", None, Some("feature")), write).map { (result, calls) =>
          assertTrue(
            result == Left(GhError.BadRequest(GhProblem.NotAllowed)),
            calls.isEmpty,
          )
        }
      }
    },
    test("a git symlink outside the workspace is refused") {
      sandbox { root =>
        val host  = root.resolve("host")
        val guest = root.resolve("guest")
        for
          _ <- ZIO.attemptBlocking {
            Files.createDirectories(host.resolve(".git"))
            Files.writeString(
              host.resolve(".git").resolve("config"),
              origin("https://github.com/early-effect/terret.git", None),
            )
            Files.createDirectories(guest)
            Files.createSymbolicLink(guest.resolve(".git"), host.resolve(".git"))
          }.orDie
          found <- OriginRepo.read(guest, None).either
        yield assertTrue(found == Left(GhError.BadRequest(GhProblem.GitDir)))
      }
    },
    test("a symlinked workspace uses the repository it points at") {
      sandbox { root =>
        val real = root.resolve("histos")
        val link = root.resolve("link")
        for
          _ <- ZIO.attemptBlocking {
            Files.createDirectories(real.resolve(".git"))
            Files.writeString(real.resolve(".git").resolve("config"), histosConfig)
            Files.createSymbolicLink(link, real)
          }.orDie
          found <- OriginRepo.read(link, Some(root)).either
        yield assertTrue(found == Right(histos))
      }
    },
    test("a workspace symlink that leaves the project is refused") {
      sandbox { root =>
        val project = root.resolve("project")
        val outside = root.resolve("outside")
        val link    = project.resolve("link")
        for
          _ <- ZIO.attemptBlocking {
            Files.createDirectories(project)
            Files.createDirectories(outside.resolve(".git"))
            Files.writeString(
              outside.resolve(".git").resolve("config"),
              origin("https://github.com/early-effect/terret.git", None),
            )
            Files.createSymbolicLink(link, outside)
          }.orDie
          found <- OriginRepo.read(link, Some(project)).either
        yield assertTrue(found == Left(GhError.BadRequest(GhProblem.GitDir)))
      }
    },
    test("a linked worktree uses the common origin") {
      sandbox { root =>
        val project = root.resolve("project")
        worktree(project, project).flatMap { work =>
          act(work, "", GhOp.PrList(5, PrState.Open), read, plant = false).map { (result, calls) =>
            assertTrue(
              result == Right("ok\n"),
              calls.forall(_.lift(2).contains("early-effect/histos")),
              calls.forall(argv => !argv.exists(_.contains("terret"))),
            )
          }
        }
      }
    },
    test("a relocated worktree uses its registered repository only for session commands") {
      sandbox { root =>
        val project      = root.resolve("project")
        val checkoutRoot = root.resolve("checkouts")
        val command      = GhCommand.make(Some(project), Some(checkoutRoot))
        val push         = PushGit.jdk(command, Some(project), Some(checkoutRoot))
        val gitDir       = GhError.BadRequest(GhProblem.GitDir)
        for
          work      <- worktree(project, checkoutRoot)
          workspace <- workspaceOf(work)
          repo      <- push.origin(workspace)
          head      <- push.inspect(workspace)
          commit    <- command.execute(Chunk("git", "rev-parse", "HEAD"), workspace, None)
          unlisted  <- PushGit.jdk(command, Some(project)).origin(workspace).either
          hosted    <- command.executeHost(Chunk("/usr/bin/true"), workspace, None, histos.slug, Map.empty).either
        yield assertTrue(
          repo == histos,
          commit.code == 0,
          head == PushHead.Branch("feature", commit.stdout.trim),
          unlisted == Left(gitDir),
          hosted == Left(gitDir),
        )
      }
    },
    test("a gh child does not keep a global git config") {
      sandbox { root =>
        val workspace = Workspace.from(root.toString)
        workspace match
          case Left(_)    => ZIO.succeed(assertTrue(false))
          case Right(dir) =>
            for
              global   <- GhCommand.jdk.execute(Chunk("/usr/bin/printenv", "GIT_CONFIG_GLOBAL"), dir, None)
              system   <- GhCommand.jdk.execute(Chunk("/usr/bin/printenv", "GIT_CONFIG_SYSTEM"), dir, None)
              nosystem <- GhCommand.jdk.execute(Chunk("/usr/bin/printenv", "GIT_CONFIG_NOSYSTEM"), dir, None)
            yield assertTrue(
              global.stdout.trim == "/dev/null",
              system.stdout.trim == "/dev/null",
              nosystem.stdout.trim == "1",
              global.code == 0 && system.code == 0 && nosystem.code == 0,
            )
      }
    },
  )

  private val histosConfig: String =
    origin("https://github.com/early-effect/histos.git", Some("git@github.com:early-effect/histos.git")) +
      "[remote \"upstream\"]\n\turl = https://github.com/early-effect/terret.git\n"

  private def origin(fetch: String, push: Option[String]): String =
    val extra = push match
      case Some(url) => s"\tpushurl = $url\n"
      case None      => ""
    s"[remote \"origin\"]\n\turl = $fetch\n$extra"

  private val ghLayer =
    stubbed[GhCommand] >+> ZLayer.fromFunction((command: GhCommand) => PushGit.jdk(command, None)) >+> Gh.layer

  private def sandbox[A](use: Path => ZIO[Any, GhError, A]): ZIO[Any, GhError, A] =
    ZIO.scoped(ZIO.acquireRelease(scratch.orDie)(remove).flatMap(use))

  private def act(
      root: Path,
      text: String,
      op: GhOp,
      access: GhAccess,
      plant: Boolean = true,
  ): ZIO[Any, GhError, (Either[GhError, String], Chunk[Chunk[String]])] =
    val program =
      for
        _ <-
          if plant then plantConfig(root, text)
          else ZIO.unit
        workspace <- workspaceOf(root)
        seen      <- Ref.make(Chunk.empty[Chunk[String]])
        _ <- stub[GhCommand](_.execute(any[Chunk[String]], any[Workspace], any[Option[String]])) { (argv, _, _) =>
          seen.update(_ :+ argv) *> ZIO.succeed(GhOutput(0, "ok\n", ""))
        }
        result <- ZIO.serviceWithZIO[Gh](_.perform(op, workspace, access)).either
        calls  <- seen.get
      yield (result, calls)
    program.provide(ghLayer)

  private def pushed(
      root: Path,
      text: String,
  ): ZIO[Any, GhError, (Either[GhError, PushResult], Chunk[PushInvoke], Chunk[String])] =
    for
      sent   <- Ref.make(Chunk.empty[PushInvoke])
      hosts  <- Ref.make(Chunk.empty[String])
      result <- pushOnce(root, text, sent, hosts).provide(pushLayer(sent))
    yield result

  private def pushOnce(
      root: Path,
      text: String,
      sent: Ref[Chunk[PushInvoke]],
      hosts: Ref[Chunk[String]],
  ) =
    for
      _         <- plantConfig(root, text)
      workspace <- workspaceOf(root)
      _         <- stub[GhCommand](
        _.executeHost(
          any[Chunk[String]],
          any[Workspace],
          any[Option[String]],
          any[String],
          any[Map[String, String]],
        )
      ) { (_, _, _, repo, _) =>
        hosts.update(_ :+ repo) *> ZIO.succeed(GhOutput(0, branchJson, ""))
      }
      result <- ZIO.serviceWithZIO[Gh](_.push(workspace, write)).either
      calls  <- sent.get
      seen   <- hosts.get
    yield (result, calls, seen)

  private def pushLayer(sent: Ref[Chunk[PushInvoke]]) =
    stubbed[GhCommand] >+> ZLayer.fromFunction((command: GhCommand) =>
      new Capture(PushGit.jdk(command, None), sent): PushGit
    ) >+> Gh.layer

  private def plantConfig(root: Path, text: String): IO[GhError, Unit] =
    ZIO
      .attemptBlocking {
        Files.createDirectories(root.resolve(".git"))
        Files.writeString(root.resolve(".git").resolve("config"), text, StandardCharsets.UTF_8)
        ()
      }
      .refineToOrDie[java.io.IOException]
      .mapError(_ => GhError.BadRequest(GhProblem.GitDir))

  private def workspaceOf(root: Path): IO[GhError, Workspace] =
    ZIO.fromEither(Workspace.from(root.toString)).mapError(_ => GhError.BadRequest(GhProblem.GitDir))

  private def worktree(project: Path, checkoutRoot: Path): IO[GhError, Path] =
    val main  = project.resolve("main")
    val work  = checkoutRoot.resolve("wt")
    val setup =
      for
        _ <- io(Files.createDirectories(main))
        _ <- io(Files.createDirectories(checkoutRoot))
        _ <- git(main, Chunk("init", "-q"))
        _ <- io(Files.writeString(main.resolve("a.txt"), "a\n", StandardCharsets.UTF_8))
        _ <- git(main, Chunk("add", "a.txt"))
        _ <- git(
          main,
          Chunk(
            "-c",
            "user.name=Russ White",
            "-c",
            "user.email=356303+russwyte@users.noreply.github.com",
            "commit",
            "-q",
            "-m",
            "init",
          ),
        )
        _ <- git(main, Chunk("worktree", "add", "-q", work.toString, "-b", "feature"))
        _ <- git(main, Chunk("config", "remote.origin.url", "https://github.com/early-effect/histos.git"))
        _ <- git(main, Chunk("config", "remote.upstream.url", "https://github.com/early-effect/terret.git"))
      yield work
    setup.mapError(_ => GhError.BadRequest(GhProblem.GitDir))

  private def git(cwd: Path, args: Chunk[String]): IO[String, Unit] =
    ZIO
      .attemptBlockingInterrupt {
        val builder = new ProcessBuilder((Chunk("git", "-C", cwd.toString) ++ args).toList*)
        val env     = builder.environment()
        env.remove("GIT_DIR")
        env.remove("GIT_WORK_TREE")
        env.remove("GIT_COMMON_DIR")
        env.put("GIT_CONFIG_NOSYSTEM", "1")
        env.put("GIT_CONFIG_SYSTEM", "/dev/null")
        env.put("GIT_CONFIG_GLOBAL", "/dev/null")
        builder.redirectError(ProcessBuilder.Redirect.DISCARD)
        val process = builder.start()
        val code    = process.waitFor()
        process.destroy()
        if code == 0 then Right(()) else Left("git")
      }
      .refineToOrDie[java.io.IOException]
      .mapError(_ => "git")
      .flatMap(ZIO.fromEither)

  private def io(body: => Unit): IO[String, Unit] =
    ZIO.attemptBlocking(body).refineToOrDie[java.io.IOException].mapError(_ => "io")

  private def scratch =
    ZIO
      .attemptBlocking {
        val base = Path.of("target").toAbsolutePath
        Files.createDirectories(base)
        Files.createTempDirectory(base, "session-repo")
      }
      .refineToOrDie[java.io.IOException]

  private def remove(root: Path): zio.UIO[Unit] =
    delete(root).orDie

  private def delete(path: Path): IO[java.io.IOException, Unit] =
    blocking(Files.isSymbolicLink(path)).flatMap {
      case true  => blocking(Files.deleteIfExists(path)).unit
      case false =>
        blocking(Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS)).flatMap {
          case false => blocking(Files.deleteIfExists(path)).unit
          case true  =>
            ZIO.acquireReleaseWith(blocking(Files.list(path)))(stream => ZIO.succeed(stream.close())) { stream =>
              blocking(Chunk.from(stream.iterator.asScala)).flatMap(kids => ZIO.foreachDiscard(kids)(delete))
            } *> blocking(Files.deleteIfExists(path)).unit
        }
    }

  private def blocking[A](body: => A): IO[java.io.IOException, A] =
    ZIO.attemptBlocking(body).refineToOrDie[java.io.IOException]

  private final class Capture(git: PushGit, sent: Ref[Chunk[PushInvoke]]) extends PushGit:
    def origin(workspace: Workspace): IO[GhError, GhCoordinates] =
      git.origin(workspace)

    def inspect(workspace: Workspace): IO[GhError, PushHead] =
      ZIO.succeed(PushHead.Branch("feature", sha))

    def repository(workspace: Workspace): IO[GhError, PushRepo] =
      git.repository(workspace)

    def remote(workspace: Workspace, repo: PushRepo, branch: String): IO[GhError, GhJson.RemoteBranch] =
      ZIO.succeed(GhJson.RemoteBranch(false, None))

    def isAncestor(
        workspace: Workspace,
        repo: PushRepo,
        branch: String,
        ancestor: String,
        descendant: String,
    ): IO[GhError, Boolean] =
      ZIO.succeed(true)

    def send(workspace: Workspace, branch: String, sha: String, invoke: PushInvoke): IO[GhError, Unit] =
      sent.update(_ :+ invoke)
  end Capture
end SessionRepoSpec
