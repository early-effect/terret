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
                ZIO.fail(GhError.BadRequest(GhProblem.Lookup))
              )
              pushed <- ZIO.serviceWithZIO[Gh](_.push(workspace, write)).either
            yield assertTrue(pushed == Left(GhError.BadRequest(GhProblem.Lookup)))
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
    test("a tampered origin url is ignored") {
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
          workspace <- ZIO.fromEither(Workspace.from(root.toString)).mapError(_ => GhError.BadRequest(GhProblem.GitDir))
          seen      <- zio.Ref.make(Chunk.empty[(Chunk[String], Map[String, String])])
          _         <- stub[GhCommand](
            _.executeIsolated(any[Chunk[String]], any[Workspace], any[Option[String]], any[Map[String, String]])
          ) { (argv, _, _, extra) =>
            seen.update(_ :+ ((argv, extra))) *> ZIO.succeed(GhOutput(0, body, ""))
          }
          command <- ZIO.service[GhCommand]
          found   <- PushGit.jdk(command, None, Some(GhCoordinates("early-effect", "terret"))).repository(workspace)
          calls   <- seen.get
        yield
          val args = calls.map(_._1)
          assertTrue(
            found.https == "https://github.com/early-effect/terret.git",
            calls.forall(_._2.get("GH_REPO").contains("early-effect/terret")),
            args.forall(_.forall(arg => !arg.contains("evil") && !arg.contains("ghp_"))),
            args.forall(!_.contains("view")),
          )
      program.provide(stubbed[GhCommand])
    },
    test("an unset repository is refused before gh runs") {
      parsed match
        case Left(error)      => ZIO.succeed(assertTrue(error == WorkspaceError.Empty))
        case Right(workspace) =>
          val program =
            for
              command <- ZIO.service[GhCommand]
              found   <- PushGit.jdk(command, None, None).repository(workspace).either
            yield assertTrue(found == Left(GhError.BadRequest(GhProblem.Repo)))
          program.provide(stubbed[GhCommand])
    },
    test("the token is absent from the push environment and the result") {
      val dirty = Map(
        "GH_TOKEN"          -> "ghp_Abcdefghij",
        "GITHUB_TOKEN"      -> "ghp_Abcdefghij",
        "PATH"              -> "/usr/bin",
        "GIT_CONFIG_GLOBAL" -> "/tmp/evil",
      )
      val clean  = PushEnv.isolate(dirty, Map("GIT_DIR" -> "/tmp/terret-push"))
      val pinned = PushEnv.pinGh(dirty)
      assertTrue(
        !clean.contains("GH_TOKEN"),
        !clean.contains("GITHUB_TOKEN"),
        clean.get("GIT_CONFIG_GLOBAL").contains("/dev/null"),
        clean.get("GIT_DIR").contains("/tmp/terret-push"),
      ) &&
      assertTrue(
        !clean.values.exists(_.contains("ghp_")),
        pinned.get("GH_HOST").contains("github.com"),
        !pinned.contains("GH_TOKEN"),
        pinned.get("GIT_CONFIG_GLOBAL").contains("/tmp/evil"),
      )
    },
    test("an isolated child does not receive the token env") {
      parsed match
        case Left(error)      => ZIO.succeed(assertTrue(error == WorkspaceError.Empty))
        case Right(workspace) =>
          for
            _    <- ZIO.attemptBlocking(Files.createDirectories(workspace.path)).orDie
            dump <- GhCommand.jdk
              .executeIsolated(Chunk("/usr/bin/env"), workspace, None, Map("GIT_DIR" -> "/tmp/terret-push"))
            text = dump.stdout
            keys = text.split("\n", -1).flatMap(_.split("=", 2).headOption).toSet
          yield assertTrue(
            dump.code == 0,
            !keys.contains("GH_TOKEN"),
            !keys.contains("GITHUB_TOKEN"),
            keys.contains("GIT_CONFIG_GLOBAL") && text.contains("GIT_CONFIG_GLOBAL=/dev/null"),
          )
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
