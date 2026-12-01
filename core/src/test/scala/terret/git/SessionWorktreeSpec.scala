package terret.git

import terret.config.TerretConfig
import terret.error.TerretError
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.permission.PermissionPolicy
import terret.prompt.Prompt
import terret.session.SessionIndex
import terret.workspace.Workspace
import terret.Terret
import zio.stream.ZStream
import zio.test.*
import zio.{Chunk, IO, Promise, Scope, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, LinkOption, Path, attribute as attr}
import scala.jdk.CollectionConverters.*

object SessionWorktreeSpec extends ZIOSpecDefault:
  def spec = suite("session worktree")(
    test("a branch or base that is not a ref is refused") {
      val root = Path.of("/work")
      val repo = root.resolve("demo")
      val bad  = Chunk("-rf", "..", "feature/../main", "feat ure", "HEAD", "@", "a.lock", "a//b", "/heads", "a\nb")
      for
        branches <- ZIO.foreach(bad) { name =>
          SessionWorktree.open(Some(root), WorktreeRoot.default, repo, WorktreeRequest(name, "main")).either
        }
        bases <- ZIO.foreach(bad) { name =>
          SessionWorktree.open(Some(root), WorktreeRoot.default, repo, WorktreeRequest("feature", name)).either
        }
      yield assertTrue(
        branches.forall(_ == Left(WorktreeError.BadBranch)),
        bases.forall(_ == Left(WorktreeError.BadBase)),
      )
    },
    test("main, master, and HEAD are refused before git runs") {
      val names = Chunk("main", "master", "Main", "head")
      for
        got <- ZIO.foreach(names) { name =>
          SessionWorktree.open(None, WorktreeRoot.default, Path.of("/work/demo"), WorktreeRequest(name, "main")).either
        }
        head <- SessionWorktree
          .open(None, WorktreeRoot.default, Path.of("/work/demo"), WorktreeRequest("HEAD", "main"))
          .either
      yield assertTrue(got.forall(_ == Left(WorktreeError.Protected)), head == Left(WorktreeError.BadBranch))
    },
    test("an unset root is refused for a legal branch") {
      SessionWorktree
        .open(None, WorktreeRoot.default, Path.of("/work/demo"), WorktreeRequest("feature", "main"))
        .either
        .map(got => assertTrue(got == Left(WorktreeError.NoRoot)))
    },
    test("git location variables are cleared and the null config is pinned") {
      val env = new java.util.HashMap[String, String]
      env.put("GIT_DIR", "/evil")
      env.put("GIT_WORK_TREE", "/evil")
      env.put("GIT_CONFIG_PARAMETERS", "x")
      env.put("GIT_CONFIG_COUNT", "1")
      env.put("GIT_CONFIG_KEY_0", "alias.worktree")
      env.put("GIT_EXEC_PATH", "/evil")
      env.put("HOME", "/evil")
      env.put("DYLD_INSERT_LIBRARIES", "/evil")
      env.put("SSH_AUTH_SOCK", "/evil")
      env.put("PATH", "/usr/bin")
      SessionWorktree.scrub(env)
      assertTrue(
        Option(env.get("GIT_DIR")).isEmpty,
        Option(env.get("GIT_WORK_TREE")).isEmpty,
        Option(env.get("GIT_CONFIG_PARAMETERS")).isEmpty,
        Option(env.get("GIT_CONFIG_KEY_0")).isEmpty,
        Option(env.get("GIT_EXEC_PATH")).isEmpty,
        Option(env.get("HOME")).isEmpty,
        Option(env.get("DYLD_INSERT_LIBRARIES")).isEmpty,
        Option(env.get("SSH_AUTH_SOCK")).isEmpty,
        env.get("GIT_CONFIG_NOSYSTEM") == "1",
        env.get("GIT_CONFIG_GLOBAL") == "/dev/null",
        env.get("GIT_CONFIG_SYSTEM") == "/dev/null",
        env.get("PATH") == "/usr/bin",
      )
    },
    test("a repository outside the root is refused") {
      withRoot { scratch =>
        val root = scratch.resolve("root")
        for
          _         <- io(Files.createDirectories(root))
          repo      <- demo(scratch.resolve("elsewhere"))
          checkouts <- checkout(scratch)
          got       <- SessionWorktree.open(Some(root), checkouts, repo, WorktreeRequest("feature", "main")).either
        yield assertTrue(got == Left(WorktreeError.Escaped))
      }
    },
    test("a symlinked repository that leaves the root is refused") {
      withRoot { scratch =>
        val root = scratch.resolve("root")
        for
          repo <- demo(scratch.resolve("outside"))
          _    <- io {
            Files.createDirectories(root)
            Files.createSymbolicLink(root.resolve("link"), repo)
          }
          checkouts <- checkout(scratch)
          got       <- SessionWorktree
            .open(Some(root), checkouts, root.resolve("link"), WorktreeRequest("feature", "main"))
            .either
        yield assertTrue(got == Left(WorktreeError.Escaped))
      }
    },
    test("a symlink in the checkout bucket is refused without writing outside the root") {
      withRoot { scratch =>
        val root = scratch.resolve("root")
        for
          repo      <- demo(root)
          checkouts <- checkout(scratch)
          outside   <- io {
            val dir = scratch.resolve("outside")
            Files.createDirectories(dir)
            Files.createDirectories(checkouts.path)
            Files.createSymbolicLink(checkouts.path.resolve("demo"), dir)
            dir
          }
          got  <- SessionWorktree.open(Some(root), checkouts, repo, WorktreeRequest("feature", "main")).either
          made <- io(Files.exists(outside.resolve("feature"), LinkOption.NOFOLLOW_LINKS))
        yield assertTrue(got == Left(WorktreeError.Escaped), !made)
      }
    },
    test("the default branch is refused and a new branch uses the managed repository bucket") {
      withRoot { scratch =>
        val root = scratch.resolve("root")
        for
          repo      <- demo(root)
          checkouts <- checkout(scratch)
          _         <- git(repo, Chunk("branch", "-M", "trunk"))
          defaulted <- SessionWorktree.open(Some(root), checkouts, repo, WorktreeRequest("trunk", "trunk")).either
          literal   <- SessionWorktree.open(Some(root), checkouts, repo, WorktreeRequest("main", "trunk")).either
          opened    <- SessionWorktree.open(Some(root), checkouts, repo, WorktreeRequest("fix/feature", "trunk"))
          again     <- SessionWorktree.open(Some(root), checkouts, repo, WorktreeRequest("fix/feature", "trunk"))
          managed   <- SessionWorktree.managed(root, checkouts, opened)
          text      <- io(Files.readString(opened.resolve("a.txt")))
          feature   <- git(opened, Chunk("symbolic-ref", "--short", "HEAD"))
          trunk     <- git(repo, Chunk("symbolic-ref", "--short", "HEAD"))
          listed    <- git(repo, Chunk("worktree", "list", "--porcelain"))
          located   <- GitLayout.locate(opened, Some(root), Some(checkouts.path))
          common    <- io(repo.resolve(".git").toRealPath())
        yield
          val hits = listed.split("\n").count(_ == "branch refs/heads/fix/feature")
          assertTrue(
            defaulted == Left(WorktreeError.Protected),
            literal == Left(WorktreeError.Protected),
            checkouts.path.getFileName == Path.of("terret-worktrees"),
            WorktreeRoot.default.path == Path
              .of(System.getProperty("java.io.tmpdir"))
              .toAbsolutePath
              .normalize
              .resolve("terret-worktrees"),
            opened == checkouts.path.resolve("demo/fix-feature"),
            again == opened,
            managed == opened,
            text == "a\n",
            feature.trim == "fix/feature",
            trunk.trim == "trunk",
            hits == 1,
            located.map(_.common) == Some(common),
            located.exists(_.admin.toString.contains("/worktrees/")),
          )
      }
    },
    test("an existing branch that is not a worktree is refused") {
      withRoot { scratch =>
        val root = scratch.resolve("root")
        for
          repo      <- demo(root)
          _         <- git(repo, Chunk("branch", "feature"))
          checkouts <- checkout(scratch)
          got       <- SessionWorktree.open(Some(root), checkouts, repo, WorktreeRequest("feature", "main")).either
          made      <- io(Files.exists(checkouts.path, LinkOption.NOFOLLOW_LINKS))
        yield assertTrue(got == Left(WorktreeError.BranchTaken), !made)
      }
    },
    test("an existing path that is not that worktree is refused") {
      withRoot { scratch =>
        val root = scratch.resolve("root")
        for
          repo      <- demo(root)
          checkouts <- checkout(scratch)
          dest = checkouts.path.resolve("demo/feature")
          _   <- io(Files.createDirectories(dest))
          got <- SessionWorktree.open(Some(root), checkouts, repo, WorktreeRequest("feature", "main")).either
          git <- io(Files.exists(dest.resolve(".git"), LinkOption.NOFOLLOW_LINKS))
        yield assertTrue(got == Left(WorktreeError.Occupied), !git)
      }
    },
    test("reuse follows the registered path only inside the custom checkout root") {
      withRoot { scratch =>
        val root = scratch.resolve("root")
        for
          repo      <- demo(root)
          checkouts <- checkout(scratch, "my checkouts")
          custom = checkouts.path.resolve("renamed tree")
          legacy = root.resolve("demo-legacy")
          _       <- git(repo, Chunk("worktree", "add", "-q", custom.toString, "-b", "feature"))
          _       <- git(repo, Chunk("worktree", "add", "-q", legacy.toString, "-b", "legacy"))
          opened  <- SessionWorktree.open(Some(root), checkouts, repo, WorktreeRequest("feature", "main"))
          refused <- SessionWorktree.open(Some(root), checkouts, repo, WorktreeRequest("legacy", "main")).either
        yield assertTrue(opened == custom, refused == Left(WorktreeError.Escaped))
      }
    },
    test("a repository hook and a worktree alias do not run") {
      withRoot { scratch =>
        val root = scratch.resolve("root")
        for
          repo <- demo(root)
          _    <- io {
            val hook = repo.resolve(".git").resolve("hooks").resolve("post-checkout")
            Files.createDirectories(hook.getParent)
            Files.writeString(hook, "#!/bin/sh\necho ran > hook-ran\n")
            Files.setPosixFilePermissions(hook, attr.PosixFilePermissions.fromString("rwx------"))
          }
          _         <- git(repo, Chunk("config", "alias.rev-parse", "status"))
          _         <- git(repo, Chunk("config", "alias.worktree", "status"))
          checkouts <- checkout(scratch)
          opened    <- SessionWorktree.open(Some(root), checkouts, repo, WorktreeRequest("feature", "main"))
          repoHook  <- io(Files.exists(repo.resolve("hook-ran")))
          workHook  <- io(Files.exists(opened.resolve("hook-ran")))
        yield assertTrue(opened == checkouts.path.resolve("demo/feature"), !repoHook, !workHook)
      }
    },
    test("worktree add refuses repository filters and config includes") {
      withRoot { scratch =>
        val project = scratch.resolve("project")
        for
          repo      <- demo(project)
          checkouts <- checkout(scratch)
          _         <- git(repo, Chunk("config", "filter.blocked.smudge", "false"))
          filtered  <- SessionWorktree.open(Some(project), checkouts, repo, WorktreeRequest("filtered", "main")).either
          _         <- git(repo, Chunk("config", "--unset", "filter.blocked.smudge"))
          _         <- git(repo, Chunk("config", "include.path", "unused-config"))
          included  <- SessionWorktree.open(Some(project), checkouts, repo, WorktreeRequest("included", "main")).either
          refs      <- git(repo, Chunk("branch", "--list", "filtered", "included"))
        yield assertTrue(
          filtered == Left(WorktreeError.UnsafeGitConfig),
          included == Left(WorktreeError.UnsafeGitConfig),
          refs.isEmpty,
        )
      }
    },
    test("both removal policies refuse executable worktree config before the guard") {
      withRoot { scratch =>
        val project = scratch.resolve("project")
        for
          repo      <- demo(project)
          checkouts <- checkout(scratch)
          target    <- SessionWorktree.open(Some(project), checkouts, repo, WorktreeRequest("feature", "main"))
          _         <- git(repo, Chunk("config", "extensions.worktreeConfig", "true"))
          _         <- git(target, Chunk("config", "--worktree", "filter.blocked.process", "false"))
          refused   <- ZIO.foreach(Chunk(WorktreeRemoval.CleanOnly, WorktreeRemoval.Force)) { policy =>
            SessionWorktree
              .remove(Some(project), checkouts, repo, target, policy)(_ => ZIO.fail(WorktreeError.InUse))
              .either
          }
          text <- io(Files.readString(target.resolve("a.txt")))
        yield assertTrue(refused.forall(_ == Left(WorktreeError.UnsafeGitConfig)), text == "a\n")
      }
    },
    test("a missing root is validated without creation and rejects lexical and aliased project overlaps") {
      withRoot { scratch =>
        val project = scratch.resolve("project")
        val alias   = scratch.resolve("project-alias")
        for
          _        <- io(Files.createDirectory(project))
          _        <- io(Files.createSymbolicLink(alias, project))
          missing  <- checkout(scratch, "missing/nested")
          nested   <- checkout(scratch, "project/child")
          casePath <- checkout(scratch, "PROJECT/child")
          escaped  <- checkout(scratch, "project-alias/child")
          link     <- checkout(scratch, "project-alias")
          ancestor <- ZIO.fromEither(WorktreeRoot.from(scratch.toString))
          _        <- missing.validate(Some(project))
          got      <- nested.validate(Some(project)).either
          caseUsed <- io(Files.exists(scratch.resolve("PROJECT")))
          cased    <- casePath.validate(Some(project)).either
          through  <- escaped.validate(Some(project)).either
          finalDir <- link.validate(None).either
          above    <- ancestor.validate(Some(project)).either
          exists   <- io(Files.exists(missing.path.getParent))
        yield assertTrue(
          !exists,
          got == Left(WorktreeRootError.OverlapsProject),
          cased == (if caseUsed then Left(WorktreeRootError.OverlapsProject) else Right(())),
          through == Left(WorktreeRootError.OverlapsProject),
          finalDir == Left(WorktreeRootError.SymbolicLink),
          above == Left(WorktreeRootError.OverlapsProject),
          WorktreeRoot.from("/") == Left(WorktreeRootError.BadPath),
          WorktreeRoot.from("relative") == Left(WorktreeRootError.BadPath),
          WorktreeRoot.from(scratch.resolve("../elsewhere").toString) == Left(WorktreeRootError.BadPath),
        )
      }
    },
    test("a root below an aliased ancestor yields the canonical checkout and refuses symlink descendants") {
      withRoot { scratch =>
        val project = scratch.resolve("project")
        val real    = scratch.resolve("real")
        val alias   = scratch.resolve("alias")
        for
          repo      <- demo(project)
          _         <- io(Files.createDirectory(real))
          _         <- io(Files.createSymbolicLink(alias, real))
          checkouts <- checkout(scratch, "alias/custom")
          opened    <- SessionWorktree.open(Some(project), checkouts, repo, WorktreeRequest("feature", "main"))
          through   <- SessionWorktree.managed(project, checkouts, checkouts.path.resolve("demo/feature"))
          _         <- io(Files.createSymbolicLink(checkouts.path.resolve("link"), opened.getParent))
          rejected  <- SessionWorktree.managed(project, checkouts, checkouts.path.resolve("link/feature")).either
        yield assertTrue(
          opened == real.resolve("custom/demo/feature"),
          through == opened,
          rejected == Left(WorktreeError.Escaped),
        )
      }
    },
    test("remove rejects a main checkout and a linked checkout belonging to another repository before the guard") {
      withRoot { scratch =>
        val project = scratch.resolve("project")
        for
          repo      <- demo(project.resolve("first"))
          other     <- demo(project.resolve("second"))
          checkouts <- checkout(scratch)
          target    <- SessionWorktree.open(Some(project), checkouts, other, WorktreeRequest("other", "main"))
          main      <- SessionWorktree
            .remove(Some(project), checkouts, repo, repo, WorktreeRemoval.Force)(_ => ZIO.fail(WorktreeError.Failed))
            .either
          wrong <- SessionWorktree
            .remove(Some(project), checkouts, repo, target, WorktreeRemoval.Force)(_ => ZIO.fail(WorktreeError.Failed))
            .either
          kept <- io(Files.exists(target.resolve("a.txt")))
        yield assertTrue(main == Left(WorktreeError.MainWorktree), wrong == Left(WorktreeError.WrongRepository), kept)
      }
    },
    test("the guard sees the canonical checkout and can veto deletion") {
      withRoot { scratch =>
        val project = scratch.resolve("project")
        for
          repo      <- demo(project)
          checkouts <- checkout(scratch)
          target    <- SessionWorktree.open(Some(project), checkouts, repo, WorktreeRequest("feature", "main"))
          guarded   <- SessionWorktree
            .remove(Some(project), checkouts, repo, target, WorktreeRemoval.Force) { visible =>
              ZIO.fail(if visible == target then WorktreeError.Occupied else WorktreeError.Failed)
            }
            .either
          found   <- SessionWorktree.managed(project, checkouts, target)
          removed <- SessionWorktree.remove(Some(project), checkouts, repo, target, WorktreeRemoval.CleanOnly)(_ =>
            ZIO.unit
          )
          exists <- io(Files.exists(target))
        yield assertTrue(guarded == Left(WorktreeError.Occupied), found == target, removed == target, !exists)
      }
    },
    test("a replacement at the same registered path survives a guard that moves the original checkout") {
      withRoot { scratch =>
        val project = scratch.resolve("project")
        val saved   = scratch.resolve("saved")
        for
          repo      <- demo(project)
          checkouts <- checkout(scratch)
          target    <- SessionWorktree.open(Some(project), checkouts, repo, WorktreeRequest("feature", "main"))
          removed   <- SessionWorktree
            .remove(Some(project), checkouts, repo, target, WorktreeRemoval.Force) { visible =>
              io {
                Files.move(visible, saved)
                Files.createDirectory(visible)
                Files.copy(saved.resolve(".git"), visible.resolve(".git"))
                Files.writeString(visible.resolve("a.txt"), "replacement\n")
              }.mapError(_ => WorktreeError.Failed).unit
            }
            .either
          original    <- io(Files.readString(saved.resolve("a.txt")))
          replacement <- io(Files.readString(target.resolve("a.txt")))
          managed     <- SessionWorktree.managed(project, checkouts, target)
        yield assertTrue(
          removed == Left(WorktreeError.NotManaged),
          original == "a\n",
          replacement == "replacement\n",
          managed == target,
        )
      }
    },
    test("clean-only preserves modified bytes hidden by assume-unchanged or skip-worktree") {
      withRoot { scratch =>
        val project = scratch.resolve("project")
        for
          repo      <- demo(project)
          checkouts <- checkout(scratch)
          results   <- ZIO.foreach(Chunk("assume-unchanged", "skip-worktree")) { flag =>
            for
              target  <- SessionWorktree.open(Some(project), checkouts, repo, WorktreeRequest(flag, "main"))
              _       <- git(target, Chunk("update-index", s"--$flag", "a.txt"))
              _       <- io(Files.writeString(target.resolve("a.txt"), s"modified while $flag\n"))
              status  <- git(target, Chunk("status", "--porcelain"))
              removed <- SessionWorktree
                .remove(Some(project), checkouts, repo, target, WorktreeRemoval.CleanOnly)(_ => ZIO.unit)
                .either
              text <- io(Files.readString(target.resolve("a.txt")))
            yield assertTrue(status.isEmpty, removed == Left(WorktreeError.Dirty), text == s"modified while $flag\n")
          }
        yield results.foldLeft(assertTrue(true))(_ && _)
      }
    },
    test("clean-only refuses ignored files and force respects locks, retains the branch and prunes stale metadata") {
      withRoot { scratch =>
        val project = scratch.resolve("project")
        for
          repo      <- demo(project)
          checkouts <- checkout(scratch)
          target    <- SessionWorktree.open(Some(project), checkouts, repo, WorktreeRequest("feature", "main"))
          stale     <- SessionWorktree.open(Some(project), checkouts, repo, WorktreeRequest("stale", "main"))
          _         <- io(delete(stale))
          _         <- io(Files.writeString(repo.resolve(".git/info/exclude"), "ignored.txt\n"))
          _         <- io(Files.writeString(target.resolve("ignored.txt"), "dirty\n"))
          cleanOnly <- SessionWorktree
            .remove(Some(project), checkouts, repo, target, WorktreeRemoval.CleanOnly)(_ =>
              ZIO.fail(WorktreeError.Occupied)
            )
            .either
          _      <- git(repo, Chunk("worktree", "lock", target.toString))
          locked <- SessionWorktree
            .remove(Some(project), checkouts, repo, target, WorktreeRemoval.Force)(_ =>
              ZIO.fail(WorktreeError.Occupied)
            )
            .either
          _       <- git(repo, Chunk("worktree", "unlock", target.toString))
          removed <- SessionWorktree.remove(Some(project), checkouts, repo, target, WorktreeRemoval.Force)(_ =>
            ZIO.unit
          )
          exists <- io(Files.exists(target))
          rows   <- git(repo, Chunk("worktree", "list", "--porcelain"))
          branch <- git(repo, Chunk("show-ref", "--verify", "refs/heads/feature"))
        yield assertTrue(
          cleanOnly == Left(WorktreeError.Dirty),
          locked == Left(WorktreeError.Locked),
          removed == target,
          !exists,
          !rows.contains(s"worktree $target"),
          !rows.contains(s"worktree $stale"),
          branch.endsWith(" refs/heads/feature\n"),
        )
      }
    },
    test("force preserves another repository's locked checkout nested under the target") {
      withRoot { scratch =>
        val project = scratch.resolve("project")
        for
          repo      <- demo(project.resolve("first"))
          other     <- demo(project.resolve("second"))
          checkouts <- checkout(scratch)
          target    <- SessionWorktree.open(Some(project), checkouts, repo, WorktreeRequest("feature", "main"))
          inner = target.resolve("nested")
          _        <- git(other, Chunk("worktree", "add", "-q", "-b", "inner", "--", inner.toString, "main"))
          _        <- git(other, Chunk("worktree", "lock", inner.toString))
          admitted <- SessionWorktree.managed(project, checkouts, inner).either
          refused  <- SessionWorktree
            .remove(Some(project), checkouts, repo, target, WorktreeRemoval.Force)(_ => ZIO.fail(WorktreeError.Failed))
            .either
          text <- io(Files.readString(inner.resolve("a.txt")))
          rows <- git(other, Chunk("worktree", "list", "--porcelain"))
        yield assertTrue(
          admitted == Left(WorktreeError.NestedCheckout),
          refused == Left(WorktreeError.NestedCheckout),
          text == "a\n",
          rows.contains(s"worktree $inner"),
          rows.linesIterator.contains("locked"),
        )
      }
    },
    test("the default worktree root places the checkout under java.io.tmpdir") {
      withRoot { scratch =>
        val root = scratch.resolve("project")
        val name = scratch.getFileName.toString
        for
          repo    <- demo(root, name)
          source  <- workspace(repo)
          allowed <- workspace(root)
          config = TerretConfig(PermissionPolicy.Closed, Some(allowed))
          memory   <- InMemory.make(Script.echo)
          terret   <- Terret.make(memory, config, Hooks.identity)
          opened   <- terret.open(source, worktree = Some(WorktreeRequest("fix/sandbox", "main")))
          expected <- io(config.worktreeRoot.path.toRealPath().resolve(name).resolve("fix-sandbox"))
          _        <- terret.removeWorktree(source, opened.workspace, WorktreeRemoval.CleanOnly)
          _        <- io(Files.deleteIfExists(expected.getParent))
        yield assertTrue(opened.workspace.path == expected, !opened.workspace.path.startsWith(root))
      }
    },
    test("managed resumes keep the selected path and cleanup retires only idle sessions") {
      withRoot { scratch =>
        val root = scratch.resolve("project")
        ZIO.scoped {
          for
            repo      <- demo(root)
            source    <- workspace(repo)
            allowed   <- workspace(root)
            checkouts <- checkout(scratch)
            config = TerretConfig(PermissionPolicy.Closed, Some(allowed), checkouts)
            index   <- SessionIndex.file(scratch.resolve("state/sessions.json"))
            first   <- InMemory.make(Script.echo)
            initial <- Terret.make(first, config, Hooks.identity, index = index)
            opened  <- initial.open(source, worktree = Some(WorktreeRequest("feature", "main")))
            _       <- initial.shutdown
            started <- Promise.make[Nothing, Unit]
            stop    <- Promise.make[Nothing, Unit]
            harness <- InMemory.make(Script { (id, prompt) =>
              if prompt.text == "hold" then ZStream.fromZIO(started.succeed(()) *> stop.await).drain
              else Script.echo.onPrompt(id, prompt)
            })
            terret  <- Terret.make(harness, config, Hooks.identity, index = index)
            resumed <- terret.open(source, resume = Some(opened.id.value))
            parent  <- workspace(checkouts.path)
            denied  <- terret.open(parent).either
            alias   <- io(Files.createSymbolicLink(root.resolve("alias"), opened.workspace.path))
            through <- workspace(alias).flatMap(terret.open(_).either)
            alternate = opened.workspace.path.resolveSibling("FEATURE")
            insensitive <- io(Files.exists(alternate))
            spelling    <- if insensitive then workspace(alternate) else ZIO.succeed(opened.workspace)
            direct      <- terret.open(spelling)
            ordinary    <- terret.open(source)
            turn        <- terret.run(direct.id, Prompt("hold")).runDrain.forkScoped
            _           <- started.await
            unaffected  <- terret.run(ordinary.id, Prompt("hello")).runCollect
            busy        <- terret.removeWorktree(source, spelling, WorktreeRemoval.Force).either
            _           <- stop.succeed(())
            _           <- turn.join
            dirty = opened.workspace.path.resolve("a.txt")
            _         <- io(Files.writeString(dirty, "changed\n"))
            refused   <- terret.removeWorktree(source, opened.workspace, WorktreeRemoval.CleanOnly).either
            kept      <- terret.status(opened.id)
            removed   <- terret.removeWorktree(source, spelling, WorktreeRemoval.Force)
            _         <- git(repo, Chunk("worktree", "add", "-q", removed.toString, "feature"))
            obsolete  <- terret.open(source, resume = Some(opened.id.value)).either
            oldDirect <- terret.open(source, resume = Some(direct.id.value)).either
            forgotten <- harness.applied(opened.id).either
          yield assertTrue(
            opened.workspace == resumed.workspace,
            direct.workspace == opened.workspace,
            resumed.workspace.path == checkouts.path.resolve("demo/feature"),
            denied == Left(TerretError.WorkspaceDenied(parent, allowed)),
            through.isLeft,
            unaffected.nonEmpty,
            busy == Left(TerretError.Worktree(WorktreeError.InUse)),
            refused == Left(TerretError.Worktree(WorktreeError.Dirty)),
            kept.workspace == opened.workspace,
            removed == opened.workspace.path,
            obsolete == Left(TerretError.BadResume),
            oldDirect == Left(TerretError.BadResume),
            forgotten.isLeft,
          )
        }
      }
    },
  )

  private def withRoot[A](use: Path => ZIO[Scope, Any, A]): ZIO[Any, Any, A] =
    ZIO.scoped(ZIO.acquireRelease(scratch)(remove).flatMap(use))

  private def scratch: IO[IOException, Path] =
    ZIO
      .attemptBlocking {
        val base = Path.of("target").toAbsolutePath
        Files.createDirectories(base)
        Files.createTempDirectory(base, "session-worktree").toRealPath()
      }
      .refineToOrDie[IOException]

  private def checkout(
      scratch: Path,
      name: String = WorktreeRoot.default.path.getFileName.toString,
  ): IO[WorktreeRootError, WorktreeRoot] =
    ZIO.fromEither(WorktreeRoot.from(scratch.resolve(name).toString))

  private def demo(parent: Path, name: String = "demo"): IO[Any, Path] =
    val repo = parent.resolve(name)
    for
      _ <- io(Files.createDirectories(repo))
      _ <- git(repo, Chunk("init", "-q", "-b", "main"))
      _ <- io(Files.writeString(repo.resolve("a.txt"), "a\n"))
      _ <- git(repo, Chunk("add", "a.txt"))
      _ <- git(repo, Chunk("commit", "-q", "-m", "init"))
    yield repo

  private def workspace(path: Path): IO[String, Workspace] =
    ZIO.fromEither(Workspace.from(path.toString)).mapError(_.toString)

  private def git(cwd: Path, args: Chunk[String]): IO[String, String] =
    ZIO.scoped {
      ZIO.acquireRelease(start(cwd, args))(stop).flatMap { process =>
        ZIO
          .attemptBlockingInterrupt {
            val text = new String(process.getInputStream.readNBytes(8192), StandardCharsets.UTF_8)
            if process.waitFor() == 0 then Right(text) else Left("git")
          }
          .refineToOrDie[IOException]
          .mapError(_.getClass.getName)
          .flatMap(ZIO.fromEither)
      }
    }

  private def start(cwd: Path, args: Chunk[String]): IO[String, Process] =
    ZIO
      .attemptBlockingInterrupt {
        val identity = Chunk("-c", "user.name=Russ White", "-c", "user.email=356303+russwyte@users.noreply.github.com")
        val builder  = new ProcessBuilder((Chunk("git", "-C", cwd.toString) ++ identity ++ args).toList*)
        GitCommand.scrub(builder.environment())
        builder.redirectError(ProcessBuilder.Redirect.DISCARD)
        builder.start()
      }
      .refineToOrDie[IOException]
      .mapError(_.getClass.getName)

  private def stop(process: Process): zio.UIO[Unit] =
    ZIO.attemptBlocking(process.destroy()).ignore

  private def io[A](body: => A): IO[IOException, A] =
    ZIO.attemptBlocking(body).refineToOrDie[IOException]

  private def remove(root: Path): zio.UIO[Unit] =
    ZIO.attemptBlocking(delete(root)).orDie

  private def delete(path: Path): Unit =
    if Files.isSymbolicLink(path) then Files.deleteIfExists(path)
    else if Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS) then
      val kids = Files.list(path)
      try Chunk.from(kids.iterator.asScala).foreach(delete)
      finally kids.close()
      Files.deleteIfExists(path)
    else Files.deleteIfExists(path)
end SessionWorktreeSpec
