package terret.git

import terret.config.TerretConfig
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.permission.PermissionPolicy
import terret.workspace.Workspace
import terret.Terret
import zio.test.*
import zio.{Chunk, IO, ZIO}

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
          SessionWorktree.open(Some(root), repo, WorktreeRequest(name, "main")).either
        }
        bases <- ZIO.foreach(bad) { name =>
          SessionWorktree.open(Some(root), repo, WorktreeRequest("feature", name)).either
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
          SessionWorktree.open(None, Path.of("/work/demo"), WorktreeRequest(name, "main")).either
        }
        head <- SessionWorktree.open(None, Path.of("/work/demo"), WorktreeRequest("HEAD", "main")).either
      yield assertTrue(got.forall(_ == Left(WorktreeError.Protected)), head == Left(WorktreeError.BadBranch))
    },
    test("an unset root is refused for a legal branch") {
      SessionWorktree
        .open(None, Path.of("/work/demo"), WorktreeRequest("feature", "main"))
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
      env.put("PATH", "/usr/bin")
      SessionWorktree.scrub(env)
      assertTrue(
        Option(env.get("GIT_DIR")).isEmpty,
        Option(env.get("GIT_WORK_TREE")).isEmpty,
        Option(env.get("GIT_CONFIG_PARAMETERS")).isEmpty,
        Option(env.get("GIT_CONFIG_KEY_0")).isEmpty,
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
          _    <- io(Files.createDirectories(root))
          repo <- demo(scratch.resolve("elsewhere"))
          got  <- SessionWorktree.open(Some(root), repo, WorktreeRequest("feature", "main")).either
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
          got <- SessionWorktree.open(Some(root), root.resolve("link"), WorktreeRequest("feature", "main")).either
        yield assertTrue(got == Left(WorktreeError.Escaped))
      }
    },
    test("a destination symlink is refused and the target is not written") {
      withRoot { scratch =>
        val root = scratch.resolve("root")
        for
          repo    <- demo(root)
          outside <- io {
            val dir = scratch.resolve("outside")
            Files.createDirectories(dir)
            Files.createSymbolicLink(root.resolve("demo-feature"), dir)
            dir
          }
          got <- SessionWorktree.open(Some(root), repo, WorktreeRequest("feature", "main")).either
          git <- io(Files.exists(outside.resolve(".git"), LinkOption.NOFOLLOW_LINKS))
        yield assertTrue(got == Left(WorktreeError.Escaped), !git)
      }
    },
    test("the default branch is refused and a new branch is added beside the repository") {
      withRoot { scratch =>
        val root = scratch.resolve("root")
        for
          repo      <- demo(root)
          _         <- git(repo, Chunk("branch", "-M", "trunk"))
          defaulted <- SessionWorktree.open(Some(root), repo, WorktreeRequest("trunk", "trunk")).either
          literal   <- SessionWorktree.open(Some(root), repo, WorktreeRequest("main", "trunk")).either
          opened    <- SessionWorktree.open(Some(root), repo, WorktreeRequest("feature", "trunk"))
          again     <- SessionWorktree.open(Some(root), repo, WorktreeRequest("feature", "trunk"))
          text      <- io(Files.readString(opened.resolve("a.txt")))
          feature   <- git(opened, Chunk("symbolic-ref", "--short", "HEAD"))
          trunk     <- git(repo, Chunk("symbolic-ref", "--short", "HEAD"))
          listed    <- git(repo, Chunk("worktree", "list", "--porcelain"))
          located   <- GitLayout.locate(opened, Some(root))
          common    <- io(repo.resolve(".git").toRealPath())
        yield
          val hits = listed.split("\n").count(_ == "branch refs/heads/feature")
          assertTrue(
            defaulted == Left(WorktreeError.Protected),
            literal == Left(WorktreeError.Protected),
            opened == root.resolve("demo-feature"),
            again == opened,
            text == "a\n",
            feature.trim == "feature",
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
          repo <- demo(root)
          _    <- git(repo, Chunk("branch", "feature"))
          got  <- SessionWorktree.open(Some(root), repo, WorktreeRequest("feature", "main")).either
          made <- io(Files.exists(root.resolve("demo-feature"), LinkOption.NOFOLLOW_LINKS))
        yield assertTrue(got == Left(WorktreeError.BranchTaken), !made)
      }
    },
    test("an existing path that is not that worktree is refused") {
      withRoot { scratch =>
        val root = scratch.resolve("root")
        val dest = root.resolve("demo-feature")
        for
          repo <- demo(root)
          _    <- io(Files.createDirectories(dest))
          got  <- SessionWorktree.open(Some(root), repo, WorktreeRequest("feature", "main")).either
          git  <- io(Files.exists(dest.resolve(".git"), LinkOption.NOFOLLOW_LINKS))
        yield assertTrue(got == Left(WorktreeError.Occupied), !git)
      }
    },
    test("a worktree that already has the branch is reused") {
      withRoot { scratch =>
        val root = scratch.resolve("root")
        for
          repo   <- demo(root)
          custom <- io(root.resolve("custom"))
          _      <- git(repo, Chunk("worktree", "add", "-q", custom.toString, "-b", "feature"))
          opened <- SessionWorktree.open(Some(root), repo, WorktreeRequest("feature", "main"))
        yield assertTrue(opened == custom)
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
          _        <- git(repo, Chunk("config", "alias.rev-parse", "status"))
          _        <- git(repo, Chunk("config", "alias.worktree", "status"))
          opened   <- SessionWorktree.open(Some(root), repo, WorktreeRequest("feature", "main"))
          repoHook <- io(Files.exists(repo.resolve("hook-ran")))
          workHook <- io(Files.exists(opened.resolve("hook-ran")))
        yield assertTrue(opened == root.resolve("demo-feature"), !repoHook, !workHook)
      }
    },
    test("open confines the session to the new worktree") {
      withRoot { scratch =>
        val root = scratch.resolve("root")
        for
          repo    <- demo(root)
          space   <- workspace(repo)
          allowed <- workspace(root)
          session <- ZIO.scoped {
            for
              memory <- InMemory.make(Script.echo)
              terret <- Terret.make(memory, TerretConfig(PermissionPolicy.Closed, Some(allowed)), Hooks.identity)
              opened <- terret.open(space, worktree = Some(WorktreeRequest("fix/sandbox", "main")))
            yield opened
          }
        yield assertTrue(session.workspace.path == root.resolve("demo-fix-sandbox"))
      }
    },
  )

  private def withRoot[A](use: Path => ZIO[Any, Any, A]): ZIO[Any, Any, A] =
    ZIO.scoped(ZIO.acquireRelease(scratch)(remove).flatMap(use))

  private def scratch: IO[IOException, Path] =
    ZIO
      .attemptBlocking {
        val base = Path.of("target").toAbsolutePath
        Files.createDirectories(base)
        Files.createTempDirectory(base, "session-worktree").toRealPath()
      }
      .refineToOrDie[IOException]

  private def demo(parent: Path): IO[Any, Path] =
    val repo = parent.resolve("demo")
    for
      _ <- io(Files.createDirectories(repo))
      _ <- git(repo, Chunk("init", "-q", "-b", "main"))
      _ <- git(repo, Chunk("config", "user.email", "t@example.com"))
      _ <- git(repo, Chunk("config", "user.name", "t"))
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
        val builder = new ProcessBuilder((Chunk("git", "-C", cwd.toString) ++ args).toList*)
        val env     = builder.environment()
        env.put("GIT_CONFIG_NOSYSTEM", "1")
        env.put("GIT_CONFIG_SYSTEM", "/dev/null")
        env.put("GIT_CONFIG_GLOBAL", "/dev/null")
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
