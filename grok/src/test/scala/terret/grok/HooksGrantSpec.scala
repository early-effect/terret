package terret.grok

import zio.durationInt
import zio.test.*
import zio.{Chunk, ZIO}

import java.io.IOException
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}

object HooksGrantSpec extends ZIOSpecDefault:
  def spec = suite("git hooks grant")(
    test("a real hooks directory is readable and not writable, and .config is not granted") {
      withHome { home =>
        for
          tree <- directories(home)
          got  <- HooksGrant.decide(home)
        yield
          val lines      = render(got, writable = true).split('\n')
          val readHooks  = readSub(got.text)
          val writeHooks = writeSub(got.text)
          val readConfig = readSub(tree.config.toString)
          val readOther  = readSub(tree.otherDir.toString)
          val metaConfig = meta(tree.config.toString)
          assertTrue(
            got.text == tree.hooks.toString,
            lines.contains(readHooks),
            !lines.contains(writeHooks),
            !lines.contains(readConfig),
          ) && assertTrue(
            !lines.contains(readOther),
            lines.contains(metaConfig),
            !render(got, writable = false).split('\n').contains(writeHooks),
          )
      }
    },
    test("a missing hooks directory is absent") {
      withHome { home =>
        HooksGrant.decide(home).either.map(got => assertTrue(got == Left(HooksRefuse.Absent)))
      }
    },
    test("a relative home is a bad path") {
      HooksGrant.decide(Path.of("relative-home")).either.map(got => assertTrue(got == Left(HooksRefuse.BadPath)))
    },
    test("a file at the hooks path is not a directory") {
      withHome { home =>
        TestHome.lay {
          Files.createDirectories(home.resolve(".config"))
          Files.writeString(hooks(home), "x")
        } *> refused(home, HooksRefuse.NotDirectory)
      }
    },
    test("a symlink to another directory inside home is not granted") {
      withHome { home =>
        TestHome.lay {
          val elsewhere = Files.createDirectories(home.resolve("elsewhere"))
          Files.createDirectories(home.resolve(".config"))
          Files.createSymbolicLink(hooks(home), elsewhere)
        } *> refused(home, HooksRefuse.Moved)
      }
    },
    test("a symlink to / is outside") {
      withHome { home =>
        TestHome.lay {
          Files.createDirectories(home.resolve(".config"))
          Files.createSymbolicLink(hooks(home), Path.of("/"))
        } *> refused(home, HooksRefuse.Outside)
      }
    },
    test("a symlinked .config is not granted") {
      withHome { home =>
        TestHome.lay {
          val elsewhere = Files.createDirectories(home.resolve("elsewhere").resolve("early-effect-githooks"))
          Files.createSymbolicLink(home.resolve(".config"), elsewhere.getParent)
        } *> refused(home, HooksRefuse.Moved)
      }
    },
    test("a dangling hooks symlink is dangling") {
      withHome { home =>
        TestHome.lay {
          Files.createDirectories(home.resolve(".config"))
          Files.createSymbolicLink(hooks(home), Path.of("missing"))
        } *> refused(home, HooksRefuse.Dangling)
      }
    },
    suite("macos sandbox")(
      test("a hook file can be read and executed, a write is denied, and a sibling under .config is denied") {
        withHome[SandboxError, TestResult] { home =>
          ZIO.scoped {
            ShellSandbox.make(home).flatMap { sandbox =>
              for
                tree <- hookTree(home)
                bounds = ShellBounds(tree.work, Chunk(tree.work), Chunk(tree.work), network = false, writable = true)
                text    <- sandbox.profile(bounds)
                read    <- sandbox.run(Chunk("/bin/cat", tree.hook.toString), bounds)
                ran     <- sandbox.run(Chunk(tree.hook.toString), bounds)
                wrote   <- sandbox.run(overwrite(tree.hook), bounds)
                body    <- ZIO.attemptBlocking(Files.readString(tree.hook)).orDie
                sibling <- sandbox.run(Chunk("/bin/cat", tree.other.toString), bounds)
                linked  <- sandbox.run(Chunk("/bin/cat", tree.leak.toString), bounds)
                fresh   <- sandbox.run(Chunk("/usr/bin/touch", tree.planted.toString), bounds)
                planted <- ZIO.attemptBlocking(Files.exists(tree.planted)).orDie
              yield
                val lines      = text.split('\n')
                val readHooks  = readSub(tree.hooks.toString)
                val writeHooks = writeSub(tree.hooks.toString)
                val readConfig = readSub(tree.config.toString)
                val readOther  = readSub(tree.otherDir.toString)
                assertTrue(
                  read.code == 0,
                  read.stdout.contains("printf ok"),
                  ran.code == 0,
                  ran.stdout == "ok",
                ) && assertTrue(
                  TestHome.denied(wrote, tree.hook),
                  body.contains("printf ok"),
                  !body.contains("pwned"),
                  TestHome.denied(sibling, tree.other),
                ) && assertTrue(
                  !sibling.stdout.contains("secret"),
                  TestHome.denied(linked, tree.leak),
                  !linked.stdout.contains("secret"),
                  TestHome.denied(fresh, tree.planted),
                ) && assertTrue(
                  !planted,
                  lines.contains(readHooks),
                  !lines.contains(writeHooks),
                  !lines.contains(readConfig),
                ) && assertTrue(!lines.contains(readOther), lines.contains("(allow process*)"))
            }
          }
        }
      } @@ TestAspect.timeout(30.seconds)
    ).when(macPresent),
  )

  private val macPresent: Boolean =
    val binary = ShellSandbox.available
    val apply  = binary && applies
    if !binary then System.err.println("SKIP macos sandbox: sandbox-exec is missing")
    else if !apply then System.err.println("SKIP macos sandbox: sandbox_apply is not permitted")
    apply

  /** This session's seatbelt can refuse `sandbox_apply`. The kernel case runs only where a profile can be applied. */
  private def applies: Boolean =
    try
      val profile = "(version 1)\n(allow default)\n"
      val process = new ProcessBuilder("/usr/bin/sandbox-exec", "-p", profile, "/bin/echo", "ok").start()
      val code    = process.waitFor()
      process.getInputStream.close()
      process.getErrorStream.close()
      code == 0
    catch case _: IOException | _: SecurityException => false

  private final case class Laid(hooks: Path, config: Path, otherDir: Path)

  private final case class HookTree(
      work: Path,
      hooks: Path,
      config: Path,
      hook: Path,
      otherDir: Path,
      other: Path,
      leak: Path,
      planted: Path,
  )

  private def refused(home: Path, why: HooksRefuse) =
    HooksGrant.decide(home).either.map(got => assertTrue(got == Left(why)))

  private def render(hooks: AbsPath, writable: Boolean): String =
    SeatbeltProfile.render(
      ShellSandbox.policyOf(
        Chunk.empty,
        Chunk.empty,
        hooks,
        network = false,
        writable = writable,
        jdk = None,
        sbt = None,
        caches = Chunk.empty,
        temp = None,
        existingSystem = _ => None,
        hooks = Some(hooks),
      )
    )

  private def readSub(path: String): String =
    s"(allow file-read* (subpath \"$path\"))"

  private def writeSub(path: String): String =
    s"(allow file-write* (subpath \"$path\"))"

  private def meta(path: String): String =
    s"(allow file-read-metadata (literal \"$path\"))"

  private def overwrite(path: Path) =
    Chunk("/bin/sh", "-c", "printf pwned > \"$1\"", "sh", path.toString)

  private def directories(home: Path): ZIO[Any, Nothing, Laid] =
    ZIO.attemptBlocking {
      val config = Files.createDirectories(home.resolve(".config"))
      val dir    = Files.createDirectories(hooks(home)).toRealPath()
      val other  = Files.createDirectories(config.resolve("other"))
      Laid(dir, config.toRealPath(), other.toRealPath())
    }.orDie

  private def hookTree(home: Path): ZIO[Any, Nothing, HookTree] =
    ZIO.attemptBlocking {
      val config = Files.createDirectories(home.resolve(".config")).toRealPath()
      val dir    = Files.createDirectories(hooks(home)).toRealPath()
      val nested = Files.createDirectories(dir.resolve("commit-only"))
      val hook   = nested.resolve("commit-msg")
      Files.writeString(hook, "#!/bin/sh\nprintf ok\n")
      Files.setPosixFilePermissions(hook, PosixFilePermissions.fromString("rwxr-xr-x"))
      val otherDir = Files.createDirectories(config.resolve("other")).toRealPath()
      val other    = otherDir.resolve("secret")
      Files.writeString(other, "secret")
      val leak = dir.resolve("leak")
      Files.createSymbolicLink(leak, other)
      val work    = Files.createDirectories(home.resolve("work")).toRealPath()
      val planted = dir.resolve("planted")
      HookTree(work, dir, config, hook, otherDir, other, leak, planted)
    }.orDie

  private def hooks(home: Path): Path =
    home.resolve(".config").resolve("early-effect-githooks")

  private def withHome[E, A](use: Path => ZIO[Any, E, A]): ZIO[Any, E | IOException, A] =
    ZIO.scoped {
      ZIO.acquireRelease(TestHome.scratch("hooks-grant"))(TestHome.delete).flatMap(use)
    }
end HooksGrantSpec
