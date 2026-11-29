package terret.grok

import terret.proc.{DirTree, WritableTmp}
import zio.{Console, UIO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** Absolute real scratch directory. `decide` refuses a relative home. */
object TestHome:
  /** The outer seatbelt refused `sandbox-exec` before the profile applied. */
  val NestedRefused: String = "nested sandbox-exec refused the profile (sandbox_apply)"

  def prepare(): Unit = WritableTmp.install()

  def scratch(prefix: String): ZIO[Any, IOException, Path] =
    ZIO
      .attemptBlocking {
        val base = Path.of("target").toAbsolutePath
        Files.createDirectories(base)
        val made = Files.createTempDirectory(base, prefix)
        made.toRealPath()
      }
      .refineToOrDie[IOException]

  def delete(root: Path): ZIO[Any, Nothing, Unit] =
    ZIO.attemptBlocking(remove(root)).orDie

  def lay(prepare: => Unit): ZIO[Any, Nothing, Unit] =
    ZIO.attemptBlocking(prepare).orDie

  def nestedBlocked(out: SandboxOutput): Boolean =
    out.stderr.contains("sandbox_apply") || out.stdout.contains("sandbox_apply")

  /** The confined command was refused on `path`. `sandbox_apply` is the outer seatbelt, not this grant. */
  def denied(out: SandboxOutput, path: Path): Boolean =
    val text = out.stdout + "\n" + out.stderr
    out.code != 0 &&
    !nestedBlocked(out) &&
    text.contains(path.toString) &&
    (text.contains("Operation not permitted") || text.contains("deny("))

  /** True only when a nested `sandbox-exec` applies a profile. Otherwise the caller ignores the suite. */
  def open: UIO[Boolean] =
    val present = ShellSandbox.available
    ShellSandbox.skipReason(present) match
      case Some(reason) => skip(reason).as(false)
      case None         =>
        applied.flatMap { ok =>
          if ok then ZIO.succeed(true) else skip(NestedRefused).as(false)
        }

  private def skip(reason: String): UIO[Unit] =
    Console.printLineError(s"SKIP macos sandbox: $reason").orDie

  private def applied: UIO[Boolean] =
    ZIO
      .attemptBlocking {
        val profile = "(version 1)\n(allow default)\n"
        val builder = new ProcessBuilder("/usr/bin/sandbox-exec", "-p", profile, "--", "/usr/bin/true")
        builder.redirectErrorStream(true)
        val process = builder.start()
        val text    = new String(process.getInputStream.readNBytes(4096), StandardCharsets.UTF_8)
        val code    = process.waitFor()
        code == 0 && !text.contains("sandbox_apply")
      }
      .orElseSucceed(false)

  def remove(path: Path): Unit =
    DirTree.remove(path)
end TestHome
