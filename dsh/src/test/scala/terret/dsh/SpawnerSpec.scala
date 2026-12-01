package terret.dsh

import terret.harness.HarnessFailure
import terret.proc.{ChildEnv, DirTree}
import terret.workspace.Workspace
import zio.test.*
import zio.{Chunk, Scope, UIO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, InvalidPathException, LinkOption, Path}
import java.util.HashMap

object SpawnerSpec extends ZIOSpecDefault:
  private val allowed   = ChildEnv.allowlist(None, None, "/t").keySet
  private val ownerOnly = PosixFilePermissions.fromString("rwx------")

  def spec = suite("dsh spawner")(
    test("a parent JAVA_TOOL_OPTIONS does not enter the dsh environment") {
      ZIO.attemptBlocking {
        val parent = new HashMap[String, String]
        parent.put(ChildEnv.JavaToolOptions, "-Djava.io.tmpdir=/tmp/agent -Xmx1m")
        parent.put(ChildEnv.TmpDir, "/tmp/agent")
        parent.put(ChildEnv.JdkOptions, "-Xmx32m")
        parent.put("HOME", "/Users/someone")
        parent.put(ChildEnv.Path, "/bin")
        val child = ChildEnv.allowlist(Some("/bin"), Some("-Xmx32m"), "/private/dsh")
        ChildEnv.replace(parent, child)
        val jdk  = Option(parent.get(ChildEnv.JdkOptions)).getOrElse("")
        val flag = """-Djava.io.tmpdir="/private/dsh""""
        assertTrue(
          Option(parent.get(ChildEnv.JavaToolOptions)).isEmpty,
          Option(parent.get(ChildEnv.TmpDir)).contains("/private/dsh"),
          Option(parent.get("HOME")).isEmpty,
          jdk.contains("-Xmx32m") && jdk.endsWith(flag),
        )
      }.orDie
    },
    test("a dsh spawn points TMPDIR at its own directory and drops JAVA_TOOL_OPTIONS") {
      writableTemp {
        ZIO.scoped {
          root.flatMap { workspace =>
            child(workspace).flatMap { (code, env) =>
              stat(env.get(ChildEnv.TmpDir)).map { dir =>
                val tmp = env.get(ChildEnv.TmpDir).getOrElse("")
                assertTrue(
                  code == 0 && !env.contains(ChildEnv.JavaToolOptions),
                  env.keySet.subsetOf(allowed),
                  env.get(ChildEnv.Tmp).contains(tmp) && env.get(ChildEnv.Temp).contains(tmp),
                  dir.real && !dir.link && dir.perms,
                )
              }
            }
          }
        }
      }
    },
    test("two dsh spawns get different temp directories") {
      writableTemp {
        val ran =
          ZIO.scoped {
            root.flatMap { workspace =>
              for
                first  <- child(workspace)
                second <- child(workspace)
              yield (first, second)
            }
          }
        ran.flatMap { (first, second) =>
          val dirA = first._2.get(ChildEnv.TmpDir).getOrElse("")
          val dirB = second._2.get(ChildEnv.TmpDir).getOrElse("")
          ZIO.attemptBlocking(gone(dirA) && gone(dirB)).orDie.map { removed =>
            assertTrue(
              first._1 == 0 && second._1 == 0,
              dirA.nonEmpty && dirB.nonEmpty,
              dirA != dirB,
              removed,
            )
          }
        }
      }
    },
  ) @@ TestAspect.sequential

  /** Histos does not pass `JAVA_TOOL_OPTIONS` into the suite, so a refused `java.io.tmpdir` is replaced for the test.
    */
  private def writableTemp[R, E, A](effect: ZIO[R, E, A]): ZIO[R, E, A] =
    ZIO.scoped(ZIO.acquireRelease(pointTmp)(restoreTmp) *> effect)

  private enum TmpPoint:
    case Kept
    case Moved(previous: Option[String])

  private def pointTmp: UIO[TmpPoint] =
    ZIO
      .attemptBlocking {
        val current = Option(System.getProperty("java.io.tmpdir")).filter(_.nonEmpty)
        val parent  = current.fold(Path.of("/tmp"))(Path.of(_))
        (current, parent.resolve("terret-probe-" + System.nanoTime))
      }
      .orDie
      .flatMap { (current, probe) =>
        writable(probe).flatMap {
          case true  => ZIO.succeed(TmpPoint.Kept)
          case false =>
            ZIO.attemptBlocking {
              val base = Path.of("target", "dsh-spawn-tmp").toAbsolutePath.normalize
              Files.createDirectories(base)
              System.setProperty("java.io.tmpdir", base.toString)
              TmpPoint.Moved(current)
            }.orDie
        }
      }

  private def writable(probe: Path): UIO[Boolean] =
    ZIO
      .attemptBlocking {
        Files.createDirectory(probe)
        Files.deleteIfExists(probe)
      }
      .unit
      .refineOrDie { case _: IOException | _: SecurityException | _: InvalidPathException =>
        ()
      }
      .as(true)
      .orElseSucceed(false)

  private def restoreTmp(point: TmpPoint): UIO[Unit] =
    ZIO.attemptBlocking {
      point match
        case TmpPoint.Kept                  => ()
        case TmpPoint.Moved(Some(previous)) => System.setProperty("java.io.tmpdir", previous)
        case TmpPoint.Moved(None)           => System.clearProperty("java.io.tmpdir")
      ()
    }.orDie

  private def root: ZIO[Scope, Nothing, Workspace] =
    ZIO
      .acquireRelease(
        ZIO.attemptBlocking {
          val base = Path.of("target").toAbsolutePath
          Files.createDirectories(base)
          Files.createTempDirectory(base, "dsh-spawn")
        }.orDie
      )(path => ZIO.attemptBlocking(DirTree.remove(path)).orDie)
      .flatMap { path =>
        ZIO.fromEither(Workspace.from(path.toString)).orDieWith(_ => new IllegalArgumentException("workspace"))
      }

  private def child(workspace: Workspace): ZIO[Scope, HarnessFailure, (Int, Map[String, String])] =
    for
      spawned <- ZIO.acquireRelease(Spawner.jdk.spawn("/usr/bin/env", Chunk("-0"), workspace))(_.destroy)
      code    <- spawned.exit
      text    <- ZIO.attemptBlocking(new String(spawned.stdout.readAllBytes(), StandardCharsets.UTF_8)).orDie
    yield (code, entries(text))

  private def entries(raw: String): Map[String, String] =
    raw
      .split('\u0000')
      .flatMap { entry =>
        val cut = entry.indexOf('=')
        if cut <= 0 then None
        else Some(entry.substring(0, cut) -> entry.substring(cut + 1))
      }
      .toMap

  private final case class DirStat(real: Boolean, link: Boolean, perms: Boolean)

  private def stat(tmp: Option[String]): ZIO[Any, Nothing, DirStat] =
    tmp.filter(_.nonEmpty) match
      case None       => ZIO.succeed(DirStat(real = false, link = true, perms = false))
      case Some(path) =>
        ZIO.attemptBlocking {
          val dir       = Path.of(path)
          val link      = Files.isSymbolicLink(dir)
          val mode      = Files.getPosixFilePermissions(dir, LinkOption.NOFOLLOW_LINKS) == ownerOnly
          val directory = Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS)
          DirStat(directory && !link, link, mode)
        }.orDie

  private def gone(path: String): Boolean =
    path.nonEmpty && !Files.exists(Path.of(path), LinkOption.NOFOLLOW_LINKS)
end SpawnerSpec
