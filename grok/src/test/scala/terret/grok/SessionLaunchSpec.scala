package terret.grok

import terret.harness.{HarnessFailure, ProtocolFault}
import terret.model.ModelKey
import terret.permission.{Ceiling, PermissionPolicy}
import terret.proc.DirTree
import terret.workspace.Workspace
import zio.test.*
import zio.{Chunk, Ref, Scope, UIO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, InvalidPathException, LinkOption, Path}
import java.util.HashMap

object SessionLaunchSpec extends ZIOSpecDefault:
  def spec = suite("session launch")(
    test("the launch env pins TMPDIR and JDK_JAVA_OPTIONS to the session temp") {
      AbsPath.from("/session/terret-1") match
        case Left(_)     => assertTrue(false)
        case Right(temp) =>
          val env = SessionLaunch.env(temp, None)
          assertTrue(
            env.get(SessionLaunch.TmpDir).contains(temp.text),
            env.get(SessionLaunch.Tmp).contains(temp.text),
            env.get(SessionLaunch.Temp).contains(temp.text),
            env.get(SessionLaunch.JdkOptions).contains(s"""-Djava.io.tmpdir="${temp.text}""""),
          )
    },
    test("an existing JDK_JAVA_OPTIONS is kept and the session temp flag is last") {
      AbsPath.from("/session/terret-1") match
        case Left(_)     => assertTrue(false)
        case Right(temp) =>
          val opts = SessionLaunch.appendJdk(Some("-Xmx64m -Djava.io.tmpdir=\"/var/folders/x\""), temp.text)
          assertTrue(
            opts.startsWith("-Xmx64m "),
            opts.endsWith(s"""-Djava.io.tmpdir="${temp.text}""""),
            opts.indexOf("-Xmx64m") < opts.lastIndexOf("-Djava.io.tmpdir="),
            !SessionLaunch.env(temp, Some("-Xmx64m")).contains("JAVA_TOOL_OPTIONS"),
          )
    },
    test("an open quote cannot swallow the session temp flag") {
      val opts = SessionLaunch.appendJdk(Some("-Xmx64m \""), "/session/t")
      assertTrue(opts == """-Xmx64m "" -Djava.io.tmpdir="/session/t"""")
    },
    test("a space or a quote in the temp path stays one launcher argument") {
      val spaced = SessionLaunch.appendJdk(None, "/session/my temp")
      val quoted = SessionLaunch.appendJdk(None, "/session/a\"b\\c")
      assertTrue(
        spaced == """-Djava.io.tmpdir="/session/my temp"""",
        quoted == """-Djava.io.tmpdir="/session/a\"b\\c"""",
      )
    },
    test("the seatbelt profile grants the session temp and not /var/folders") {
      AbsPath.from("/session/terret-1") match
        case Left(_)     => assertTrue(false)
        case Right(temp) =>
          val lines = SeatbeltProfile
            .render(
              ShellSandbox.policyOf(
                Chunk.empty,
                Chunk.empty,
                temp,
                network = false,
                writable = false,
                jdk = None,
                sbt = None,
                caches = Chunk.empty,
                temp = Some(temp),
                existingSystem = _ => None,
              )
            )
            .split('\n')
          assertTrue(
            lines.contains(s"""(allow file-read* (subpath "${temp.text}"))"""),
            lines.contains(s"""(allow file-write* (subpath "${temp.text}"))"""),
            !lines.contains("""(allow file-read* (subpath "/var/folders"))"""),
            !lines.contains("""(allow file-write* (subpath "/var/folders"))"""),
          )
    },
    test("the agent launcher overwrites an inherited temp location") {
      val temp = AbsPath.from("/session/agent-temp")
      temp match
        case Left(_)     => ZIO.succeed(assertTrue(false))
        case Right(path) =>
          val env    = SessionLaunch.env(path, Some("-Xmx64m"))
          val script = """printf '%s\n%s' "$TMPDIR" "$JDK_JAVA_OPTIONS""""
          ZIO.scoped {
            workspace("session-launch").flatMap { root =>
              for
                parentTmp <- zio.System.env("TMPDIR").orElseSucceed(None)
                spawned   <- ZIO.acquireRelease(
                  Spawner.withEnv(ZIO.succeed(env)).spawn("/bin/sh", Chunk("-c", script), root, root.path)
                )(_.destroy)
                code <- spawned.exit
                text <- ZIO
                  .attemptBlocking(
                    new String(spawned.stdout.readAllBytes(), StandardCharsets.UTF_8)
                  )
                  .orDie
                lines = text.split("\n", -1)
              yield assertTrue(
                code == 0,
                lines.lift(0).contains(path.text),
                lines.lift(1) == env.get(SessionLaunch.JdkOptions),
                lines.lift(0) != parentTmp,
              )
            }
          }
    },
    test("Terret pins the agent home and temp and removes inherited Grok overlays and JAVA_TOOL_OPTIONS") {
      AbsPath.from("/session/terret-1") match
        case Left(AbsPathError.NotAbsolute) => ZIO.succeed(assertTrue(false))
        case Left(AbsPathError.Illegal)     => ZIO.succeed(assertTrue(false))
        case Right(temp)                    =>
          ZIO.attemptBlocking {
            val agent = new HashMap[String, String]
            agent.put(SessionLaunch.TmpDir, "/tmp/agent")
            agent.put(SessionLaunch.JdkOptions, "-Djava.io.tmpdir=/tmp/agent")
            agent.put(SessionLaunch.JavaToolOptions, "-Djava.io.tmpdir=/tmp/agent -Xmx1m")
            agent.put("PATH", "/bin")
            val pinned = SessionLaunch.env(temp, Some("-Xmx32m")) +
              (SessionLaunch.JavaToolOptions -> "-Djava.io.tmpdir=/tmp/pinned")
            agent.put(SessionLaunch.GrokHomeKey, "/home/ambient/.grok")
            agent.put("GROK_CONFIG", "mcp_servers = {}")
            agent.put("GROK_CONFIG_PATH", "/home/ambient/.grok/config.toml")
            agent.put("GROK_WORKSPACE_HOME", "/home/ambient/.grok/workspace")
            agent.put("GROK_SHARED_DAEMON", "true")
            agent.put("GROK_CLAUDE_MCPS_ENABLED", "true")
            agent.put("GROK_CURSOR_MCPS_ENABLED", "true")
            agent.put("GROK_AUTH_PATH", "/credentials/auth.json")
            val home = Path.of("/session/isolated-grok")
            SessionLaunch.installChild(agent, pinned, home)
            val jdk  = Option(agent.get(SessionLaunch.JdkOptions)).getOrElse("")
            val flag = s"""-Djava.io.tmpdir="${temp.text}""""
            assertTrue(
              Option(agent.get(SessionLaunch.TmpDir)).contains(temp.text),
              jdk.endsWith(flag) && jdk.contains("-Xmx32m"),
              Option(agent.get(SessionLaunch.JavaToolOptions)).isEmpty,
              Option(agent.get(SessionLaunch.GrokHomeKey)).contains(home.toString),
              !agent.containsKey("GROK_CONFIG"),
              !agent.containsKey("GROK_CONFIG_PATH"),
              !agent.containsKey("GROK_WORKSPACE_HOME"),
              Option(agent.get("GROK_SHARED_DAEMON")).contains("false"),
              Option(agent.get("GROK_CLAUDE_MCPS_ENABLED")).contains("false"),
              Option(agent.get("GROK_CURSOR_MCPS_ENABLED")).contains("false"),
              Option(agent.get("GROK_AUTH_PATH")).contains("/credentials/auth.json"),
              Option(agent.get("PATH")).contains("/bin"),
            )
          }.orDie
    },
    test("each agent spawn has its own temp directory and no JAVA_TOOL_OPTIONS") {
      writableTemp {
        workspace("session-launch-spawns").flatMap { root =>
          val script = """printf '%s\n%s' "$TMPDIR" "$JAVA_TOOL_OPTIONS""""
          ZIO.scoped {
            for
              first  <- sh(root, script)
              second <- sh(root, script)
              (codeA, textA) = first
              (codeB, textB) = second
              dirA           = textA.split("\n", -1).lift(0).getOrElse("")
              dirB           = textB.split("\n", -1).lift(0).getOrElse("")
              toolA          = textA.split("\n", -1).lift(1).getOrElse("x")
              toolB          = textB.split("\n", -1).lift(1).getOrElse("x")
            yield assertTrue(
              codeA == 0 && codeB == 0,
              dirA != dirB,
              dirA.nonEmpty && dirB.nonEmpty,
              toolA.isEmpty && toolB.isEmpty,
            )
          }
        }
      }
    },
    test("an agent temp directory is removed when the process is destroyed") {
      writableTemp {
        workspace("session-launch-remove").flatMap { root =>
          ZIO
            .scoped {
              sh(root, """printf %s "$TMPDIR"""")
            }
            .flatMap { (code, path) =>
              ZIO.attemptBlocking(!Files.exists(Path.of(path), LinkOption.NOFOLLOW_LINKS)).orDie.map { gone =>
                assertTrue(code == 0, path.nonEmpty, gone)
              }
            }
        }
      }
    },
    test("an agent spawn does not use the session temp directory") {
      writableTemp {
        workspace("session-launch-split").flatMap { root =>
          ZIO.scoped {
            for
              session <- ShellSandbox.make(FileRoots.home)
              env     <- session.launchEnv
              ran     <- sh(root, """printf %s "$TMPDIR"""")
              (code, path) = ran
              sessionDir   = env.get(SessionLaunch.TmpDir).getOrElse("")
            yield assertTrue(code == 0, path.nonEmpty, sessionDir.nonEmpty, path != sessionDir)
          }
        }
      }
    },
    test("two sessions do not share a temp directory") {
      writableTemp {
        ZIO.scoped {
          for
            seen <- Ref.make(Chunk.empty[String])
            sandboxes = new SessionSandboxes:
              def open =
                SessionSandboxes.fresh(FileRoots.home, None).open.tap { bound =>
                  bound.sandbox.launchEnv.flatMap { env =>
                    seen.update(dirs => env.get(SessionLaunch.TmpDir).fold(dirs)(dirs :+ _))
                  }
                }
            harness <- GrokHarness.build(GrokConfig.cli, Spawner.jdk, dead, sandboxes, homes = GrokHomeSpec.stub)
            root    <- workspace("session-launch-sessions")
            _       <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed)
            _       <- harness.open(root, Ceiling.closed, PermissionPolicy.Closed)
            dirs    <- seen.get
          yield assertTrue(dirs.length == 2, dirs.distinct.length == 2, dirs.forall(_.nonEmpty))
        }
      }
    },
  ) @@ TestAspect.sequential

  /** Histos does not pass `JAVA_TOOL_OPTIONS` into the suite, so a refused `java.io.tmpdir` is replaced for the test.
    */
  private def writableTemp[R, E, A](effect: ZIO[R, E, A]): ZIO[R, E, A] =
    ZIO.scoped {
      ZIO.acquireRelease(pointTmp)(restoreTmp) *> effect
    }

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
              val base = Path.of("target", "session-launch-tmp").toAbsolutePath.normalize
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

  private def workspace(name: String): ZIO[Scope, Nothing, Workspace] =
    ZIO
      .acquireRelease(
        ZIO.attemptBlocking {
          val base = Path.of("target").toAbsolutePath
          Files.createDirectories(base)
          Files.createTempDirectory(base, name)
        }.orDie
      )(path => ZIO.attemptBlocking(DirTree.remove(path)).orDie)
      .flatMap { path =>
        ZIO.fromEither(Workspace.from(path.toString)).orDieWith(_ => new IllegalArgumentException("workspace"))
      }

  private def sh(root: Workspace, script: String): ZIO[Scope, HarnessFailure, (Int, String)] =
    for
      spawned <- ZIO.acquireRelease(Spawner.jdk.spawn("/bin/sh", Chunk("-c", script), root, root.path))(_.destroy)
      code    <- spawned.exit
      text    <- ZIO.attemptBlocking(new String(spawned.stdout.readAllBytes(), StandardCharsets.UTF_8)).orDie
    yield (code, text)

  private val dead: AcpOpen = new:
    def open(
        workspace: Workspace,
        policy: PermissionPolicy,
        ceiling: Ceiling,
        mcp: McpPolicy,
        network: NetworkPolicy,
        model: Option[ModelKey] = None,
        home: Option[GrokHome.Prepared] = None,
    ): ZIO[Scope, HarnessFailure, RpcPipe] =
      ZIO.fail(HarnessFailure.Protocol(ProtocolFault.Incomplete))
end SessionLaunchSpec
