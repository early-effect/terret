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
    test("the agent launcher replaces the inherited temp and appends to inherited JDK options") {
      writableTemp {
        ZIO.scoped {
          val parentTmp = "/session/ambient-temp"
          val inherited = Map(SessionLaunch.TmpDir -> parentTmp, SessionLaunch.JdkOptions -> "-Xmx64m")
          val script    = """printf '%s\n%s' "$TMPDIR" "$JDK_JAVA_OPTIONS""""
          for
            root     <- workspace("session-launch")
            launcher <- ZIO.service[ProcessGroupLauncher].provideLayer(SystemPerlProcessGroup.layer)
            spawner = Spawner.withEnv(launcher, ZIO.succeed(inherited))
            ran <- sh(spawner, root, script)
            (code, text) = ran
            lines        = text.split("\n", -1)
            temp         = lines.lift(0).filter(_.nonEmpty)
          yield assertTrue(
            code == 0,
            temp.exists(_ != parentTmp),
            lines.lift(1) == temp.map(path => SessionLaunch.appendJdk(Some("-Xmx64m"), path)),
          )
        }
      }
    },
    test("Terret pins the agent home and temp and removes inherited Grok overlays and JAVA_TOOL_OPTIONS") {
      AbsPath.from("/session/terret-1") match
        case Left(AbsPathError.NotAbsolute) => assertTrue(false)
        case Left(AbsPathError.Illegal)     => assertTrue(false)
        case Right(temp)                    =>
          val inherited = Map(
            SessionLaunch.TmpDir          -> "/tmp/agent",
            SessionLaunch.JdkOptions      -> "-Djava.io.tmpdir=/tmp/agent",
            SessionLaunch.JavaToolOptions -> "-Djava.io.tmpdir=/tmp/agent -Xmx1m",
            "PATH"                        -> "/bin",
            SessionLaunch.GrokHomeKey     -> "/home/ambient/.grok",
            "GROK_CONFIG"                 -> "mcp_servers = {}",
            "GROK_CONFIG_PATH"            -> "/home/ambient/.grok/config.toml",
            "GROK_WORKSPACE_HOME"         -> "/home/ambient/.grok/workspace",
            "GROK_SHARED_DAEMON"          -> "true",
            "GROK_CLAUDE_MCPS_ENABLED"    -> "true",
            "GROK_CURSOR_MCPS_ENABLED"    -> "true",
            "GROK_AUTH_PATH"              -> "/credentials/auth.json",
          )
          val pinned = SessionLaunch.env(temp, Some("-Xmx32m")) +
            (SessionLaunch.JavaToolOptions -> "-Djava.io.tmpdir=/tmp/pinned")
          val home  = Path.of("/session/isolated-grok")
          val agent = SessionLaunch.child(inherited, pinned, home)
          val jdk   = agent.get(SessionLaunch.JdkOptions).getOrElse("")
          val flag  = s"""-Djava.io.tmpdir="${temp.text}""""
          assertTrue(
            agent.get(SessionLaunch.TmpDir).contains(temp.text),
            jdk.endsWith(flag) && jdk.contains("-Xmx32m"),
            !agent.contains(SessionLaunch.JavaToolOptions),
            agent.get(SessionLaunch.GrokHomeKey).contains(home.toString),
            !agent.contains("GROK_CONFIG"),
            !agent.contains("GROK_CONFIG_PATH"),
            !agent.contains("GROK_WORKSPACE_HOME"),
            agent.get("GROK_SHARED_DAEMON").contains("false"),
            agent.get("GROK_CLAUDE_MCPS_ENABLED").contains("false"),
            agent.get("GROK_CURSOR_MCPS_ENABLED").contains("false"),
            agent.get("GROK_AUTH_PATH").contains("/credentials/auth.json"),
            agent.get("PATH").contains("/bin"),
          )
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
            spawner <- liveSpawner
            harness <- GrokHarness.build(GrokConfig.cli, spawner, dead, sandboxes, homes = GrokHomeSpec.stub)
            root    <- workspace("session-launch-sessions")
            _       <- harness.open(AdapterFixture.publicId, AdapterFixture.local(root))
            _       <- harness.open(terret.session.SessionId("terret-second"), AdapterFixture.local(root))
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

  private val liveSpawner = ZIO.service[Spawner].provideLayer(SystemPerlProcessGroup.layer >>> Spawner.layer)

  private def sh(root: Workspace, script: String): ZIO[Scope, HarnessFailure, (Int, String)] =
    liveSpawner.flatMap(sh(_, root, script))

  private def sh(spawner: Spawner, root: Workspace, script: String): ZIO[Scope, HarnessFailure, (Int, String)] =
    for
      spawned <- spawner
        .spawn("/bin/sh", Chunk("-c", script), root, root.path)
        .mapError(_ => HarnessFailure.Protocol(ProtocolFault.Incomplete))
      code <- spawned.exit.mapError(_ => HarnessFailure.Protocol(ProtocolFault.Incomplete))
      text <- ZIO.attemptBlocking(new String(spawned.stdout.readAllBytes(), StandardCharsets.UTF_8)).orDie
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
