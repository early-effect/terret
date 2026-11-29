package terret.grok

import terret.workspace.Workspace
import zio.test.*
import zio.{Chunk, ZIO}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

object SessionLaunchSpec extends ZIOSpecDefault:
  def spec = suite("session launch")(
    test("the launch env pins TMPDIR and JDK_JAVA_OPTIONS to the session temp") {
      AbsPath.from("/session/terret-1") match
        case Left(_) => assertTrue(false)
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
        case Left(_) => assertTrue(false)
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
        case Left(_) => assertTrue(false)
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
      val root = Path.of("target", "session-launch").toAbsolutePath.normalize
      Workspace.from(root.toString) match
        case Left(_) => ZIO.succeed(assertTrue(false))
        case Right(workspace) =>
          val temp = AbsPath.from("/session/agent-temp")
          temp match
            case Left(_) => ZIO.succeed(assertTrue(false))
            case Right(path) =>
              val env    = SessionLaunch.env(path, Some("-Xmx64m"))
              val script = """printf '%s\n%s' "$TMPDIR" "$JDK_JAVA_OPTIONS""""
              ZIO.scoped {
                for
                  _       <- ZIO.attemptBlocking(Files.createDirectories(root)).orDie
                  spawned <- ZIO.acquireRelease(
                               Spawner.withEnv(ZIO.succeed(env)).spawn("/bin/sh", Chunk("-c", script), workspace)
                             )(_.destroy)
                  code    <- spawned.exit
                  text    <- ZIO.attemptBlocking(
                               new String(spawned.stdout.readAllBytes(), StandardCharsets.UTF_8)
                             ).orDie
                  lines    = text.split("\n", -1)
                yield assertTrue(
                  code == 0,
                  lines.lift(0).contains(path.text),
                  lines.lift(1) == env.get(SessionLaunch.JdkOptions),
                  lines.lift(0) != Option(System.getenv("TMPDIR")),
                )
              }
    },
  )
end SessionLaunchSpec
