package terret.grok

import terret.harness.{HarnessFailure, ProtocolFault}
import terret.permission.{Ceiling, PermissionPolicy}
import terret.workspace.Workspace
import zio.*
import zio.test.*

import java.io.{BufferedReader, IOException, InputStream, InputStreamReader, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import java.util.UUID
import scala.util.Using

object ProcessGroupSpec extends ZIOSpecDefault:
  lazy val spec = suite("ProcessGroup")(
    test("cleanup kills nested descendants after the worker exited and leaves unrelated children alive") {
      ZIO.scoped {
        for
          root      <- workspace
          unrelated <- ZIO.acquireRelease(
            ZIO.attemptBlocking(new ProcessBuilder("/usr/bin/perl", "-e", "sleep 20").start())
          )(child => ZIO.attemptBlocking(child.destroyForcibly().waitFor()).ignore)
          spawner = Spawner.withEnv(ZIO.succeed(Map.empty))
          child <- ZIO.acquireRelease(
            spawner.spawn("/usr/bin/perl", Chunk("-e", descendants), root, root.path)
          )(_.destroy)
          reader = new BufferedReader(new InputStreamReader(child.stdout, UTF_8))
          line         <- ZIO.attemptBlockingInterrupt(Option(reader.readLine()))
          family       <- ZIO.fromOption(pids(line)).orElseFail(new IllegalStateException("missing process IDs"))
          code         <- child.exit
          before       <- ZIO.foreach(family)(running)
          _            <- child.destroy.zipPar(child.destroy)
          eof          <- ZIO.attemptBlockingInterrupt(reader.read()).refineToOrDie[IOException].either
          stopped      <- ZIO.foreach(family)(awaitStopped).timeout(2.seconds)
          independent  <- ZIO.succeed(unrelated.isAlive)
          reportedCode <- child.exit
        yield assertTrue(
          code == 23,
          before.forall(identity),
          eof.getOrElse(-1) == -1,
          stopped.isDefined,
          independent,
          reportedCode == 23,
        )
      }
    },
    test("a command that cannot be executed still fails during spawn") {
      ZIO.scoped {
        for
          root <- workspace
          spawner = Spawner.withEnv(ZIO.succeed(Map.empty))
          result <- ZIO
            .acquireRelease(
              spawner.spawn(root.path.resolve("missing-command").toString, Chunk.empty, root, root.path)
            )(_.destroy)
            .either
        yield assertTrue(result == Left(HarnessFailure.Protocol(ProtocolFault.Incomplete)))
      }
    },
    test("a supervisor that never reports readiness fails scoped acquisition within its deadline") {
      ZIO.scoped {
        for
          root <- workspace
          spawner = Spawner.withLauncher(
            "use IO::Socket::UNIX; my $s = IO::Socket::UNIX->new(Peer => $ARGV[0]); " +
              "sysread($s, my $byte, 1);",
            250.millis,
          )
          result <- ZIO.acquireRelease(spawner.spawn("unused", Chunk.empty, root, root.path))(_.destroy).either
        yield assertTrue(result == Left(HarnessFailure.Protocol(ProtocolFault.Incomplete)))
      }
    },
    test("explicit ACP pipe close and scope finalization share one physical cleanup") {
      for
        calls <- Ref.make(0)
        _     <- ZIO.scoped {
          val spawner: Spawner = new:
            def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path) = ZIO.succeed {
              new Spawned:
                val stdin   = OutputStream.nullOutputStream()
                val stdout  = InputStream.nullInputStream()
                val stderr  = InputStream.nullInputStream()
                val exit    = ZIO.succeed(0)
                val destroy = calls.update(_ + 1)
            }
          for
            root <- workspace
            pipe <- AcpOpen
              .live(GrokConfig.stdio, spawner)
              .open(
                root,
                PermissionPolicy.Closed,
                Ceiling.closed,
                McpPolicy.empty,
                NetworkPolicy.empty,
                home = Some(GrokHome.Prepared(root.path, new UUID(0L, 0L))),
              )
            _ <- pipe.close.zipPar(pipe.close)
          yield ()
        }
        count <- calls.get
      yield assertTrue(count == 1)
    },
  ) @@ TestAspect.withLiveClock @@ TestAspect.timeout(10.seconds)

  private val workspace = GrokHomeSpec.scratch.flatMap(path => ZIO.fromEither(Workspace.from(path.toString)))

  private def pids(line: Option[String]): Option[List[Long]] =
    line.map(_.split(" ").toList).flatMap {
      case outer :: inner :: Nil =>
        for
          parent <- outer.toLongOption
          child  <- inner.toLongOption
        yield List(parent, child)
      case _ => None
    }

  private def running(pid: Long): Task[Boolean] =
    ZIO.attemptBlocking {
      val ps = new ProcessBuilder("/bin/ps", "-o", "stat=", "-p", pid.toString)
        .redirectError(ProcessBuilder.Redirect.DISCARD)
        .start()
      val state = Using.resource(ps.getInputStream)(out => new String(out.readAllBytes(), UTF_8).trim)
      ps.waitFor() == 0 && state.nonEmpty && !state.startsWith("Z")
    }

  private def awaitStopped(pid: Long): Task[Unit] =
    running(pid).flatMap(alive => if alive then ZIO.sleep(10.millis) *> awaitStopped(pid) else ZIO.unit)

  private val descendants =
    """|use strict;
       |use warnings;
       |my $child = fork();
       |die "fork: $!" unless defined $child;
       |exit 23 if $child;
       |$SIG{TERM} = 'IGNORE';
       |my $parent = $$;
       |my $nested = fork();
       |die "fork: $!" unless defined $nested;
       |if (!$nested) {
       |  $| = 1;
       |  print "$parent $$\n";
       |}
       |sleep 15;
       |""".stripMargin
end ProcessGroupSpec
