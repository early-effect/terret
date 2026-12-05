package terret.grok

import heddle.LinePipe
import slayer.*
import terret.harness.{HarnessFailure, ProtocolFault}
import terret.permission.{Ceiling, PermissionPolicy}
import terret.workspace.Workspace
import zio.*
import zio.json.ast.Json
import zio.test.*

import java.io.{BufferedReader, IOException, InputStream, InputStreamReader, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, LinkOption, Path}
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
          spawner    <- ZIO.service[Spawner].provideLayer(SystemPerlProcessGroup.layer >>> Spawner.layer)
          childScope <- ZIO.scopeWith(_.fork)
          child      <- childScope.extend(spawner.spawn("/usr/bin/perl", Chunk("-e", descendants), root, root.path))
          reader = new BufferedReader(new InputStreamReader(child.stdout, UTF_8))
          line         <- ZIO.attemptBlockingInterrupt(Option(reader.readLine()))
          family       <- ZIO.fromOption(pids(line)).orElseFail(new IllegalStateException("missing process IDs"))
          code         <- child.exit
          before       <- ZIO.foreach(family)(running)
          _            <- childScope.close(Exit.unit)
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
    test("the Perl launcher gives the worker exactly the requested environment") {
      ZIO.scoped {
        val environment = Map(
          "TERRET_FIXTURE"    -> "value with spaces=kept",
          "LANG"              -> "C",
          "JAVA_TOOL_OPTIONS" -> "-Xmx64m",
        )
        for
          root     <- workspace
          launcher <- ZIO.service[ProcessGroupLauncher].provideLayer(SystemPerlProcessGroup.layer)
          child <- launcher.launch(ProcessGroupLauncher.Request(Argv("/usr/bin/env", Chunk("-0")), root, environment))
          code  <- child.exit
          text  <- ZIO.attemptBlocking(new String(child.stdout.readAllBytes(), UTF_8))
          actual   = text.split('\u0000').toSet
          expected = environment.iterator.map((key, value) => s"$key=$value").toSet
        yield assertTrue(code == 0, actual == expected)
      }
    },
    test("a worker exec failure is reported as a failed start") {
      ZIO.scoped {
        for
          root     <- workspace
          launcher <- ZIO.service[ProcessGroupLauncher].provideLayer(SystemPerlProcessGroup.layer)
          argv = Argv(root.path.resolve("missing-command").toString, Chunk.empty)
          result <- ZIO.scoped(launcher.launch(ProcessGroupLauncher.Request(argv, root, Map.empty))).either
        yield assertTrue(result == Left(LaunchError.StartFailed))
      }
    },
    test("a supervisor that never connects times out accepting its control socket") {
      ZIO.scoped {
        for
          root   <- workspace
          result <- startup("sleep 20;", root)
        yield assertTrue(result == Left(LaunchError.NotReady))
      }
    },
    test("a connected supervisor that never sends readiness times out reading its control socket") {
      ZIO.scoped {
        val script = """|use IO::Socket::UNIX;
                         |my $s = IO::Socket::UNIX->new(Peer => $ARGV[0]) or die $!;
                         |open(my $marker, '>', 'connected') or die $!;
                         |close $marker;
                         |sysread($s, my $byte, 1);
                         |""".stripMargin
        for
          root      <- workspace
          result    <- startup(script, root)
          connected <- ZIO.attemptBlocking(Files.isRegularFile(root.path.resolve("connected")))
        yield assertTrue(result == Left(LaunchError.NotReady), connected)
      }
    },
    test("interrupting startup releases the connected control socket before the caller scope closes") {
      ZIO.scoped {
        val script = """|use IO::Socket::UNIX;
                         |my $s = IO::Socket::UNIX->new(Peer => $ARGV[0]) or die $!;
                         |open(my $marker, '>', 'control.tmp') or die $!;
                         |print $marker $ARGV[0];
                         |close $marker;
                         |rename('control.tmp', 'control') or die $!;
                         |sysread($s, my $byte, 1);
                         |""".stripMargin
        for
          root <- workspace
          launcher = SystemPerlProcessGroup.withScript(script, 20.seconds)
          request  = ProcessGroupLauncher.Request(Argv("unused", Chunk.empty), root, Map.empty)
          marker   = root.path.resolve("control")
          fiber <- launcher.launch(request).forkScoped
          path  <- (ZIO.sleep(10.millis) *> ZIO.attemptBlocking {
            Option.when(Files.isRegularFile(marker))(Path.of(Files.readString(marker)))
          }).repeatUntil(_.isDefined).someOrFail(LaunchError.NotReady)
          exit    <- fiber.interrupt
          remains <- ZIO.attemptBlocking(Files.exists(path.getParent, LinkOption.NOFOLLOW_LINKS))
        yield assertTrue(exit.isInterrupted, !remains)
      }
    },
    test("parallel scope cleanup preserves worker status and never substitutes supervisor status") {
      ZIO.scoped {
        val script = """|use IO::Socket::UNIX;
                         |my $s = IO::Socket::UNIX->new(Peer => $ARGV[0]) or die $!;
                         |syswrite($s, "\x01");
                         |sysread($s, my $byte, 1);
                         |syswrite($s, pack('N', $ARGV[2])) if defined $ARGV[2];
                         |exit 0;
                         |""".stripMargin
        val launcher                                     = SystemPerlProcessGroup.withScript(script, 5.seconds)
        def status(root: Workspace, args: Chunk[String]) =
          val request = ProcessGroupLauncher.Request(Argv("unused", args), root, Map.empty)
          Scope.parallel.flatMap(_.use(launcher.launch(request))).flatMap(_.exit.either)

        for
          root     <- workspace
          reported <- status(root, Chunk("23"))
          missing  <- status(root, Chunk.empty)
        yield assertTrue(reported == Right(23), missing == Left(ProcessGroupExitError.StatusUnavailable))
      }
    },
    test("a ready supervisor parked after owner EOF cannot wedge scope close or supply a worker status") {
      ZIO.scoped {
        val script = """|use IO::Socket::UNIX;
                         |my $s = IO::Socket::UNIX->new(Peer => $ARGV[0]) or die $!;
                         |syswrite($s, "\x01");
                         |sysread($s, my $byte, 1);
                         |open(my $marker, '>', 'owner-eof') or die $!;
                         |close $marker;
                         |select(undef, undef, undef, 0.01) until -e 'rescue';
                         |exit 0;
                         |""".stripMargin
        for
          root <- workspace
          launcher = SystemPerlProcessGroup.withScript(script, 5.seconds)
          request  = ProcessGroupLauncher.Request(Argv("unused", Chunk.empty), root, Map.empty)
          done  <- Promise.make[Nothing, Unit]
          scope <- ZIO.scopeWith(_.fork)
          child <- scope.extend(launcher.launch(request))
          rescue = ZIO.attemptBlocking(Files.createFile(root.path.resolve("rescue"))).ignore
          _       <- ZIO.addFinalizer(rescue *> scope.close(Exit.unit))
          closing <- (scope.close(Exit.unit) *> done.succeed(())).forkScoped
          _       <- awaitFile(root.path.resolve("owner-eof"))
          bounded <- done.await.timeout(3.seconds).ensuring(rescue)
          _       <- closing.join
          missing <- child.exit.either
        yield assertTrue(bounded.contains(()), missing == Left(ProcessGroupExitError.StatusUnavailable))
      }
    },
    test("interrupting ACP stdio readiness closes the control socket before its caller scope closes") {
      ZIO.scoped {
        val script = """|use IO::Socket::UNIX;
                         |my $s = IO::Socket::UNIX->new(Peer => $ARGV[0]) or die $!;
                         |open(my $marker, '>', 'waiting') or die $!;
                         |close $marker;
                         |while (!-e 'rescue') {
                         |  my $readable = '';
                         |  vec($readable, fileno($s), 1) = 1;
                         |  last if select($readable, undef, undef, 0.01) > 0;
                         |}
                         |syswrite($s, "\x00") if -e 'rescue';
                         |open(my $closed, '>', 'socket-closed') or die $!;
                         |close $closed;
                         |""".stripMargin
        for
          root <- workspace
          spawner = Spawner.withEnv(SystemPerlProcessGroup.withScript(script, 15.seconds), ZIO.succeed(Map.empty))
          open    = AcpOpen
            .live(GrokConfig.stdio, spawner)
            .open(
              root,
              PermissionPolicy.Closed,
              Ceiling.closed,
              McpPolicy.empty,
              NetworkPolicy.empty,
              home = Some(GrokHome.Prepared(root.path, new UUID(0L, 0L))),
            )
          scope     <- ZIO.scope
          fiber     <- scope.extend(open).forkScoped
          _         <- awaitFile(root.path.resolve("waiting"))
          interrupt <- fiber.interrupt.forkScoped
          rescue = ZIO.attemptBlocking(Files.createFile(root.path.resolve("rescue"))).ignore
          bounded <- interrupt.join.timeout(2.seconds).ensuring(rescue)
          _       <- interrupt.join
          _       <- awaitFile(root.path.resolve("socket-closed"))
        yield assertTrue(bounded.exists(_.isInterrupted))
      }
    },
    test("closing an RPC pipe settles a parked writer and queued writes and leaves sticky EOF") {
      ZIO.scoped {
        for
          writing    <- Promise.make[Nothing, Unit]
          reading    <- Promise.make[Nothing, Unit]
          release    <- Promise.make[Nothing, Unit]
          stopBegun  <- Promise.make[Nothing, Unit]
          allowStop  <- Promise.make[Nothing, Unit]
          readEnded  <- Promise.make[Nothing, Unit]
          writeEnded <- Promise.make[Nothing, Unit]
          writes     <- Ref.make(Chunk.empty[String])
          stops      <- Ref.make(0)
          peer = new LinePipe:
            def readLine =
              (reading.succeed(()) *> release.await.as(None)).ensuring(readEnded.succeed(())).uninterruptible
            def writeLine(line: String) =
              (writes.update(_ :+ line) *> writing.succeed(()) *> release.await)
                .ensuring(writeEnded.succeed(()))
                .uninterruptible
          pipe <- LineRpc.make(
            peer,
            stops.update(_ + 1) *> stopBegun.succeed(()) *> allowStop.await *> release.succeed(()).unit,
          )
          _      <- ZIO.addFinalizer(allowStop.succeed(()))
          first  <- pipe.write(Json.Str("in flight")).either.forkScoped
          _      <- writing.await *> reading.await
          second <- pipe.write(Json.Str("queued")).either.forkScoped
          third  <- pipe.write(Json.Str("backpressured")).either.forkScoped
          _      <- (ZIO.yieldNow *> second.status.zip(third.status)).repeatUntil { (left, right) =>
            left.isSuspended && right.isSuspended
          }
          readers <- ZIO.foreach(1 to 2)(_ => pipe.read.forkScoped)
          closing <- pipe.close.forkScoped
          _       <- (stopBegun.await *> closing.interruptFork).ensuring(allowStop.succeed(()))
          _       <- pipe.close *> closing.await
          failed  <- ZIO.foreach(List(first, second, third))(_.join.timeout(1.second))
          drained <- ZIO.foreach(readers)(_.join.timeout(1.second))
          later   <- pipe.read.timeout(1.second)
          refused <- pipe.write(Json.Str("after close")).either.timeout(1.second)
          sent    <- writes.get
          count   <- stops.get
          read    <- readEnded.isDone
          wrote   <- writeEnded.isDone
          incomplete = HarnessFailure.Protocol(ProtocolFault.Incomplete)
        yield assertTrue(
          failed.forall(_.contains(Left(incomplete))),
          drained.forall(_.contains(None)),
          later.contains(None),
          refused.contains(Left(incomplete)),
          sent == Chunk("\"in flight\""),
          count == 1,
          read,
          wrote,
        )
      }
    },
    test("Spawner.layer gives a stub launcher the isolated request and closes its scope on failure") {
      ZIO.scoped {
        (for
          root     <- workspace
          spawner  <- ZIO.service[Spawner]
          seen     <- Ref.make(Option.empty[(ProcessGroupLauncher.Request, Boolean)])
          released <- Ref.make(0)
          _        <- stub[ProcessGroupLauncher](_.launch(any[ProcessGroupLauncher.Request])) { request =>
            val capture = checkTemp(request).flatMap(exists => seen.set(Some((request, exists))))
            ZIO.acquireRelease(capture)(_ => released.update(_ + 1)) *> ZIO.fail(LaunchError.NotReady)
          }
          argv = Argv("fixture-agent", Chunk("--profile", "value with spaces"))
          home = root.path.resolve("private-grok")
          result   <- spawner.spawn(argv.command, argv.args, root, home).either
          observed <- seen.get.someOrFail(HarnessFailure.Protocol(ProtocolFault.Incomplete))
          (request, existed) = observed
          remains <- checkTemp(request)
          closed  <- released.get
          env  = request.environment
          temp = env.get(SessionLaunch.TmpDir)
        yield assertTrue(
          request.argv == argv,
          request.workspace == root,
          env.get(SessionLaunch.GrokHomeKey).contains(home.toString),
          env.get(SessionLaunch.Tmp) == temp,
          env.get(SessionLaunch.Temp) == temp,
          env.get("GROK_SHARED_DAEMON").contains("false"),
          !env.contains(SessionLaunch.JavaToolOptions),
          existed,
          !remains,
          closed == 1,
          result == Left(SpawnError.Launch(LaunchError.NotReady)),
        )).provideSome[Scope](stubbed[ProcessGroupLauncher], Spawner.layer)
      }
    },
    test("explicit ACP pipe close and scope finalization share one physical cleanup") {
      for
        calls <- Ref.make(0)
        _     <- ZIO.scoped {
          val spawner: Spawner = new:
            def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path) =
              ZIO
                .addFinalizer(calls.update(_ + 1))
                .as(
                  Spawned(
                    OutputStream.nullOutputStream(),
                    InputStream.nullInputStream(),
                    InputStream.nullInputStream(),
                    ZIO.succeed(0),
                  )
                )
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

  private def awaitFile(path: Path): IO[LaunchError, Unit] =
    (ZIO.sleep(10.millis) *> ZIO.attemptBlocking(Files.isRegularFile(path)).orElseSucceed(false))
      .repeatUntil(identity)
      .timeoutFail(LaunchError.NotReady)(2.seconds)
      .unit

  private def startup(script: String, root: Workspace): UIO[Either[LaunchError, ProcessGroup]] =
    val launcher = SystemPerlProcessGroup.withScript(script, 500.millis)
    val request  = ProcessGroupLauncher.Request(Argv("unused", Chunk.empty), root, Map.empty)
    ZIO.scoped(launcher.launch(request)).either

  private def checkTemp(request: ProcessGroupLauncher.Request): IO[LaunchError, Boolean] =
    ZIO
      .attemptBlocking {
        request.environment
          .get(SessionLaunch.TmpDir)
          .exists(path => Files.exists(Path.of(path), LinkOption.NOFOLLOW_LINKS))
      }
      .mapError(_ => LaunchError.SetupFailed)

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
