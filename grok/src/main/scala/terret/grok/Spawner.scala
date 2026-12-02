package terret.grok

import terret.harness.{HarnessFailure, ProtocolFault}
import terret.workspace.Workspace
import zio.{Chunk, Duration, Exit, IO, Ref, Schedule, Scope, UIO, ZIO, ZLayer, durationInt}

import java.io.{InputStream, OutputStream}
import java.net.{StandardProtocolFamily, UnixDomainSocketAddress}
import java.nio.ByteBuffer
import java.nio.channels.{ServerSocketChannel, SocketChannel}
import java.nio.file.Path
import java.util.Map as JMap

trait Spawned:
  def stdin: OutputStream
  def stdout: InputStream
  def stderr: InputStream
  def exit: IO[HarnessFailure, Int]
  def destroy: UIO[Unit]

trait Spawner:
  def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path): IO[HarnessFailure, Spawned]

object Spawner:
  // The child owns the blocking I/O. Signal the reader first; destroying the process releases the read.
  private[grok] def interruptOnClose(read: UIO[Unit]): ZIO[Scope, Nothing, Unit] =
    ZIO.acquireRelease(read.interruptible.forkDaemon)(_.interruptFork).unit

  def drain(in: InputStream): UIO[Unit] =
    ZIO.attemptBlocking(in.read()).repeat(Schedule.recurWhile(_ >= 0)).unit.catchAll(_ => ZIO.unit)

  /** Each spawn gets a private temp directory. The directory is removed when the process is destroyed. */
  def jdk: Spawner = Isolated

  /** `assigned` is applied on every spawn. Terret's temp keys in that map replace inherited ones, and
    * `JAVA_TOOL_OPTIONS` is removed.
    */
  private[grok] def withEnv(assigned: UIO[Map[String, String]]): Spawner = supervised(assigned, systemLauncher)

  private[grok] def withLauncher(script: String, readyWithin: Duration): Spawner =
    supervised(ZIO.succeed(Map.empty), Launcher(script, readyWithin))

  private def supervised(assigned: UIO[Map[String, String]], launcher: Launcher): Spawner = new:
    def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path): IO[HarnessFailure, Spawned] =
      assigned.flatMap { extra =>
        owned { lifetime =>
          lifetime.extend(launch(launcher, command, args, cwd)(env => SessionLaunch.installChild(env, extra, home)))
        }
      }

  val layer: ZLayer[Any, Nothing, Spawner] =
    ZLayer.succeed(jdk)

  private val incomplete = HarnessFailure.Protocol(ProtocolFault.Incomplete)

  private final case class Running(process: Process, exit: IO[HarnessFailure, Int])
  private final case class Launcher(script: String, readyWithin: Duration)

  private def systemLauncher: Launcher = Launcher(launcher, 5.seconds)

  private def owned(start: Scope => IO[HarnessFailure, Running]): IO[HarnessFailure, Spawned] =
    ZIO.uninterruptibleMask { restore =>
      for
        lifetime <- Scope.make
        running  <- restore(start(lifetime)).onExit {
          case Exit.Success(_) => ZIO.unit
          case failed          => lifetime.close(failed)
        }
        stop <- lifetime.close(Exit.unit).memoize
      yield new Spawned:
        def stdin: OutputStream           = running.process.getOutputStream
        def stdout: InputStream           = running.process.getInputStream
        def stderr: InputStream           = running.process.getErrorStream
        def exit: IO[HarnessFailure, Int] = running.exit
        def destroy: UIO[Unit]            = stop.uninterruptible
    }

  private def launch(
      setup: Launcher,
      command: String,
      args: Chunk[String],
      cwd: Workspace,
  )(prepare: JMap[String, String] => Unit): ZIO[Scope, HarnessFailure, Running] =
    for
      // Most of a Darwin temp path can be consumed by $TMPDIR alone; AF_UNIX also has a fixed path limit.
      directory <- ZIO.acquireRelease(SessionTemp.open(Path.of("/tmp")).mapError(_ => incomplete))(SessionTemp.remove)
      address = UnixDomainSocketAddress.of(directory.resolve("owner"))
      listener <- ZIO.acquireRelease(
        blocking(ServerSocketChannel.open(StandardProtocolFamily.UNIX))
      )(close)
      _       <- blocking(listener.bind(address))
      owned   <- Ref.make(false)
      process <- ZIO.acquireRelease(blocking {
        val argv    = List("/usr/bin/perl", "-f", "-e", setup.script, "--", address.getPath.toString, command) ++ args
        val builder = new ProcessBuilder(argv*).directory(cwd.path.toFile)
        prepare(builder.environment())
        builder.start()
      })(process => close(listener) *> abortStartup(process).unlessZIO(owned.get) *> retire(process))
      expired = waitFor(process).ignore.raceFirst(ZIO.sleep(setup.readyWithin)).interruptible
      // Unblock the losing socket operation before joining it, including under acquireRelease's mask.
      control <- ZIO
        .acquireRelease(blocking(listener.accept()))(close)
        .raceFirst(expired.flatMap(_ => close(listener) *> ZIO.fail(incomplete)))
        .uninterruptible
      _     <- close(listener)
      ready <- receive(control, 1)
        .mapError(_ => incomplete)
        .raceFirst(expired.flatMap(_ => close(control) *> ZIO.fail(incomplete)))
      _ <- ZIO.fail(incomplete).unless(ready.exists(_.get() == 1))
      // EOF requests destruction without having to signal a PID from the JVM. Wait for the status reader
      // before closing its socket so an already reported worker exit code remains observable.
      exit <- workerExit(control, process).uninterruptible.forkScoped.tap { status =>
        ZIO.addFinalizer(ZIO.attemptBlocking(control.shutdownOutput()).ignore *> status.await.unit) *> owned.set(true)
      }.uninterruptible
    yield Running(process, exit.join)

  private def blocking[A](value: => A): IO[HarnessFailure, A] =
    ZIO.attemptBlocking(value).mapError(_ => incomplete)

  private def receive(control: SocketChannel, size: Int): IO[HarnessFailure, Option[ByteBuffer]] =
    ZIO
      .attemptBlockingInterrupt {
        val bytes = ByteBuffer.allocate(size)
        while bytes.hasRemaining && control.read(bytes) >= 0 do ()
        Option.when(!bytes.hasRemaining)(bytes.flip())
      }
      .mapError(_ => HarnessFailure.Exited(-1))

  private def workerExit(control: SocketChannel, process: Process): IO[HarnessFailure, Int] =
    receive(control, 4).flatMap {
      case Some(bytes) => ZIO.succeed(bytes.getInt())
      case None        => waitFor(process)
    }

  private def waitFor(process: Process): IO[HarnessFailure, Int] =
    ZIO.attemptBlockingInterrupt(process.waitFor()).mapError(_ => HarnessFailure.Exited(-1))

  private def close(resource: AutoCloseable): UIO[Unit] =
    ZIO.attemptBlocking(resource.close()).ignore

  private def abortStartup(process: Process): UIO[Unit] =
    waitFor(process).ignore.interruptible.timeout(1.second).flatMap {
      case Some(_) => ZIO.unit
      case None    => ZIO.attemptBlocking(process.destroyForcibly()).ignore
    }

  private def retire(process: Process): UIO[Unit] =
    waitFor(process).ignore *> close(process.getOutputStream) *> close(process.getInputStream) *>
      close(process.getErrorStream)

  private object Isolated extends Spawner:
    def spawn(command: String, args: Chunk[String], cwd: Workspace, home: Path): IO[HarnessFailure, Spawned] =
      owned { lifetime =>
        lifetime.extend {
          for
            made  <- ZIO.acquireRelease(SessionTemp.openDefault.mapError(_ => incomplete))(SessionTemp.remove)
            temp  <- ZIO.fromEither(AbsPath.from(made.toString)).mapError(_ => incomplete)
            child <- launch(systemLauncher, command, args, cwd) { env =>
              SessionLaunch.installChild(env, SessionLaunch.env(temp, SessionLaunch.inherited(env)), home)
            }
          yield child
        }
      }

  // The session leader never exits on worker completion. The watcher is in that same group and cannot
  // target a recycled group ID. Only the worker and its descendants retain the agent's standard streams.
  private val launcher =
    """|use strict;
       |use warnings;
       |use POSIX ();
       |use Errno qw(EINTR);
       |use Fcntl qw(F_SETFD FD_CLOEXEC);
       |use IO::Socket::UNIX;
       |
       |my ($path, $command, @args) = @ARGV;
       |my $control = IO::Socket::UNIX->new(Peer => $path) or die "owner: $!\n";
       |my $group = POSIX::setsid();
       |defined $group && $group == $$ or die "setsid: $!\n";
       |pipe(my $exec_read, my $exec_write) or die "pipe: $!\n";
       |fcntl($exec_write, F_SETFD, FD_CLOEXEC) or die "cloexec: $!\n";
       |
       |sub close_stdio {
       |  close STDIN;
       |  close STDOUT;
       |  close STDERR;
       |}
       |
       |sub reap {
       |  my ($pid) = @_;
       |  my $found;
       |  do { $found = waitpid($pid, 0) } while $found < 0 && $! == EINTR;
       |  return $found == $pid ? $? : 127 << 8;
       |}
       |
       |sub read_byte {
       |  my ($in) = @_;
       |  my $read;
       |  do { $read = sysread($in, my $byte, 1) } while !defined $read && $! == EINTR;
       |  return $read;
       |}
       |
       |$SIG{TERM} = 'IGNORE';
       |my $watcher = fork();
       |defined $watcher or die "watcher: $!\n";
       |if ($watcher == 0) {
       |  close_stdio();
       |  close $exec_read;
       |  close $exec_write;
       |  read_byte($control);
       |  kill 'TERM', 0;
       |  select(undef, undef, undef, 0.1);
       |  kill 'KILL', 0;
       |  POSIX::_exit(127);
       |}
       |
       |my $worker = fork();
       |if (defined $worker && $worker == 0) {
       |  close $control;
       |  close $exec_read;
       |  $SIG{TERM} = 'DEFAULT';
       |  no warnings 'exec';
       |  exec {$command} $command, @args or do {
       |    my $error = "$!";
       |    syswrite($exec_write, "\x00");
       |    print STDERR "exec $command: $error\n";
       |    POSIX::_exit(127);
       |  };
       |}
       |
       |close_stdio();
       |close $exec_write;
       |my $exec_error = read_byte($exec_read) if defined $worker;
       |close $exec_read;
       |$SIG{PIPE} = 'IGNORE';
       |syswrite($control, defined $exec_error && $exec_error == 0 ? "\x01" : "\x00");
       |if (defined $worker) {
       |  my $status = reap($worker);
       |  my $signal = $status & 127;
       |  syswrite($control, pack('N', $signal ? 128 + $signal : $status >> 8));
       |}
       |reap($watcher);
       |POSIX::_exit(127);
       |""".stripMargin
end Spawner
