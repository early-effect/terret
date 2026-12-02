package terret.grok

import zio.{Duration, ExecutionStrategy, Exit, IO, Ref, Scope, UIO, ULayer, ZIO, ZLayer, durationInt}

import java.net.{StandardProtocolFamily, UnixDomainSocketAddress}
import java.nio.ByteBuffer
import java.nio.channels.{ServerSocketChannel, SocketChannel}
import java.nio.file.Path
import scala.jdk.CollectionConverters.*

object SystemPerlProcessGroup:
  val layer: ULayer[ProcessGroupLauncher] = ZLayer.succeed(withScript(launcher, 5.seconds))

  private[grok] def withScript(script: String, readyWithin: Duration): ProcessGroupLauncher = new:
    def launch(request: ProcessGroupLauncher.Request): ZIO[Scope, LaunchError, ProcessGroup] =
      ZIO.uninterruptibleMask { restore =>
        for
          parent   <- ZIO.scope
          lifetime <- parent.forkWith(ExecutionStrategy.Sequential)
          group    <- restore(lifetime.extend(start(request))).onExit {
            case Exit.Success(_) => ZIO.unit
            case failed          => lifetime.close(failed)
          }
        yield group
      }

    private def start(request: ProcessGroupLauncher.Request): ZIO[Scope, LaunchError, ProcessGroup] =
      for
        // Most of a Darwin temp path can be consumed by $TMPDIR alone; AF_UNIX also has a fixed path limit.
        directory <- ZIO.acquireRelease(SessionTemp.open(Path.of("/tmp")).mapError(_ => LaunchError.SetupFailed))(
          SessionTemp.remove
        )
        address <- ZIO
          .attempt(UnixDomainSocketAddress.of(directory.resolve("owner")))
          .mapError(_ => LaunchError.SetupFailed)
        listener <- ZIO.acquireRelease(
          blocking(LaunchError.SetupFailed)(ServerSocketChannel.open(StandardProtocolFamily.UNIX))
        )(close)
        _       <- blocking(LaunchError.SetupFailed)(listener.bind(address))
        owned   <- Ref.make(false)
        process <- ZIO.acquireRelease(blocking(LaunchError.StartFailed) {
          val argv = List("/usr/bin/perl", "-f", "-e", script, "--", address.getPath.toString) ++
            request.argv.rendered.toList
          val builder = new ProcessBuilder(argv*).directory(request.workspace.path.toFile)
          val env     = builder.environment()
          env.clear()
          env.putAll(request.environment.asJava)
          builder.start()
        })(process => close(listener) *> abortStartup(process).unlessZIO(owned.get) *> retire(process))
        expired = awaitSupervisor(process).raceFirst(ZIO.sleep(readyWithin)).interruptible
        // Unblock the losing socket operation before joining it, including under acquireRelease's mask.
        control <- ZIO
          .acquireRelease(blocking(LaunchError.NotReady)(listener.accept()))(close)
          .raceFirst(expired.flatMap(_ => close(listener) *> ZIO.fail(LaunchError.NotReady)))
          .uninterruptible
        _     <- close(listener)
        ready <- receive(control, 1)
          .mapError(_ => LaunchError.NotReady)
          .raceFirst(expired.flatMap(_ => close(control) *> ZIO.fail(LaunchError.NotReady)))
        _ <- ready.map(_.get().toInt) match
          case Some(1) => ZIO.unit
          case Some(0) => ZIO.fail(LaunchError.StartFailed)
          case _       => ZIO.fail(LaunchError.NotReady)
        // EOF requests destruction without having to signal a PID from the JVM. Wait for the status reader
        // before closing its socket so an already reported worker exit code remains observable.
        exit <- workerExit(control).uninterruptible.forkScoped.tap { status =>
          ZIO.addFinalizer(ZIO.attemptBlocking(control.shutdownOutput()).ignore *> status.await.unit) *>
            owned.set(true)
        }.uninterruptible
      yield ProcessGroup(process.getOutputStream, process.getInputStream, process.getErrorStream, exit.join)

  private def blocking[A](error: LaunchError)(value: => A): IO[LaunchError, A] =
    ZIO.attemptBlocking(value).mapError(_ => error)

  private def receive(control: SocketChannel, size: Int): IO[ProcessGroupExitError, Option[ByteBuffer]] =
    ZIO
      .attemptBlockingInterrupt {
        val bytes = ByteBuffer.allocate(size)
        while bytes.hasRemaining && control.read(bytes) >= 0 do ()
        Option.when(!bytes.hasRemaining)(bytes.flip())
      }
      .mapError(_ => ProcessGroupExitError.StatusUnavailable)

  private def workerExit(control: SocketChannel): IO[ProcessGroupExitError, Int] =
    receive(control, 4).someOrFail(ProcessGroupExitError.StatusUnavailable).map(_.getInt())

  private def awaitSupervisor(process: Process): UIO[Unit] =
    ZIO.attemptBlockingInterrupt(process.waitFor()).ignore

  private def close(resource: AutoCloseable): UIO[Unit] =
    ZIO.attemptBlocking(resource.close()).ignore

  private def abortStartup(process: Process): UIO[Unit] =
    awaitSupervisor(process).interruptible.timeout(1.second).flatMap {
      case Some(_) => ZIO.unit
      case None    => ZIO.attemptBlocking(process.destroyForcibly()).ignore
    }

  private def retire(process: Process): UIO[Unit] =
    awaitSupervisor(process) *> close(process.getOutputStream) *> close(process.getInputStream) *>
      close(process.getErrorStream)

  // The session leader never exits on worker completion. The watcher is in that same group and cannot
  // target a recycled group ID. Only the worker and its descendants retain the agent's standard streams.
  private lazy val launcher =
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
end SystemPerlProcessGroup
