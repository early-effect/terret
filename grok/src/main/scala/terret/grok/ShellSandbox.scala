package terret.grok

import terret.git.GitLayout
import terret.permission.{Ceiling, Permission}
import terret.proc.ChildEnv
import terret.workspace.Workspace
import zio.{Chunk, Fiber, IO, Promise, Ref, Scope, UIO, ZIO, ZLayer}

import java.io.{ByteArrayOutputStream, IOException, InputStream, OutputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, InvalidPathException, Path}
import java.util.concurrent.{CompletableFuture, TimeUnit}
import scala.jdk.CollectionConverters.*

/** Why a confined command did not produce an exit code. */
enum SandboxError:
  case Unavailable
  case BadPath(path: String)
  case Rejected
  case TooLarge

  /** The command was still running when `terret.command.timeout` elapsed. */
  case TimedOut

  def explain(name: String): String =
    this match
      case Unavailable   => s"$name cannot be sandboxed on this host"
      case BadPath(path) => s"$name cannot be sandboxed at $path"
      case Rejected      => s"$name cannot be sandboxed"
      case TooLarge      => s"$name cannot be sandboxed"
      case TimedOut      =>
        s"$name hit terret.command.timeout and was stopped. Run the command in the foreground and wait for its exit code."
end SandboxError

final case class ShellBounds(
    cwd: Path,
    reads: Chunk[Path],
    writes: Chunk[Path],
    network: Boolean,
    writable: Boolean,
)

object ShellBounds:
  def of(
      ceiling: Ceiling,
      workspace: Workspace,
      readRoots: Chunk[Workspace],
      writeRoots: Chunk[Workspace],
      cwd: Path,
  ): ShellBounds =
    val reads  = (workspace +: readRoots).map(_.path)
    val writes =
      if ceiling.allow.contains(Permission.WriteWorkspace) then (workspace +: writeRoots).map(_.path)
      else Chunk.empty
    ShellBounds(
      cwd,
      reads,
      writes,
      ceiling.allow.contains(Permission.Network),
      ceiling.allow.contains(Permission.WriteWorkspace),
    )

final case class SandboxOutput(code: Int, stdout: String, stderr: String)

trait SandboxHandle:
  def snapshot: UIO[(String, Boolean, Option[Int])]
  def awaitExit: IO[SandboxError, Int]
  def kill: UIO[Unit]
  private[grok] def retirementReady: UIO[Boolean] = snapshot.map(_._3.isDefined)

/** Runs a command inside the session roots.
  *
  * `profile` renders the policy and does not start a process. `run` waits. A non-zero exit is data. When this host
  * cannot apply a profile, every call fails with `Unavailable` and no process is started.
  *
  * `sandbox.run(Chunk("/bin/sh", "-c", "pwd"), bounds)`
  */
trait ShellSandbox:
  def profile(bounds: ShellBounds): IO[SandboxError, String]
  def run(argv: Chunk[String], bounds: ShellBounds): IO[SandboxError, SandboxOutput]
  def start(argv: Chunk[String], bounds: ShellBounds, limit: Int, tag: DenialTag): IO[SandboxError, SandboxHandle]

  /** Temp variables for commands this sandbox runs. Empty when this value holds no directory. */
  def launchEnv: UIO[Map[String, String]] =
    ZIO.succeed(Map.empty)
end ShellSandbox

object ShellSandbox:
  val OutputCap: Int = 1000000

  val ready: ShellSandbox   = Ready
  val missing: ShellSandbox = Missing

  /** One sandbox and its temp directory. The directory is removed when the scope closes.
    *
    * `project` fences linked-worktree Git metadata. `worktreeRoot` is an optional second boundary for checkout
    * discovery only. Neither is a general filesystem grant.
    */
  def make(
      home: Path,
      project: Option[Path] = None,
      worktreeRoot: Option[Path] = None,
      closedPorts: Chunk[Int] = Chunk.empty,
  ): ZIO[Scope, SandboxError, ShellSandbox] =
    ZIO.acquireRelease(openTemp)(path => SessionTemp.remove(Path.of(path.text))).flatMap { temp =>
      Ref.make(Noted.empty).map(noted => Live(home, temp, noted, project, worktreeRoot, closedPorts))
    }

  def layer(project: Option[Path] = None): ZLayer[Any, SandboxError, ShellSandbox] =
    ZLayer.scoped(make(FileRoots.home, project))

  private def openTemp: IO[SandboxError, AbsPath] =
    SessionTemp.openDefault.flatMap { made =>
      ZIO
        .fromEither(AbsPath.from(made.toString))
        .mapError {
          case AbsPathError.NotAbsolute => SandboxError.BadPath(made.toString)
          case AbsPathError.Illegal     => SandboxError.BadPath(made.toString)
        }
        .tapError(_ => SessionTemp.remove(made))
    }

  def available: Boolean =
    val mac = Option(System.getProperty("os.name")).exists(_.toLowerCase.contains("mac"))
    mac && executable

  def skipReason(present: Boolean): Option[String] =
    if present then None else Some("sandbox-exec is missing")

  /** `sandbox-exec -p <profile> -- <argv>`. The profile is one element. Nothing is interpolated. */
  def confined(profile: String, argv: Chunk[String]): Chunk[String] =
    Chunk("/usr/bin/sandbox-exec", "-p", profile, "--") ++ argv

  private def executable: Boolean =
    try Files.isExecutable(Path.of("/usr/bin/sandbox-exec"))
    catch case _: IOException | _: SecurityException | _: InvalidPathException => false

  private object Ready extends ShellSandbox:
    private val text =
      SeatbeltProfile.render(SeatbeltPolicy(SeatbeltAccess.empty, network = false))

    def profile(bounds: ShellBounds): IO[SandboxError, String] =
      ZIO.succeed(text)

    def run(argv: Chunk[String], bounds: ShellBounds): IO[SandboxError, SandboxOutput] =
      ZIO.dieMessage("ShellSandbox.ready does not run a command")

    def start(argv: Chunk[String], bounds: ShellBounds, limit: Int, tag: DenialTag): IO[SandboxError, SandboxHandle] =
      ZIO.dieMessage("ShellSandbox.ready does not run a command")
  end Ready

  private object Missing extends ShellSandbox:
    def profile(bounds: ShellBounds): IO[SandboxError, String] =
      ZIO.fail(SandboxError.Unavailable)

    def run(argv: Chunk[String], bounds: ShellBounds): IO[SandboxError, SandboxOutput] =
      ZIO.fail(SandboxError.Unavailable)

    def start(argv: Chunk[String], bounds: ShellBounds, limit: Int, tag: DenialTag): IO[SandboxError, SandboxHandle] =
      ZIO.fail(SandboxError.Unavailable)
  end Missing

  private val SystemReads: Chunk[String] = Chunk(
    "/usr",
    "/bin",
    "/sbin",
    "/System",
    "/Library",
    "/dev",
    "/opt/homebrew",
    "/usr/local",
    "/private/var/select",
    "/var/select",
    // Both spellings. /etc links to private/etc. A subpath of either parent would open the rest of that directory.
    "/private/etc/ssl",
    "/etc/ssl",
  )

  /** Reads, writes, ancestors, and link literals for one command. Caches are writable only when `writable` is set. The
    * temp directory is writable either way. `hooks` is read-only, including when `writable` is set. `existingSystem`
    * reports which system paths are present.
    */
  private[grok] def policyOf(
      reads: Chunk[AbsPath],
      writes: Chunk[AbsPath],
      cwd: AbsPath,
      network: Boolean,
      writable: Boolean,
      jdk: Option[Granted],
      sbt: Option[Granted],
      caches: Chunk[CacheGrant],
      temp: Option[AbsPath],
      existingSystem: String => Option[AbsPath],
      git: GitSeat = GitSeat.empty,
      hooks: Option[AbsPath] = None,
      sessionAliases: Chunk[RootPaths] = Chunk.empty,
      cwdAliases: Option[RootPaths] = None,
      protectedRoots: Chunk[AbsPath] = Chunk.empty,
      closedPorts: Chunk[Int] = Chunk.empty,
  ): SeatbeltPolicy =
    val toolReads    = rootOf(jdk) ++ rootOf(sbt)
    val toolLinks    = linkOf(jdk) ++ linkOf(sbt)
    val cacheReads   = caches.map(_.root)
    val cacheWrites  = if writable then cacheReads else Chunk.empty
    val tempPaths    = temp.fold(Chunk.empty[AbsPath])(path => Chunk(path))
    val hookReads    = hooks.fold(Chunk.empty[AbsPath])(Chunk(_))
    val system       = SystemReads.flatMap(existingSystem)
    val ambientReads = dedup(system ++ toolReads ++ cacheReads ++ tempPaths ++ git.reads ++ hookReads)
    val ambientReach = reach(ambientReads)
    val cwdReach     =
      cwdAliases.fold(Reach(SeatbeltProfile.ancestors(cwd), Chunk.empty))(paths => Reach(paths.ancestors, paths.links))
    val sessionReads = dedup(reads ++ writes)
    val sessionReach = reach(sessionReads)
    val sessionLinks = sessionAliases.flatMap(_.links)
    SeatbeltPolicy(
      ambient = SeatbeltAccess(
        ambientReads,
        dedup(cacheWrites ++ tempPaths ++ git.writes),
        dedup(cwdReach.ancestors ++ ambientReach.ancestors ++ toolLinks ++ cwdReach.links),
        dedup(ambientReach.links ++ toolLinks ++ cwdReach.links),
      ),
      network = network,
      deniedFiles = secrets(caches),
      protectedRoots = protectedRoots,
        session = SeatbeltAccess(
        sessionReads,
        dedup(writes),
        dedup(sessionReach.ancestors ++ sessionAliases.flatMap(_.ancestors) ++ sessionLinks),
        dedup(sessionReach.links ++ sessionLinks),
      ),
      closedPorts = closedPorts,
    )

  private def reach(paths: Chunk[AbsPath]): Reach =
    paths.foldLeft(Reach(Chunk.empty, Chunk.empty)) { (acc, path) =>
      Option(Path.of(path.text).getParent) match
        case None         => acc
        case Some(parent) =>
          val next = parentsOf(parent)
          Reach(acc.ancestors ++ next.ancestors, acc.links ++ next.links)
    }

  private def rootOf(grant: Option[Granted]): Chunk[AbsPath] =
    grant.fold(Chunk.empty[AbsPath])(got => Chunk(got.root))

  private def linkOf(grant: Option[Granted]): Chunk[AbsPath] =
    grant.fold(Chunk.empty[AbsPath])(got => Chunk(got.link))

  private def secrets(caches: Chunk[CacheGrant]): Chunk[AbsPath] =
    caches.flatMap { grant =>
      grant.dir match
        case CacheDir.Maven => names(grant.root, Chunk("settings.xml", "settings-security.xml"))
        case CacheDir.Ivy   => names(grant.root, Chunk(".credentials"))
        case CacheDir.Histos | CacheDir.CacheHistos | CacheDir.Coursier | CacheDir.MacCoursier | CacheDir.CacheSbt =>
          Chunk.empty
    }

  private def names(root: AbsPath, files: Chunk[String]): Chunk[AbsPath] =
    files.flatMap(file => child(root, file))

  private def child(root: AbsPath, name: String): Chunk[AbsPath] =
    AbsPath.from(root.text + "/" + name) match
      case Right(path)                    => Chunk(path)
      case Left(AbsPathError.NotAbsolute) => Chunk.empty
      case Left(AbsPathError.Illegal)     => Chunk.empty

  private def existing(raw: String): Option[AbsPath] =
    val path = Path.of(raw)
    if Files.exists(path) then AbsPath.from(path.toAbsolutePath.normalize.toString).toOption else None

  // A subpath allow does not cover its parents, so lookup stops at the first missing one.
  // readlink of a symlink parent is file-read-data. Metadata alone never reaches /var/select.
  private def parentsOf(start: Path): Reach =
    val text = start.toString
    if text == "/" then Reach(Chunk.empty, Chunk.empty)
    else
      val above =
        Option(start.getParent) match
          case None         => Reach(Chunk.empty, Chunk.empty)
          case Some(parent) => parentsOf(parent)
      val linked = Files.isSymbolicLink(start)
      (linked, AbsPath.from(text)) match
        case (true, Right(path))                 => Reach(path +: above.ancestors, path +: above.links)
        case (false, Right(path))                => Reach(path +: above.ancestors, above.links)
        case (_, Left(AbsPathError.NotAbsolute)) => above
        case (_, Left(AbsPathError.Illegal))     => above

  private def dedup(paths: Chunk[AbsPath]): Chunk[AbsPath] =
    paths.foldLeft(Chunk.empty[AbsPath])((acc, path) => if acc.contains(path) then acc else acc :+ path)

  private final case class Reach(ancestors: Chunk[AbsPath], links: Chunk[AbsPath])

  private final case class Noted(
      jdk: Option[String],
      sbt: Option[String],
      caches: Chunk[String],
      git: Option[String],
      hooks: Option[String],
  )

  private object Noted:
    val empty: Noted = Noted(None, None, Chunk.empty, None, None)

  private final class Live(
      home: Path,
      temp: AbsPath,
      noted: Ref[Noted],
      project: Option[Path],
      worktreeRoot: Option[Path],
      closedPorts: Chunk[Int],
  ) extends ShellSandbox:
    override def launchEnv: UIO[Map[String, String]] =
      zio.System
        .env(SessionLaunch.JdkOptions)
        .orElseSucceed(None)
        .map { prior =>
          SessionLaunch.env(temp, prior.map(_.trim).filter(_.nonEmpty))
        }

    def profile(bounds: ShellBounds): IO[SandboxError, String] =
      prepare(bounds, DenialTag.probe).map(_.text)

    def run(argv: Chunk[String], bounds: ShellBounds): IO[SandboxError, SandboxOutput] =
      if argv.isEmpty then ZIO.fail(SandboxError.Rejected)
      else
        DenialTag.mint("run").flatMap {
          case None      => ZIO.fail(SandboxError.Rejected)
          case Some(tag) =>
            ZIO.scoped:
              ZIO.acquireRelease(open(argv, bounds, tag, combined = false))(stop).flatMap(collect)
        }

    def start(argv: Chunk[String], bounds: ShellBounds, limit: Int, tag: DenialTag): IO[SandboxError, SandboxHandle] =
      if argv.isEmpty || limit < 1 then ZIO.fail(SandboxError.Rejected)
      else
        ZIO.uninterruptibleMask { restore =>
          restore(open(argv, bounds, tag, combined = true)).flatMap { process =>
            for
              buffer   <- Ref.make(Captured.empty)
              exit     <- Promise.make[Nothing, Int]
              observed <- Ref.make(Set.empty[ProcessHandle])
              fiber    <- pump(process, buffer, limit, exit).forkDaemon
            yield LiveHandle(process, buffer, exit, fiber, observed)
          }
        }

    private def prepare(bounds: ShellBounds, tag: DenialTag): IO[SandboxError, Prepared] =
      if !ShellSandbox.available then ZIO.fail(SandboxError.Unavailable)
      else
        for
          homePaths      <- rootsOf(home)
          protectedRoots <- ZIO
            .fromEither(SeatbeltProfile.protectedRoots(homePaths))
            .mapError(_ => SandboxError.BadPath(home.toString))
          cwd    <- rootsOf(bounds.cwd)
          reads  <- ZIO.foreach(bounds.reads)(rootsOf)
          writes <- ZIO.foreach(bounds.writes)(rootsOf)
          host   <- hostGrants
          git    <- gitSeat(Path.of(cwd.resolved.text), bounds.writable)
          hooks  <- hooksGrant
          policy <- assembled(reads, writes, cwd, bounds, host, git, hooks, protectedRoots)
        yield Prepared(SeatbeltProfile.render(policy, tag), Path.of(cwd.resolved.text), temp)

    private def assembled(
        reads: Chunk[RootPaths],
        writes: Chunk[RootPaths],
        cwd: RootPaths,
        bounds: ShellBounds,
        host: HostGrants,
        git: GitSeat,
        hooks: Option[AbsPath],
        protectedRoots: Chunk[AbsPath],
    ): IO[SandboxError, SeatbeltPolicy] =
      // A path that cannot be stated refuses the command. It is not a defect in the sandbox.
      ZIO
        .attemptBlocking(
          policyOf(
            reads.flatMap(_.aliases.toChunk),
            writes.flatMap(_.aliases.toChunk),
            cwd.resolved,
            bounds.network,
            bounds.writable,
            host.jdk,
            host.sbt,
            host.caches,
            Some(temp),
            existing,
            git,
            hooks,
            sessionAliases = reads ++ writes,
            cwdAliases = Some(cwd),
            protectedRoots = protectedRoots,
            closedPorts = closedPorts,
          )
        )
        .refineOrDie { case _: IOException | _: SecurityException | _: InvalidPathException =>
          SandboxError.Unavailable
        }

    private def rootsOf(path: Path): IO[SandboxError, RootPaths] =
      RootPaths.resolve(path).mapError(_ => SandboxError.BadPath(path.toString))

    private def hostGrants: UIO[HostGrants] =
      for
        jdk    <- tool(JdkGrant.decide(home), _.explain)
        sbt    <- tool(SbtGrant.decide(home), _.explainSbt)
        looked <- CacheDir.survey(home)
        _      <- publish(jdk._2, sbt._2, looked._2)
      yield HostGrants(jdk._1, sbt._1, looked._1)

    private def tool(
        got: IO[JdkRefuse, Granted],
        explain: JdkRefuse => String,
    ): UIO[(Option[Granted], Option[String])] =
      got.foldZIO(
        {
          case JdkRefuse.Absent => ZIO.succeed((None, None))
          case why              => ZIO.succeed((None, Some(explain(why))))
        },
        grant => ZIO.succeed((Some(grant), None)),
      )

    private def gitSeat(workspace: Path, writable: Boolean): UIO[GitSeat] =
      GitLayout
        .locate(workspace, project, worktreeRoot = worktreeRoot)
        .foldZIO(
          fault => noteGit(fault.explain).as(GitSeat.empty),
          {
            case None        => ZIO.succeed(GitSeat.empty)
            case Some(found) =>
              GitGrant.seat(found, writable).foldZIO(fault => noteGit(fault.explain).as(GitSeat.empty), ZIO.succeed(_))
          },
        )

    private def noteGit(message: String): UIO[Unit] =
      noted
        .modify { prev =>
          if prev.git.contains(message) then (Chunk.empty, prev)
          else (Chunk(message), prev.copy(git = Some(message)))
        }
        .flatMap(lines => ZIO.foreachDiscard(lines)(ZIO.logInfo(_)))

    /** Absent is quiet. Any other refusal is logged once and adds no path. */
    private def hooksGrant: UIO[Option[AbsPath]] =
      HooksGrant
        .decide(home)
        .foldZIO(
          {
            case HooksRefuse.Absent => ZIO.succeed(None)
            case why                => noteHooks(why.explain).as(None)
          },
          path => ZIO.succeed(Some(path)),
        )

    private def noteHooks(message: String): UIO[Unit] =
      noted
        .modify { prev =>
          if prev.hooks.contains(message) then (Chunk.empty, prev)
          else (Chunk(message), prev.copy(hooks = Some(message)))
        }
        .flatMap(lines => ZIO.foreachDiscard(lines)(ZIO.logInfo(_)))

    private def publish(jdk: Option[String], sbt: Option[String], caches: Chunk[String]): UIO[Unit] =
      noted
        .modify { prev =>
          val next  = Noted(jdk, sbt, caches, prev.git, prev.hooks)
          val lines =
            fresh(prev.jdk, next.jdk) ++ fresh(prev.sbt, next.sbt) ++ next.caches.filterNot(prev.caches.contains)
          (lines, next)
        }
        .flatMap(lines => ZIO.foreachDiscard(lines)(ZIO.logInfo(_)))

    private def fresh(prev: Option[String], next: Option[String]): Chunk[String] =
      next match
        case Some(line) if !prev.contains(line) => Chunk(line)
        case _                                  => Chunk.empty

    private def open(
        argv: Chunk[String],
        bounds: ShellBounds,
        tag: DenialTag,
        combined: Boolean,
    ): IO[SandboxError, Process] =
      prepare(bounds, tag).flatMap(ready => spawn(ready.text, argv, ready.cwd, ready.temp, combined))

    private def spawn(
        profile: String,
        argv: Chunk[String],
        cwd: Path,
        temp: AbsPath,
        combined: Boolean,
    ): IO[SandboxError, Process] =
      ZIO
        .attemptBlockingInterrupt {
          val builder = new ProcessBuilder(ShellSandbox.confined(profile, argv).toList.asJava)
          builder.directory(cwd.toFile)
          builder.redirectErrorStream(combined)
          val env   = builder.environment()
          val path  = Option(env.get(ChildEnv.Path)).filter(_.nonEmpty)
          val prior = ChildEnv.inherited(env)
          ChildEnv.replace(env, ChildEnv.allowlist(path, prior, temp.text))
          val process = builder.start()
          close(process.getOutputStream)
          process
        }
        .refineToOrDie[IOException]
        .mapError(_ => SandboxError.Unavailable)

    private def close(out: OutputStream): Unit =
      try out.close()
      catch case _: IOException => ()

    private def stop(process: Process): UIO[Unit] =
      ZIO.attemptBlocking {
        val children = process.descendants()
        try children.forEach(child => child.destroy())
        finally children.close()
        process.destroy()
      }.ignore

    private def collect(process: Process): IO[SandboxError, SandboxOutput] =
      val code: IO[SandboxError, Int] =
        ZIO.attemptBlockingInterrupt(process.waitFor()).orDie
      val pipes: IO[SandboxError, (String, String)] =
        slurp(process.getInputStream).zipWithPar(slurp(process.getErrorStream))((out, err) => (out, err))
      pipes.zipWithPar(code) { (texts, status) =>
        val (out, err) = texts
        SandboxOutput(status, out, err)
      }

    private def slurp(in: InputStream): IO[SandboxError, String] =
      ZIO
        .attemptBlockingInterrupt {
          val out   = new ByteArrayOutputStream
          val buf   = new Array[Byte](8192)
          var extra = false
          var n     = in.read(buf)
          while n >= 0 do
            if !extra && out.size() + n <= ShellSandbox.OutputCap then out.write(buf, 0, n)
            else extra = true
            n = in.read(buf)
          if extra then Left(SandboxError.TooLarge)
          else Right(new String(out.toByteArray, StandardCharsets.UTF_8))
        }
        .refineToOrDie[IOException]
        .mapError(_ => SandboxError.Unavailable)
        .flatMap(ZIO.fromEither)

    private def pump(
        process: Process,
        buffer: Ref[Captured],
        limit: Int,
        exit: Promise[Nothing, Int],
    ): UIO[Unit] =
      drain(process.getInputStream, buffer, limit).catchAll(_ => ZIO.unit) *>
        ZIO.attemptBlockingInterrupt(process.waitFor()).orDie.flatMap(code => exit.succeed(code).unit)

    private def drain(in: InputStream, buffer: Ref[Captured], limit: Int): IO[IOException, Unit] =
      ZIO
        .attemptBlockingInterrupt {
          val buf = new Array[Byte](8192)
          val n   = in.read(buf)
          if n < 0 then None else Some(java.util.Arrays.copyOf(buf, n))
        }
        .refineToOrDie[IOException]
        .flatMap {
          case None       => ZIO.unit
          case Some(next) => buffer.update(_.add(next, limit)) *> drain(in, buffer, limit)
        }

    private final case class Prepared(text: String, cwd: Path, temp: AbsPath)

    private final case class HostGrants(jdk: Option[Granted], sbt: Option[Granted], caches: Chunk[CacheGrant])

    private final class LiveHandle(
        process: Process,
        buffer: Ref[Captured],
        exit: Promise[Nothing, Int],
        fiber: Fiber[Nothing, Unit],
        observed: Ref[Set[ProcessHandle]],
    ) extends SandboxHandle:
      def snapshot: UIO[(String, Boolean, Option[Int])] =
        tree.ignore *> buffer.get.zip(done).map { (got, code) => (got.text, got.truncated, code) }

      def awaitExit: IO[SandboxError, Int] =
        tree *> exit.await

      override private[grok] def retirementReady: UIO[Boolean] =
        (tree
          .zip(done)
          .flatMap { (children, code) =>
            ZIO.attemptBlocking(code.isDefined && children.forall(!_.isAlive)).orElseFail(SandboxError.Unavailable)
          })
          .orElseSucceed(false)

      def kill: UIO[Unit] =
        retirementReady.flatMap { ready =>
          if ready then ZIO.unit
          else stopTerminal.flatMap { code => fiber.interruptFork *> exit.succeed(code).unit }.ignore
        }.uninterruptible

      private def tree: IO[SandboxError, Set[ProcessHandle]] =
        ZIO
          .attemptBlocking {
            val stream = process.descendants()
            try stream.iterator().asScala.toSet
            finally stream.close()
          }
          .orElseFail(SandboxError.Unavailable)
          .flatMap(children => observed.updateAndGet(_ ++ children))

      private def stopTerminal: IO[SandboxError, Int] =
        tree.flatMap { children =>
          ZIO
            .attemptBlocking {
              // Process.destroy also closes streams and can block behind the output pump.
              val root = process.toHandle
              children.foreach(_.destroy())
              root.destroy()
              val stopped = process.waitFor(250, TimeUnit.MILLISECONDS)
              children.filter(_.isAlive).foreach(_.destroyForcibly())
              if !stopped then root.destroyForcibly()
              val active = (children + root).filter(_.isAlive)
              CompletableFuture.allOf(active.toList.map(_.onExit())*).get(2, TimeUnit.SECONDS)
              process.exitValue()
            }
            .orElseFail(SandboxError.Unavailable)
        }

      private def done: UIO[Option[Int]] =
        exit.poll.flatMap {
          case Some(waiting) => waiting.map(Some(_))
          case None          => ZIO.succeed(None)
        }
    end LiveHandle

    private final case class Captured(bytes: Array[Byte], truncated: Boolean):
      def text: String = new String(bytes, StandardCharsets.UTF_8)

      def add(next: Array[Byte], limit: Int): Captured =
        if truncated || next.isEmpty then this
        else if bytes.length >= limit then copy(truncated = true)
        else if bytes.length + next.length <= limit then Captured(bytes ++ next, truncated = false)
        else Captured(bytes ++ next.take(limit - bytes.length), truncated = true)
    end Captured

    private object Captured:
      val empty: Captured = Captured(Array.emptyByteArray, truncated = false)
  end Live
end ShellSandbox
