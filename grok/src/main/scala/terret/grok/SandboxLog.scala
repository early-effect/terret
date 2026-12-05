package terret.grok

import zio.json.*
import zio.json.ast.Json
import zio.stream.{ZChannel, ZPipeline, ZStream}
import zio.{Chunk, Exit, Ref, Scope, UIO, ZIO, durationInt}

import java.io.{IOException, InputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, InvalidPathException, Path}
import scala.jdk.CollectionConverters.*

/** Why a log line or the log stream itself cannot be used. `Garbled` is one line. The other two are the stream. */
enum LogError:
  case NeedsAdmin
  case Unavailable
  case Garbled

enum Detection:
  case On
  case Off(reason: LogError)

/** The sandboxed process named in a denial. `pid` is the kernel's, not terret's. */
final case class SandboxProcess(name: String, pid: Int)

/** One seatbelt denial. `path` is the absolute path the log printed, with `.` and `..` rejected. It is not looked up.
  */
final case class Denial(operation: String, path: String, process: SandboxProcess)

object Denial:
  /** The word a person reads. An operation outside the file and network forms stays the log's token. */
  def verb(operation: String): String =
    if operation.startsWith("file-read") then "read"
    else if operation.startsWith("file-write") then "write"
    else if operation.startsWith("network") then "network"
    else operation

/** Denials collected for one tag. `current` is what has been routed so far. */
trait DenialFeed:
  def current: UIO[Chunk[Denial]]

object DenialFeed:
  val empty: DenialFeed = new:
    def current: UIO[Chunk[Denial]] = ZIO.succeed(Chunk.empty)

/** One `log stream` for the server, or a quiet stand-in when that stream is not running.
  *
  * A failure here never fails a command. `listen` routes only an exact tag the caller registered.
  */
trait SandboxLog:
  def status: UIO[Detection]
  def listen(tag: DenialTag): ZIO[Scope, Nothing, DenialFeed]

object SandboxLog:
  val MaxLine: Int = 4096

  /** Tests and a harness that must not start `log`. No warning. */
  val quiet: SandboxLog = Inactive(LogError.Unavailable)

  def explain(reason: LogError): String =
    reason match
      case LogError.NeedsAdmin  => "log stream needs an administrator"
      case LogError.Unavailable => "log stream is unavailable"
      case LogError.Garbled     => "log stream returned a line terret could not read"

  def inactive(reason: LogError): UIO[SandboxLog] =
    ZIO.logWarning(s"sandbox denial detection is off: ${explain(reason)}").as(Inactive(reason))

  /** Starts the shared reader in this scope. When the stream cannot be started, detection is off and the effect
    * succeeds.
    */
  def spawn: ZIO[Scope, Nothing, SandboxLog] =
    suppressed.zip(executable).flatMap { (off, present) =>
      if off || !present then inactive(LogError.Unavailable)
      else arm.catchAll(inactive)
    }

  def parse(line: String): Either[LogError, (DenialTag, Denial)] =
    if line.length > MaxLine || line.exists(_ == '\u0000') then Left(LogError.Garbled)
    else
      val text = if line.endsWith("\r") then line.dropRight(1) else line
      diagnostic(text) match
        case Some(reason) => Left(reason)
        case None         =>
          messageOf(text) match
            case None          => Left(LogError.Garbled)
            case Some(message) =>
              if message.length > MaxLine || message.exists(control) then Left(LogError.Garbled)
              else readDenial(message)

  private[grok] def acceptLine(line: String, feed: SandboxFeed, state: Ref[Detection]): UIO[Unit] =
    state.get.flatMap {
      case Detection.Off(_) => ZIO.unit
      case Detection.On     =>
        parse(line) match
          case Right((tag, denial))   => feed.publish(tag, denial)
          case Left(LogError.Garbled) => ZIO.unit
          case Left(reason)           => mark(state, reason)
    }

  private[grok] def attached(feed: SandboxFeed, state: Ref[Detection]): SandboxLog =
    Attached(feed, state)

  private def arm: ZIO[Scope, LogError, SandboxLog] =
    for
      feed  <- SandboxFeed.make
      state <- Ref.make[Detection](Detection.On)
      _     <- supervise(open)(stop)(readAll(_, feed, state))
    yield Attached(feed, state)

  private[grok] def supervise[E, A](acquire: ZIO[Any, E, A])(stop: A => UIO[Unit])(
      read: A => UIO[Unit]
  ): ZIO[Scope, E, Unit] =
    ZIO.acquireRelease {
      for
        workers  <- Scope.make
        resource <- acquire
        _        <- ZIO.suspendSucceed(read(resource)).interruptible.forkIn(workers)
      yield (resource, workers)
    } { (resource, workers) =>
      stop(resource).ensuring(workers.close(Exit.unit))
    }.unit

  private def readAll(process: Process, feed: SandboxFeed, state: Ref[Detection]): UIO[Unit] =
    pump(process.getInputStream, feed, state).zipPar(pump(process.getErrorStream, feed, state)) *>
      ZIO.attemptBlockingInterrupt(process.waitFor()).orDie *>
      mark(state, LogError.Unavailable)

  private def pump(in: InputStream, feed: SandboxFeed, state: Ref[Detection]): UIO[Unit] =
    ZStream
      .fromInputStream(in)
      .via(lines)
      .foreach {
        case Read.TooLong     => ZIO.unit
        case Read.Text(value) => acceptLine(value, feed, state)
      }
      .catchAll(_ => mark(state, LogError.Unavailable))

  private def mark(state: Ref[Detection], reason: LogError): UIO[Unit] =
    state
      .modify {
        case Detection.On => (true, Detection.Off(reason))
        case kept         => (false, kept)
      }
      .flatMap {
        case false => ZIO.unit
        case true  => ZIO.logWarning(s"sandbox denial detection is off: ${explain(reason)}")
      }

  private def open: ZIO[Any, LogError, Process] =
    ZIO
      .attemptBlockingInterrupt {
        val builder = new ProcessBuilder(Argv.toList.asJava)
        builder.redirectErrorStream(false)
        builder.start()
      }
      .refineToOrDie[IOException]
      .mapError(_ => LogError.Unavailable)

  private def stop(process: Process): UIO[Unit] =
    val exited     = ZIO.attemptBlockingInterrupt(process.waitFor()).ignore.interruptible
    val signal     = ZIO.attemptBlocking(process.toHandle.destroy()).ignore
    val force      = ZIO.attemptBlocking(process.toHandle.destroyForcibly()).ignore
    val closePipes = close(process.getInputStream) *> close(process.getErrorStream) *>
      close(process.getOutputStream)
    (signal *> exited.timeout(1.second).flatMap {
      case Some(_) => ZIO.unit
      case None    => force *> exited
    }).ensuring(closePipes)

  private def close(stream: java.io.Closeable): UIO[Unit] =
    ZIO.attemptBlocking(stream.close()).ignore

  /** Lines of at most `MaxLine` bytes. A longer line is discarded through its newline and is not parsed. A final line
    * with no newline is kept.
    */
  private[grok] def lines: ZPipeline[Any, Nothing, Byte, Read] =
    ZPipeline.fromChannel(reading(Split(Chunk.empty, false)))

  private[grok] enum Read:
    case TooLong
    case Text(value: String)

  private final case class Split(buffer: Chunk[Byte], over: Boolean)

  private val Newline: Byte = '\n'.toByte

  private def reading(state: Split): ZChannel[Any, Nothing, Chunk[Byte], Any, Nothing, Chunk[Read], Any] =
    ZChannel.readWithCause(
      (chunk: Chunk[Byte]) =>
        val (next, parts) = chunk.mapAccum(state)(step)
        ZChannel.write(parts.flatten) *> reading(next)
      ,
      cause => ZChannel.refailCause(cause),
      (_: Any) => ZChannel.write(finish(state)),
    )

  private def step(state: Split, byte: Byte): (Split, Chunk[Read]) =
    if byte == Newline then (Split(Chunk.empty, false), Chunk.single(taken(state)))
    else if state.over then (state, Chunk.empty)
    else if state.buffer.length == MaxLine then (Split(Chunk.empty, true), Chunk.empty)
    else (Split(state.buffer :+ byte, false), Chunk.empty)

  private def taken(state: Split): Read =
    if state.over then Read.TooLong else Read.Text(decode(state.buffer))

  private def finish(state: Split): Chunk[Read] =
    if state.over then Chunk.single(Read.TooLong)
    else if state.buffer.isEmpty then Chunk.empty
    else Chunk.single(Read.Text(decode(state.buffer)))

  private def decode(bytes: Chunk[Byte]): String =
    new String(bytes.toArray, StandardCharsets.UTF_8)

  private val Argv: Chunk[String] = Chunk(
    "/usr/bin/log",
    "stream",
    "--style",
    "ndjson",
    "--predicate",
    // A denial that does not carry our tag is not a line we route.
    """eventMessage CONTAINS "Sandbox:" AND eventMessage CONTAINS " deny(" AND eventMessage CONTAINS "terret:"""",
  )

  private def suppressed: UIO[Boolean] =
    set("CI").zipWith(set("GITHUB_ACTIONS"))(_ || _)

  /** An unreadable variable is treated as set, so a blocked lookup leaves detection off. */
  private def set(name: String): UIO[Boolean] =
    zio.System.env(name).map(_.exists(_.nonEmpty)).orElseSucceed(true)

  private def executable: UIO[Boolean] =
    ZIO
      .attemptBlocking(Files.isExecutable(Path.of("/usr/bin/log")))
      .refineOrDie {
        case error: IOException          => error
        case error: SecurityException    => error
        case error: InvalidPathException => error
      }
      .orElseSucceed(false)

  private def diagnostic(line: String): Option[LogError] =
    if line == "log: Operation not permitted" then Some(LogError.NeedsAdmin)
    else if line == "log: Could not setup log stream: Operation not permitted" then Some(LogError.NeedsAdmin)
    else if line == "(log) log: client is not entitled to stream logs" then Some(LogError.NeedsAdmin)
    else if line == "log: You must be root to run this command, or have the com.apple.private.logging.stream entitlement"
    then Some(LogError.NeedsAdmin)
    else None

  private def messageOf(text: String): Option[String] =
    if text.startsWith("{") then eventMessage(text)
    else if text.startsWith("Sandbox: ") then Some(text)
    else
      val at = text.indexOf(" Sandbox: ")
      if at < 0 then None else Some(text.substring(at + 1))

  private def eventMessage(text: String): Option[String] =
    text.fromJson[Json] match
      case Right(obj: Json.Obj) =>
        obj.fields.collectFirst { case ("eventMessage", Json.Str(value)) => value }
      case _ => None

  private def readDenial(message: String): Either[LogError, (DenialTag, Denial)] =
    peel(message) match
      case None            => Left(LogError.Garbled)
      case Some(head, tag) =>
        headed(head) match
          case None                           => Left(LogError.Garbled)
          case Some(process, operation, path) =>
            if !operationOk(operation) || !pathOk(path) then Left(LogError.Garbled)
            else Right((tag, Denial(operation, path, process)))

  private def peel(message: String): Option[(String, DenialTag)] =
    wrapped(message, " (message: \"", "\")")
      .orElse(wrapped(message, ", Message: ", ""))
      .orElse(wrapped(message, " Message: ", ""))
      .orElse(wrapped(message, " (", ")"))

  private def wrapped(message: String, opener: String, closer: String): Option[(String, DenialTag)] =
    val closed = closer.isEmpty || message.endsWith(closer)
    if !closed then None
    else
      val end   = message.length - closer.length
      val start = message.lastIndexOf(opener)
      if start < 0 || start + opener.length >= end then None
      else
        val raw  = message.substring(start + opener.length, end)
        val head = message.substring(0, start)
        DenialTag.from(raw).toOption.map(tag => (head, tag))

  private def headed(head: String): Option[(SandboxProcess, String, String)] =
    val prefix = "Sandbox: "
    if !head.startsWith(prefix) then None
    else afterName(head.substring(prefix.length))

  private def afterName(rest: String): Option[(SandboxProcess, String, String)] =
    val open  = rest.indexOf('(')
    val close = rest.indexOf(')')
    if open <= 0 || close <= open then None
    else
      val name = rest.substring(0, open)
      val pid  = pidOf(rest.substring(open + 1, close))
      pid match
        case None     => None
        case Some(id) =>
          if !nameOk(name) || !region(rest, close, ") ") then None
          else afterDeny(rest.substring(close + 2), SandboxProcess(name, id))

  private def afterDeny(rest: String, process: SandboxProcess): Option[(SandboxProcess, String, String)] =
    if !rest.startsWith("deny(") then None
    else
      val close = rest.indexOf(')')
      if close <= "deny(".length || !digits(rest.substring("deny(".length, close)) then None
      else if !region(rest, close, ") ") then None
      else
        val tail  = rest.substring(close + 2)
        val space = tail.indexOf(' ')
        if space <= 0 || space == tail.length - 1 then None
        else Some((process, tail.substring(0, space), tail.substring(space + 1)))

  private def region(raw: String, index: Int, token: String): Boolean =
    index >= 0 && raw.regionMatches(index, token, 0, token.length)

  private def pidOf(raw: String): Option[Int] =
    if raw.isEmpty || raw.length > 10 || !digits(raw) then None
    else
      val value = raw.foldLeft(0L)((acc, ch) => acc * 10 + (ch - '0'))
      if value <= 0 || value > Int.MaxValue then None else Some(value.toInt)

  private def digits(raw: String): Boolean =
    raw.nonEmpty && raw.forall(_.isDigit)

  private def nameOk(raw: String): Boolean =
    raw.length >= 1 && raw.length <= 64 && raw.forall(nameChar)

  private def nameChar(ch: Char): Boolean =
    ch.isLetterOrDigit || ch == '.' || ch == '_' || ch == '+' || ch == '-'

  private def operationOk(raw: String): Boolean =
    raw.length >= 1 && raw.length <= 64 && raw.forall(opChar)

  private def opChar(ch: Char): Boolean =
    ch.isLetterOrDigit || ch == '-' || ch == '*'

  private def pathOk(raw: String): Boolean =
    raw == "/" ||
      (raw.length <= 1024 &&
        raw.startsWith("/") &&
        !raw.endsWith("/") &&
        !raw.endsWith(" ") &&
        !raw.contains("//") &&
        raw.forall(pathChar) &&
        !raw.split("/", -1).exists(part => part == "." || part == ".."))

  private def pathChar(ch: Char): Boolean =
    ch >= ' ' && ch != '\u007f' && ch != '"' && ch != '\\' && ch != '(' && ch != ')'

  private def control(ch: Char): Boolean =
    ch < ' ' || ch == '\u007f'

  private final class Inactive(reason: LogError) extends SandboxLog:
    def status: UIO[Detection] = ZIO.succeed(Detection.Off(reason))

    def listen(tag: DenialTag): ZIO[Scope, Nothing, DenialFeed] =
      ZIO.succeed(DenialFeed.empty)
  end Inactive

  private final class Attached(feed: SandboxFeed, state: Ref[Detection]) extends SandboxLog:
    def status: UIO[Detection] = state.get

    def listen(tag: DenialTag): ZIO[Scope, Nothing, DenialFeed] =
      feed.listen(tag)
  end Attached
end SandboxLog

/** Routes a denial only to the tag that was registered. The fiber dies with the subscription scope. */
private[grok] trait SandboxFeed:
  def listen(tag: DenialTag): ZIO[Scope, Nothing, DenialFeed]
  def publish(tag: DenialTag, denial: Denial): UIO[Unit]

private[grok] object SandboxFeed:
  val Cap: Int = 32

  def make: UIO[SandboxFeed] =
    Ref.make(Map.empty[DenialTag, Ref[Chunk[Denial]]]).map(Live(_))

  private final class Live(slots: Ref[Map[DenialTag, Ref[Chunk[Denial]]]]) extends SandboxFeed:
    def listen(tag: DenialTag): ZIO[Scope, Nothing, DenialFeed] =
      for
        box   <- Ref.make(Chunk.empty[Denial])
        added <- slots.modify { rows =>
          if rows.contains(tag) then (false, rows) else (true, rows.updated(tag, box))
        }
        _ <- ZIO.whenDiscard(added)(ZIO.addFinalizer(slots.update(_ - tag)))
        // The fiber is the subscription. publish writes the buffer itself so a poll does not wait on the scheduler.
        _ <- ZIO.whenDiscard(added)(ZIO.never.interruptible.forkScoped)
      yield if added then Box(box) else DenialFeed.empty

    def publish(tag: DenialTag, denial: Denial): UIO[Unit] =
      slots.get.flatMap { rows =>
        rows.get(tag) match
          case None      => ZIO.unit
          case Some(box) =>
            box.update { got =>
              if got.length >= Cap then got else got :+ denial
            }
      }
  end Live

  private final class Box(box: Ref[Chunk[Denial]]) extends DenialFeed:
    def current: UIO[Chunk[Denial]] = box.get
end SandboxFeed
