package terret.grok

import terret.workspace.PersonalDirectories
import zio.Chunk

import java.nio.file.Path

/** Why a string is not a profile path. */
enum AbsPathError:
  case NotAbsolute
  case Illegal

/** An absolute path that can be quoted into a seatbelt profile. Controls are rejected. `"` and `\` are escaped. */
opaque type AbsPath = String

object AbsPath:
  def from(raw: String): Either[AbsPathError, AbsPath] =
    if !raw.startsWith("/") || raw.isEmpty then Left(AbsPathError.NotAbsolute)
    else if raw.exists(illegal) then Left(AbsPathError.Illegal)
    else Right(raw)

  extension (path: AbsPath) def text: String = path

  private def illegal(ch: Char): Boolean =
    ch < ' ' || ch == '\u007f'
end AbsPath

final case class SeatbeltAccess(
    reads: Chunk[AbsPath],
    writes: Chunk[AbsPath],
    ancestors: Chunk[AbsPath],
    links: Chunk[AbsPath] = Chunk.empty,
)

object SeatbeltAccess:
  val empty: SeatbeltAccess = SeatbeltAccess(Chunk.empty, Chunk.empty, Chunk.empty)

/** Ambient access precedes protected subtree denies. Session grants may override those denies, while credential files
  * stay closed even inside a session grant.
  */
final case class SeatbeltPolicy(
    ambient: SeatbeltAccess,
    network: Boolean,
    deniedFiles: Chunk[AbsPath] = Chunk.empty,
    protectedRoots: Chunk[AbsPath] = Chunk.empty,
    session: SeatbeltAccess = SeatbeltAccess.empty,
    closedPorts: Chunk[Int] = Chunk.empty,
)

object SeatbeltProfile:
  private[grok] def protectedRoots(home: RootPaths): Either[AbsPathError, Chunk[AbsPath]] =
    val personal = home.aliases.toChunk.flatMap { path =>
      PersonalDirectories.macOS.map(name => s"${path.text.stripSuffix("/")}/$name")
    }
    (personal :+ "/Volumes").foldLeft[Either[AbsPathError, Chunk[AbsPath]]](Right(Chunk.empty)) { (found, raw) =>
      for
        paths <- found
        path  <- AbsPath.from(raw)
      yield paths :+ path
    }

  def render(policy: SeatbeltPolicy): String =
    render(policy, DenialTag.probe)

  def render(policy: SeatbeltPolicy, tag: DenialTag): String =
    val body =
      preamble(tag) ++
        allows(policy.ambient) ++
        policy.protectedRoots.flatMap { path =>
          val subpath = s"""(subpath ${quote(path)}) (with message "${tag.text}")"""
          Chunk(s"(deny file-read* $subpath)", s"(deny file-write* $subpath)")
        } ++
        allows(policy.session) ++
        policy.deniedFiles.map(path => s"(deny file-read* (literal ${quote(path)}))") ++
        policy.deniedFiles.map(path => s"(deny file-write* (literal ${quote(path)}))") ++
        (if policy.network then Chunk("(allow network*)") else Chunk.empty) ++
        closed(policy.closedPorts)
    body.mkString("", "\n", "\n")

  private def allows(access: SeatbeltAccess): Chunk[String] =
    access.reads.map(path => s"(allow file-read* (subpath ${quote(path)}))") ++
      access.writes.map(path => s"(allow file-write* (subpath ${quote(path)}))") ++
      access.ancestors.map(path => s"(allow file-read-metadata (literal ${quote(path)}))") ++
      access.links.map(path => s"(allow file-read-data (require-all (literal ${quote(path)}) (vnode-type SYMLINK)))")

  def quote(path: AbsPath): String =
    val escaped = path.text.flatMap {
      case '\\' => "\\\\"
      case '"'  => "\\\""
      case ch   => ch.toString
    }
    "\"" + escaped + "\""

  /** Parents of `path`, not `path` itself. `getcwd` stats them. Their contents stay closed. */
  def ancestors(path: AbsPath): Chunk[AbsPath] =
    def go(current: Path): Chunk[AbsPath] =
      Option(current.getParent) match
        case None         => Chunk.empty
        case Some(parent) =>
          AbsPath.from(parent.toString) match
            case Right(abs) =>
              val rest = if parent.toString == "/" then Chunk.empty else go(parent)
              abs +: rest
            case Left(AbsPathError.NotAbsolute) => Chunk.empty
            case Left(AbsPathError.Illegal)     => Chunk.empty
    go(Path.of(path.text))

  private def preamble(tag: DenialTag): Chunk[String] =
    Chunk(
      "(version 1)",
      // The message is the per-command tag. Allow rules stay after this line, so they still win.
      s"""(deny default (with message "${tag.text}"))""",
      "(allow process*)",
      "(allow signal)",
      "(allow sysctl*)",
      // Bootstrap and per-pid registration. Lookups of named services are the allowlist below.
      "(allow mach-bootstrap)",
      "(allow mach-register (local-name-prefix \"\"))",
    ) ++ MachLookup.rules ++ Chunk(
      "(allow system*)",
      "(allow file-map-executable)",
      "(allow file-ioctl (literal \"/dev/null\"))",
      "(allow file-ioctl (literal \"/dev/dtracehelper\"))",
      // Seatbelt's FIFO vnode type. Inherited stdout and stderr are pipes, and a
      // deny-default profile kills the process when it writes them.
      "(allow file-write-data (vnode-type 7))",
      "(allow file-read-data (vnode-type 7))",
      "(allow file-write* (literal \"/dev/null\"))",
      "(allow file-write* (literal \"/dev/dtracehelper\"))",
      // Absolute lookup needs the root directory inode. A subpath of /usr does not cover it.
      "(allow file-read* (literal \"/\"))",
    )

  /** Loopback only. These lines follow `(allow network*)`, so a network grant does not reopen them. */
  private def closed(ports: Chunk[Int]): Chunk[String] =
    ports.distinct.filter(port => port >= 1 && port <= 65535).flatMap { port =>
      Chunk(
        s"""(deny network-outbound (remote tcp "127.0.0.1:$port"))""",
        s"""(deny network-outbound (remote tcp "localhost:$port"))""",
        s"""(deny network-outbound (remote tcp "[::1]:$port"))""",
      )
    }
end SeatbeltProfile
