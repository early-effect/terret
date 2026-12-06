package terret.session

import terret.permission.Permission
import zio.json.ast.Json
import zio.{Chunk, Random, UIO, ZIO}

import scala.annotation.{publicInBinary, unused}

/** An unguessable id for the GitHub server declared on one session's ACP connection. */
opaque type SessionGhId = String

/** An unguessable witness that the call arrived on the connection that declared the server. */
opaque type SessionGhConnection = String

object SessionGhId:
  def from(raw: String): Option[SessionGhId] =
    Option.when(SessionGhToken.wellFormed(raw))(raw)

  def mint: UIO[SessionGhId] = SessionGhToken.mint

  @publicInBinary private[terret] def trusted(raw: String): SessionGhId = raw

  extension (id: SessionGhId) def value: String = id
end SessionGhId

object SessionGhConnection:
  def from(raw: String): Option[SessionGhConnection] =
    Option.when(SessionGhToken.wellFormed(raw))(raw)

  def mint: UIO[SessionGhConnection] = SessionGhToken.mint

  @publicInBinary private[terret] def trusted(raw: String): SessionGhConnection = raw

  extension (connection: SessionGhConnection) def value: String = connection
end SessionGhConnection

/** Bearer for one session's HTTP GitHub server. It is not a path, a file, or an environment variable. */
opaque type SessionGhCredential = String

object SessionGhCredential:
  def from(raw: String): Option[SessionGhCredential] =
    Option.when(SessionGhToken.wellFormed(raw))(raw)

  def mint: UIO[SessionGhCredential] = SessionGhToken.mint

  @publicInBinary private[terret] def trusted(raw: String): SessionGhCredential = raw

  extension (credential: SessionGhCredential) def value: String = credential
end SessionGhCredential

/** What a presented bearer is allowed to do. An opening session and a settled turn stay `Live` when the session's
  * grants cover the binding. Closure and a revoked bearer do not.
  */
enum SessionGhAdmission:
  case Live(id: SessionGhId, connection: SessionGhConnection, session: SessionId)
  case Foreign
  case Revoked
  case Closed(session: SessionId)
  case Unknown
  case Unavailable

private object SessionGhToken:
  val Length = 32

  def wellFormed(raw: String): Boolean =
    raw.length == Length && raw.forall(hex)

  def mint: UIO[String] =
    Random.nextBytes(16).map(hexBytes)

  private def hex(ch: Char): Boolean =
    (ch >= '0' && ch <= '9') || (ch >= 'a' && ch <= 'f')

  private def hexBytes(bytes: Chunk[Byte]): String =
    bytes.foldLeft("") { (text, byte) =>
      val value = byte & 0xff
      text + Character.forDigit(value >>> 4, 16) + Character.forDigit(value & 0x0f, 16)
    }
end SessionGhToken

/** What a session-bound GitHub call returned. A refusal is not an MCP tool result. `Noted` has no JSON-RPC body. */
enum SessionGhOutcome:
  case Reply(message: Json)
  case Noted
  case Refused(detail: String)

/** Session-scoped GitHub tools. The harness supplies the connection. This type does not know ACP. */
trait SessionGhPort:
  def bind(session: SessionId, allow: Set[Permission], connection: SessionGhConnection): UIO[Option[SessionGhId]]

  /** Move a live binding onto the connection that is about to declare it again. */
  def adopt(id: SessionGhId, connection: SessionGhConnection): UIO[Boolean]

  /** The session's HTTP bearer. The same value is returned until `revoke`. `None` is an unknown id. */
  def issue(id: SessionGhId): UIO[Option[SessionGhCredential]]

  /** A bearer this process issued, a bearer it revoked, or a bearer it does not know. */
  def admit(credential: SessionGhCredential): UIO[SessionGhAdmission]

  def revoke(id: SessionGhId): UIO[Unit]

  /** Revoke the bearer bound to `session`, if this process still has one. */
  def revokeSession(@unused session: SessionId): UIO[Unit] = ZIO.unit

  def handle(id: SessionGhId, connection: SessionGhConnection, message: Json): UIO[SessionGhOutcome]
end SessionGhPort

object SessionGhPort:
  val serverName: String = "terret-github"

  val closed: SessionGhPort = new:
    def bind(session: SessionId, allow: Set[Permission], connection: SessionGhConnection): UIO[Option[SessionGhId]] =
      ZIO.none

    def adopt(id: SessionGhId, connection: SessionGhConnection): UIO[Boolean] =
      ZIO.succeed(false)

    def issue(id: SessionGhId): UIO[Option[SessionGhCredential]] =
      ZIO.none

    def admit(credential: SessionGhCredential): UIO[SessionGhAdmission] =
      ZIO.succeed(SessionGhAdmission.Unavailable)

    def revoke(id: SessionGhId): UIO[Unit] =
      ZIO.unit

    def handle(id: SessionGhId, connection: SessionGhConnection, message: Json): UIO[SessionGhOutcome] =
      ZIO.succeed(SessionGhOutcome.Refused("GitHub tools are not available on this process"))
end SessionGhPort
