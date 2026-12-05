package terret.mcp

import terret.Terret
import terret.github.{Gh, GhAccess, GhGrant}
import terret.permission.Permission
import terret.session.{SessionGhConnection, SessionGhId, SessionGhOutcome, SessionGhPort, SessionId}
import zio.json.ast.Json
import zio.{IO, Ref, UIO, ZIO}

/** The process grant is the ceiling. The session allow is whether this session may use it. */
private[mcp] object SessionGhGrants:
  def intersect(allow: Set[Permission], process: GhAccess): GhAccess =
    val grants = List(
      Option.when(allow.contains(Permission.GitHubRead) && process.allows(GhGrant.Read))(GhGrant.Read),
      Option.when(allow.contains(Permission.GitHubWrite) && process.allows(GhGrant.Write))(GhGrant.Write),
    ).flatten
    GhAccess(grants.toSet)
end SessionGhGrants

/** Binds one unguessable server id to one terret session. Host jobs do not use this. */
trait SessionGh extends SessionGhPort:
  def install(terret: Terret, gh: Gh, access: GhAccess): UIO[Unit]

object SessionGh:
  val inactive: SessionGh = new:
    def install(terret: Terret, gh: Gh, access: GhAccess): UIO[Unit] =
      ZIO.unit

    def bind(session: SessionId, allow: Set[Permission], connection: SessionGhConnection): UIO[Option[SessionGhId]] =
      ZIO.none

    def adopt(id: SessionGhId, connection: SessionGhConnection): UIO[Boolean] =
      ZIO.succeed(false)

    def revoke(id: SessionGhId): UIO[Unit] =
      ZIO.unit

    def handle(id: SessionGhId, connection: SessionGhConnection, message: Json): UIO[SessionGhOutcome] =
      ZIO.succeed(SessionGhOutcome.Refused("GitHub tools are not available on this process"))

  def make: UIO[SessionGh] =
    for
      installed <- Ref.make(Option.empty[Installed])
      table     <- Ref.make(Table.empty)
    yield Live(installed, table)

  private final case class Installed(terret: Terret, gh: Gh, access: GhAccess)

  private final case class Bound(session: SessionId, connection: SessionGhConnection, grants: GhAccess)

  private final case class Table(byId: Map[SessionGhId, Bound], bySession: Map[SessionId, SessionGhId])

  private object Table:
    val empty: Table = Table(Map.empty, Map.empty)

  private final class Live(installed: Ref[Option[Installed]], table: Ref[Table]) extends SessionGh:
    def install(terret: Terret, gh: Gh, access: GhAccess): UIO[Unit] =
      installed.set(Some(Installed(terret, gh, access)))

    def bind(session: SessionId, allow: Set[Permission], connection: SessionGhConnection): UIO[Option[SessionGhId]] =
      for
        process <- installed.get.map(_.fold(GhAccess.empty)(_.access))
        grants = SessionGhGrants.intersect(allow, process)
        fresh <- SessionGhId.mint
        chosen <- table.modify { current =>
          current.bySession.get(session).flatMap(id => current.byId.get(id).map(id -> _)) match
            case Some((id, bound)) =>
              (Some(id), current.copy(byId = current.byId.updated(id, bound.copy(connection = connection))))
            case None if grants == GhAccess.empty =>
              (None, current)
            case None =>
              val bound = Bound(session, connection, grants)
              val next  = current.copy(
                byId = current.byId.updated(fresh, bound),
                bySession = current.bySession.updated(session, fresh),
              )
              (Some(fresh), next)
        }
      yield chosen

    def adopt(id: SessionGhId, connection: SessionGhConnection): UIO[Boolean] =
      table.modify { current =>
        current.byId.get(id) match
          case None => (false, current)
          case Some(bound) =>
            (true, current.copy(byId = current.byId.updated(id, bound.copy(connection = connection))))
      }

    def revoke(id: SessionGhId): UIO[Unit] =
      table.update { current =>
        current.byId.get(id) match
          case None => current
          case Some(bound) =>
            current.copy(byId = current.byId.removed(id), bySession = current.bySession.removed(bound.session))
      }.unit

    def handle(id: SessionGhId, connection: SessionGhConnection, message: Json): UIO[SessionGhOutcome] =
      table.get.flatMap { current =>
        current.byId.get(id) match
          case None =>
            ZIO.succeed(SessionGhOutcome.Refused("unknown or revoked GitHub server"))
          case Some(bound) if bound.connection != connection =>
            ZIO.succeed(SessionGhOutcome.Refused("GitHub server was declared on a different connection"))
          case Some(bound) =>
            installed.get.flatMap {
              case None =>
                ZIO.succeed(SessionGhOutcome.Refused("GitHub tools are not available on this process"))
              case Some(live) =>
                SessionGhRpc.answer(message, bound.grants.grants, run(live, bound)).map(SessionGhOutcome.Reply(_))
            }
      }

    private def run(live: Installed, bound: Bound)(tool: SessionTool, args: Json): IO[String, String] =
      tool.decode(args) match
        case Left(message) => ZIO.fail(message)
        case Right(SessionCall.Push) =>
          GhJobs.executePush(live.terret, live.gh, bound.grants, bound.session.value).mapBoth(explain, _.text)
        case Right(SessionCall.Op(op)) =>
          GhJobs
            .execute(live.terret, live.gh, bound.grants, tool.action, bound.session.value, op)
            .mapBoth(explain, _.text)

    private def explain(failure: JobFailure): String = failure match
      case JobFailure.GhDenied(_, _, message) => message
      case JobFailure.GhRejected(_, message)  => message
      case JobFailure.GhFailed(code, detail)   => if detail.isEmpty then s"gh exited $code" else detail
      case JobFailure.GhUnavailable            => "gh is unavailable"
      case JobFailure.GhTooLarge               => "gh output was too large"
      case JobFailure.UnknownSession(_)        => "unknown or revoked session"
      case other                               => s"GitHub job failed (${other.productPrefix})"
  end Live
end SessionGh
