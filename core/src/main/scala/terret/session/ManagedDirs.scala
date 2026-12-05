package terret.session

import terret.workspace.Workspace
import zio.{Chunk, Ref, Scope, UIO, ZIO}

/** Configured roots plus the directory this session's harness declared, on both the read side and the write side. */
final case class SessionRoots(reads: Chunk[Workspace], writes: Chunk[Workspace])

object SessionRoots:
  def of(readRoots: Chunk[Workspace], writeRoots: Chunk[Workspace], managed: Option[ManagedDir]): SessionRoots =
    managed match
      case None      => SessionRoots(readRoots, writeRoots)
      case Some(dir) =>
        SessionRoots(include(readRoots, dir.workspace), include(writeRoots, dir.workspace))

  private def include(roots: Chunk[Workspace], dir: Workspace): Chunk[Workspace] =
    if roots.contains(dir) then roots else roots :+ dir
end SessionRoots

/** Directories a harness declared, one per session.
  *
  * `declare` binds the directory until its scope closes. A later declaration for the same session replaces it. Closing
  * an older scope does not remove the directory that replaced it, including one declared after that replacement closed.
  */
trait ManagedDirs:
  def declare(session: SessionId, dir: ManagedDir): ZIO[Scope, Nothing, Unit]
  def current(session: SessionId): UIO[Option[ManagedDir]]

  def roots(session: SessionId, readRoots: Chunk[Workspace], writeRoots: Chunk[Workspace]): UIO[SessionRoots]
end ManagedDirs

object ManagedDirs:
  def make: UIO[ManagedDirs] =
    Ref.make(State.empty).map(Live(_))

  private final case class Binding(dir: ManagedDir, epoch: Long)

  /** `nextEpoch` only increases. A removed binding must not hand its number to the next declaration. */
  private final case class State(bindings: Map[SessionId, Binding], nextEpoch: Long)

  private object State:
    val empty: State = State(Map.empty, 0L)

  private final class Live(ref: Ref[State]) extends ManagedDirs:
    def declare(session: SessionId, dir: ManagedDir): ZIO[Scope, Nothing, Unit] =
      ZIO.acquireRelease {
        ref.modify { state =>
          val binding = Binding(dir, state.nextEpoch)
          val next    = State(state.bindings.updated(session, binding), state.nextEpoch + 1)
          (binding, next)
        }
      } { binding =>
        ref.update { state =>
          state.bindings.get(session) match
            case Some(current) if current.epoch == binding.epoch =>
              state.copy(bindings = state.bindings.removed(session))
            case _ => state
        }
      }.unit

    def current(session: SessionId): UIO[Option[ManagedDir]] =
      ref.get.map(_.bindings.get(session).map(_.dir))

    def roots(session: SessionId, readRoots: Chunk[Workspace], writeRoots: Chunk[Workspace]): UIO[SessionRoots] =
      current(session).map(SessionRoots.of(readRoots, writeRoots, _))
  end Live
end ManagedDirs
