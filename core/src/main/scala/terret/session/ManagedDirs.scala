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
  * an older scope does not remove the directory that replaced it.
  */
trait ManagedDirs:
  def declare(session: SessionId, dir: ManagedDir): ZIO[Scope, Nothing, Unit]
  def current(session: SessionId): UIO[Option[ManagedDir]]

  def roots(session: SessionId, readRoots: Chunk[Workspace], writeRoots: Chunk[Workspace]): UIO[SessionRoots]
end ManagedDirs

object ManagedDirs:
  def make: UIO[ManagedDirs] =
    Ref.make(Map.empty[SessionId, Binding]).map(Live(_))

  private final case class Binding(dir: ManagedDir, epoch: Long)

  private final class Live(ref: Ref[Map[SessionId, Binding]]) extends ManagedDirs:
    def declare(session: SessionId, dir: ManagedDir): ZIO[Scope, Nothing, Unit] =
      ref
        .modify { current =>
          val epoch   = current.get(session).fold(0L)(_.epoch + 1)
          val binding = Binding(dir, epoch)
          (binding, current.updated(session, binding))
        }
        .flatMap { binding =>
          ZIO.addFinalizer {
            ref.update { current =>
              if current.get(session).exists(_.epoch == binding.epoch) then current.removed(session)
              else current
            }
          }.unit
        }

    def current(session: SessionId): UIO[Option[ManagedDir]] =
      ref.get.map(_.get(session).map(_.dir))

    def roots(session: SessionId, readRoots: Chunk[Workspace], writeRoots: Chunk[Workspace]): UIO[SessionRoots] =
      current(session).map(SessionRoots.of(readRoots, writeRoots, _))
  end Live
end ManagedDirs
