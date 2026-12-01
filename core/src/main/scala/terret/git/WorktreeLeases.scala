package terret.git

import zio.{Ref, Scope, UIO, ZIO}

import java.nio.file.Path

private[terret] final class WorktreeLeases private (held: Ref[Map[Path, WorktreeLeases.Held]]):
  import WorktreeLeases.Held

  def use(path: Path): ZIO[Scope, WorktreeError, Unit] =
    val take = held.modify { entries =>
      if entries.exists((other, lease) => touches(path, other) && lease == Held.Removing) then (false, entries)
      else
        val next = entries.get(path) match
          case Some(Held.Using(count)) => Held.Using(count + 1)
          case Some(Held.Removing)     => Held.Removing
          case None                    => Held.Using(1)
        (true, entries.updated(path, next))
    }
    val drop = held.update(_.updatedWith(path) {
      case Some(Held.Using(count)) if count > 1 => Some(Held.Using(count - 1))
      case other                                => other.filter(_ == Held.Removing)
    })
    ZIO.acquireRelease(take.filterOrFail(identity)(WorktreeError.InUse))(_ => drop).unit

  def remove(path: Path): ZIO[Scope, WorktreeError, Unit] =
    val take = held.modify { entries =>
      if entries.keys.exists(touches(path, _)) then (false, entries)
      else (true, entries.updated(path, Held.Removing))
    }
    ZIO.acquireRelease(take.filterOrFail(identity)(WorktreeError.InUse))(_ => held.update(_.removed(path))).unit

  private def touches(left: Path, right: Path): Boolean = left.startsWith(right) || right.startsWith(left)
end WorktreeLeases

private[terret] object WorktreeLeases:
  private enum Held:
    case Using(count: Int)
    case Removing

  def make: UIO[WorktreeLeases] = Ref.make(Map.empty[Path, Held]).map(WorktreeLeases(_))
end WorktreeLeases
