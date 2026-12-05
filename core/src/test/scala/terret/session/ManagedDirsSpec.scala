package terret.session

import terret.workspace.Workspace
import zio.test.*
import zio.{Chunk, Exit, Scope, ZIO}

import java.nio.file.Path

object ManagedDirsSpec extends ZIOSpecDefault:
  private val owner = SessionId("owner")
  private val other = SessionId("other")
  private val home  = Path.of("/var/terret/terret-a")

  def spec = suite("ManagedDirs")(
    test("from rejects a path that is not absolute") {
      assertTrue(
        ManagedDir.from(Path.of("")) == Left(ManagedDirError.Empty),
        ManagedDir.from(Path.of("rel")) == Left(ManagedDirError.Relative("rel")),
      )
    },
    test("a declared directory is a read and write root of that session only") {
      for
        dirs    <- ManagedDirs.make
        managed <- ZIO.fromEither(ManagedDir.from(home))
        extra   <- ZIO.fromEither(Workspace.from("/work"))
        seen    <- ZIO.scoped {
          dirs.declare(owner, managed) *>
            dirs.roots(owner, Chunk(extra), Chunk.empty).zip(dirs.roots(other, Chunk(extra), Chunk.empty))
        }
        (owned, foreign) = seen
        after <- dirs.current(owner)
      yield assertTrue(
        owned.reads.map(_.path.toString) == Chunk("/work", "/var/terret/terret-a"),
        owned.writes.map(_.path.toString) == Chunk("/var/terret/terret-a"),
        foreign.reads.map(_.path.toString) == Chunk("/work"),
        foreign.writes.isEmpty,
        after.isEmpty,
      )
    },
    test("an older declaration does not remove a directory declared after its replacement closed") {
      for
        dirs   <- ManagedDirs.make
        first  <- ZIO.fromEither(ManagedDir.from(home))
        second <- ZIO.fromEither(ManagedDir.from(Path.of("/var/terret/terret-b")))
        third  <- ZIO.fromEither(ManagedDir.from(Path.of("/var/terret/terret-c")))
        outer  <- Scope.make
        _      <- outer.extend(dirs.declare(owner, first))
        _      <- ZIO.scoped(dirs.declare(owner, second))
        inner  <- Scope.make
        _      <- inner.extend(dirs.declare(owner, third))
        _      <- outer.close(Exit.unit)
        during <- dirs.current(owner)
        _      <- inner.close(Exit.unit)
        after  <- dirs.current(owner)
      yield assertTrue(during.contains(third), after.isEmpty)
    },
    test("closing an older declaration does not drop the directory that replaced it") {
      for
        dirs   <- ManagedDirs.make
        first  <- ZIO.fromEither(ManagedDir.from(home))
        second <- ZIO.fromEither(ManagedDir.from(Path.of("/var/terret/terret-b")))
        outer  <- Scope.make
        _      <- outer.extend(dirs.declare(owner, first))
        inner  <- Scope.make
        _      <- inner.extend(dirs.declare(owner, second))
        _      <- outer.close(Exit.unit)
        during <- dirs.current(owner)
        _      <- inner.close(Exit.unit)
        after  <- dirs.current(owner)
      yield assertTrue(during.contains(second), after.isEmpty)
    },
  )
end ManagedDirsSpec
