package terret.grok

import terret.proc.DirTree
import zio.test.*
import zio.{Chunk, ZIO}

import java.nio.file.{Files, Path}

object RootTraversalSpec extends ZIOSpecDefault:
  def spec =
    TestHome.prepare()
    suite("root traversal profiles")(
      test("root and ancestor symlink chains grant only literal and final subtrees") {
        prove("")
      }.when(ShellSandbox.available),
      test("a future descendant retains the complete traversal without granting its parents") {
        prove("future/nested")
      }.when(ShellSandbox.available),
    )

  private def prove(suffix: String) =
    ZIO.scoped {
      for
        root <- ZIO.acquireRelease(TestHome.scratch("root-traversal"))(path =>
          ZIO.attemptBlocking(DirTree.remove(path)).orDie
        )
        dirs    <- fixture(root)
        sandbox <- ShellSandbox.make(dirs.home)
        literal  = if suffix.isEmpty then dirs.alias else dirs.alias.resolve(suffix)
        resolved = if suffix.isEmpty then dirs.target else dirs.target.resolve(suffix)
        bounds   = ShellBounds(dirs.cwdAlias, Chunk.empty, Chunk(literal), network = false, writable = true)
        profile <- sandbox.profile(bounds)
        quiet   <- sandbox.profile(bounds.copy(reads = Chunk(literal), writes = Chunk.empty, writable = false))
      yield
        val lines      = profile.split('\n')
        val quietLines = quiet.split('\n')
        val links      = Chunk(dirs.alias, dirs.hop, dirs.parentAlias, dirs.cwdAlias, dirs.cwdHop)
        val parents    = Chunk(root, dirs.home, dirs.hops, dirs.realParent, dirs.parentAlias, dirs.hop, dirs.workspace)
        val excluded   = if suffix.isEmpty then parents else parents ++ Chunk(dirs.alias, dirs.target)
        val rootReads  = lines.filter { line =>
          line.startsWith("(allow file-read* (subpath") && line.contains(root.toString)
        }.toSet
        val rootWrites = lines.filter { line =>
          line.startsWith("(allow file-write* (subpath") && line.contains(root.toString)
        }.toSet
        val rootLinks = lines.filter { line =>
          line.startsWith("(allow file-read-data (require-all (literal") && line.contains(root.toString)
        }.toSet
        assertTrue(
          rootReads == Set(readSub(literal), readSub(resolved)),
          rootWrites == Set(writeSub(literal), writeSub(resolved)),
          rootLinks == links.map(data).toSet,
          links.forall(path => lines.contains(meta(path))),
          Chunk(root, dirs.hops, dirs.realParent).forall(path => lines.contains(meta(path))),
        ) && assertTrue(
          excluded.forall(path => !lines.contains(readSub(path)) && !lines.contains(writeSub(path))),
          !lines.contains(readSub(dirs.cwdAlias)),
          !lines.contains(readSub(dirs.cwdHop)),
          quietLines.contains(readSub(literal)),
          quietLines.contains(readSub(resolved)),
          links.forall(path => quietLines.contains(data(path))),
          !quietLines.contains(writeSub(literal)),
          !quietLines.contains(writeSub(resolved)),
          !lines.contains("(allow network*)"),
        )
    }

  private def fixture(root: Path) =
    ZIO.attemptBlocking {
      val home        = root.resolve("home")
      val realParent  = root.resolve("real-parent")
      val parentAlias = root.resolve("parent-alias")
      val target      = realParent.resolve("granted")
      val hops        = root.resolve("hops")
      val hop         = hops.resolve("hop")
      val alias       = root.resolve("alias")
      val workspace   = root.resolve("workspace")
      val cwdHop      = root.resolve("cwd-hop")
      val cwdAlias    = root.resolve("cwd-alias")
      Files.createDirectories(home)
      Files.createDirectories(target)
      Files.createDirectories(hops)
      Files.createDirectories(workspace)
      Files.createSymbolicLink(parentAlias, realParent)
      Files.createSymbolicLink(hop, parentAlias.resolve("granted"))
      Files.createSymbolicLink(alias, hop)
      Files.createSymbolicLink(cwdHop, workspace)
      Files.createSymbolicLink(cwdAlias, cwdHop)
      Dirs(home, realParent, parentAlias, target, hops, hop, alias, workspace, cwdHop, cwdAlias)
    }.orDie

  private def readSub(path: Path): String =
    s"(allow file-read* (subpath \"$path\"))"

  private def writeSub(path: Path): String =
    s"(allow file-write* (subpath \"$path\"))"

  private def data(path: Path): String =
    s"(allow file-read-data (require-all (literal \"$path\") (vnode-type SYMLINK)))"

  private def meta(path: Path): String =
    s"(allow file-read-metadata (literal \"$path\"))"

  private final case class Dirs(
      home: Path,
      realParent: Path,
      parentAlias: Path,
      target: Path,
      hops: Path,
      hop: Path,
      alias: Path,
      workspace: Path,
      cwdHop: Path,
      cwdAlias: Path,
  )
end RootTraversalSpec
