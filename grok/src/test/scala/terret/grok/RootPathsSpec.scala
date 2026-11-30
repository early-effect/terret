package terret.grok

import terret.proc.{DirTree, WritableTmp}
import zio.test.*
import zio.{Chunk, Scope, ZIO}

import java.nio.file.{AccessDeniedException, Files, LinkOption, Path}
import java.nio.file.attribute.{BasicFileAttributes, PosixFilePermissions}

object RootPathsSpec extends ZIOSpecDefault:
  def spec = suite("RootPaths")(
    test("identical spellings produce one alias and normalize before traversal") {
      for
        dir   <- scratch
        roots <- RootPaths.resolve(dir.resolve("discard/../new"))
      yield assertTrue(
        roots.literal.text == dir.resolve("new").toString,
        roots.resolved == roots.literal,
        roots.aliases.map(_.text).toChunk == Chunk(dir.resolve("new").toString),
        roots.ancestors.map(_.text).contains(dir.toString),
        roots.links.isEmpty,
      )
    },
    test("relative literals and controls fail before normalization can erase them") {
      for
        dir      <- scratch
        relative <- RootPaths.resolve(Path.of("work")).either
        bad = dir.resolve("control\t/..")
        control <- RootPaths.resolve(bad).either
      yield assertTrue(
        relative == Left(RootPathError.InvalidLiteral("work", AbsPathError.NotAbsolute)),
        control == Left(RootPathError.InvalidLiteral(bad.toString, AbsPathError.Illegal)),
        !RootPathError.InvalidLiteral(bad.toString, AbsPathError.Illegal).render.contains('\t'),
      )
    },
    test("root and ancestor links retain every intermediate link but only literal and final aliases") {
      for
        dir   <- scratch
        paths <- ZIO.attemptBlocking {
          val real      = Files.createDirectories(dir.resolve("real/root"))
          val elsewhere = Files.createDirectory(dir.resolve("elsewhere"))
          val hop       = Files.createSymbolicLink(elsewhere.resolve("hop"), real)
          val alias     = Files.createSymbolicLink(dir.resolve("alias"), dir.relativize(hop))
          (real, hop, alias, elsewhere)
        }.orDie
        (real, hop, alias, elsewhere) = paths
        root  <- RootPaths.resolve(alias)
        child <- RootPaths.resolve(alias.resolve("new/file"))
        seam  <- FileRoots.live.resolve(alias.resolve("new/file"))
      yield assertTrue(
        root.literal.text == alias.toString,
        root.resolved.text == real.toString,
        root.aliases.map(_.text).toChunk == Chunk(alias.toString, real.toString),
        root.links.map(_.text) == Chunk(alias.toString, hop.toString),
        root.ancestors.map(_.text).contains(elsewhere.toString),
        child.literal.text == alias.resolve("new/file").toString,
        child.resolved.text == real.resolve("new/file").toString,
        child.aliases.map(_.text).toChunk == Chunk(
          alias.resolve("new/file").toString,
          real.resolve("new/file").toString,
        ),
        child.links == root.links,
        child.ancestors.map(_.text).contains(alias.toString),
        child.ancestors.map(_.text).contains(real.toString),
        !child.ancestors.map(_.text).contains(hop.resolve("new").toString),
        seam.contains(real.resolve("new/file")),
      )
    },
    test("parent components in link targets apply after preceding links resolve") {
      for
        dir   <- scratch
        paths <- ZIO.attemptBlocking {
          val work = Files.createDirectory(dir.resolve("work"))
          val deep = Files.createDirectories(dir.resolve("outside/deep"))
          val safe = Files.createDirectory(dir.resolve("outside/safe"))
          val note = Files.writeString(safe.resolve("note"), "outside")
          Files.createDirectory(work.resolve("safe"))
          val hop   = Files.createSymbolicLink(work.resolve("hop"), deep)
          val alias = Files.createSymbolicLink(work.resolve("alias"), Path.of("hop/../safe"))
          (work, deep, safe, note, hop, alias)
        }.orDie
        (work, deep, safe, note, hop, alias) = paths
        requested                            = alias.resolve("note")
        real  <- ZIO.attemptBlocking(requested.toRealPath()).orDie
        roots <- RootPaths.resolve(requested)
        seam  <- FileRoots.live.resolve(requested)
      yield assertTrue(
        real == note,
        roots.resolved.text == real.toString,
        seam.contains(real),
        roots.aliases.map(_.text).toChunk == Chunk(requested.toString, note.toString),
        roots.links.map(_.text) == Chunk(alias.toString, hop.toString),
        roots.ancestors.map(_.text).contains(deep.toString),
        roots.ancestors.map(_.text).contains(safe.toString),
        !roots.ancestors.map(_.text).contains(work.resolve("safe").toString),
        !roots.ancestors.exists(_.text.contains("/../")),
      )
    },
    test("link targets cannot erase a file prefix or traverse parents through a missing prefix") {
      for
        dir   <- scratch
        paths <- ZIO.attemptBlocking {
          val file = Files.writeString(dir.resolve("regular-file"), "")
          Files.createDirectory(dir.resolve("existing"))
          val throughFile    = Files.createSymbolicLink(dir.resolve("through-file"), Path.of("regular-file/../future"))
          val throughMissing = Files.createSymbolicLink(dir.resolve("through-missing"), Path.of("missing/../future"))
          val forward        = Files.createSymbolicLink(dir.resolve("forward"), Path.of("./existing/../future/./file"))
          (file, throughFile, throughMissing, forward)
        }.orDie
        (file, throughFile, throughMissing, forward) = paths
        blockedFile    <- RootPaths.resolve(throughFile).either
        blockedMissing <- RootPaths.resolve(throughMissing).either
        allowed        <- RootPaths.resolve(forward)
        seam           <- FileRoots.live.resolve(throughFile)
      yield assertTrue(
        blockedFile == Left(RootPathError.NotDirectory(file)),
        blockedMissing == Left(RootPathError.MissingPrefix(dir.resolve("missing"))),
        allowed.resolved.text == dir.resolve("future/file").toString,
        seam.isEmpty,
      )
    },
    test("link resolution refreshes targets instead of caching aliases") {
      for
        dir   <- scratch
        paths <- ZIO.attemptBlocking {
          val first  = Files.createDirectory(dir.resolve("first"))
          val second = Files.createDirectory(dir.resolve("second"))
          val alias  = Files.createSymbolicLink(dir.resolve("alias"), first)
          (first, second, alias)
        }.orDie
        (first, second, alias) = paths
        before <- RootPaths.resolve(alias)
        _      <- ZIO.attemptBlocking {
          Files.delete(alias)
          Files.createSymbolicLink(alias, second)
        }.orDie
        after <- RootPaths.resolve(alias)
      yield assertTrue(
        before.literal == after.literal,
        before.resolved.text == first.toString,
        after.resolved.text == second.toString,
      )
    },
    test("a root file is valid but absent children of files are refused") {
      for
        dir   <- scratch
        file  <- ZIO.attemptBlocking(Files.writeString(dir.resolve(".gitconfig"), "")).orDie
        root  <- RootPaths.resolve(file)
        child <- RootPaths.resolve(file.resolve("missing/descendant")).either
        seam  <- FileRoots.live.resolve(file.resolve("missing/descendant"))
      yield assertTrue(
        root.resolved.text == file.toString,
        child == Left(RootPathError.NotDirectory(file)),
        seam.isEmpty,
      )
    },
    test("cycles and path-growing cycles fail at a bounded link traversal") {
      for
        dir   <- scratch
        paths <- ZIO.attemptBlocking {
          val cycle   = Files.createSymbolicLink(dir.resolve("cycle"), Path.of("cycle"))
          val growing = Files.createSymbolicLink(dir.resolve("growing"), Path.of("growing/child"))
          (cycle, growing)
        }.orDie
        (cycle, growing) = paths
        loop     <- RootPaths.resolve(cycle).either
        expanded <- RootPaths.resolve(growing).either
        seam     <- FileRoots.live.resolve(growing)
      yield assertTrue(
        loop == Left(RootPathError.Loop(cycle)),
        expanded == Left(RootPathError.Loop(growing)),
        seam.isEmpty,
      )
    },
    test("controls in intermediate and final link targets are refused with escaped diagnostics") {
      for
        dir   <- scratch
        paths <- ZIO.attemptBlocking {
          val real       = Files.createDirectory(dir.resolve("real"))
          val badLink    = Files.createSymbolicLink(dir.resolve("hop\n"), real)
          val alias      = Files.createSymbolicLink(dir.resolve("alias"), badLink)
          val badFinal   = Files.createDirectory(dir.resolve("target\u007f"))
          val finalAlias = Files.createSymbolicLink(dir.resolve("final-alias"), badFinal)
          (badLink, alias, badFinal, finalAlias)
        }.orDie
        (badLink, alias, badFinal, finalAlias) = paths
        intermediate <- RootPaths.resolve(alias).either
        resolved     <- RootPaths.resolve(finalAlias).either
      yield assertTrue(
        intermediate == Left(RootPathError.InvalidResolved(badLink.toString, AbsPathError.Illegal)),
        resolved == Left(RootPathError.InvalidResolved(badFinal.toString, AbsPathError.Illegal)),
        intermediate.left.exists(error => !error.render.contains('\n') && error.render.contains("\\u000a")),
        resolved.left.exists(error => !error.render.contains('\u007f') && error.render.contains("\\u007f")),
      )
    },
    test("controls in a raw link target are rejected before parent traversal could erase them") {
      for
        dir   <- scratch
        alias <- ZIO.attemptBlocking {
          Files.createSymbolicLink(dir.resolve("alias"), Path.of("control\n/../future"))
        }.orDie
        result <- RootPaths.resolve(alias).either
      yield assertTrue(
        result == Left(RootPathError.InvalidResolved(dir.resolve("control\n/../future").toString, AbsPathError.Illegal))
      )
    },
    test("dot and parent traversal cannot skip search permission on a stattable directory") {
      for
        dir   <- scratch
        paths <- ZIO.attemptBlocking {
          val blocked = Files.createDirectory(dir.resolve("blocked"))
          Files.createDirectory(dir.resolve("granted"))
          val parent = Files.createSymbolicLink(dir.resolve("parent"), Path.of("blocked/../granted"))
          val dot    = Files.createSymbolicLink(dir.resolve("dot"), Path.of("blocked/."))
          (blocked, parent, dot)
        }.orDie
        (blocked, parent, dot) = paths
        _ <- ZIO.acquireRelease(
          ZIO.attemptBlocking {
            val permissions = Files.getPosixFilePermissions(blocked)
            Files.setPosixFilePermissions(blocked, PosixFilePermissions.fromString("r--------"))
            permissions
          }.orDie
        )(permissions => ZIO.attemptBlocking(Files.setPosixFilePermissions(blocked, permissions)).orDie)
        actualParent <- ZIO.attemptBlocking {
          Files.readAttributes(blocked.resolve(".."), classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)
        }.either
        actualDot <- ZIO.attemptBlocking {
          Files.readAttributes(blocked.resolve("."), classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)
        }.either
        parentResult <- RootPaths.resolve(parent).either
        dotResult    <- RootPaths.resolve(dot).either
        seam         <- FileRoots.live.resolve(parent)
      yield assertTrue(
        actualParent.left.exists(_.isInstanceOf[AccessDeniedException]),
        actualDot.left.exists(_.isInstanceOf[AccessDeniedException]),
        parentResult == Left(RootPathError.AccessDenied(blocked.resolve(".."))),
        dotResult == Left(RootPathError.AccessDenied(blocked.resolve("."))),
        seam.isEmpty,
      )
    },
    test("an inaccessible directory is not treated as a missing prefix") {
      for
        dir     <- scratch
        blocked <- ZIO.attemptBlocking(Files.createDirectory(dir.resolve("blocked"))).orDie
        child   <- ZIO.attemptBlocking(Files.writeString(blocked.resolve("file"), "")).orDie
        _       <- ZIO.acquireRelease(
          ZIO.attemptBlocking {
            val permissions = Files.getPosixFilePermissions(blocked)
            Files.setPosixFilePermissions(blocked, PosixFilePermissions.fromString("---------"))
            permissions
          }.orDie
        )(permissions => ZIO.attemptBlocking(Files.setPosixFilePermissions(blocked, permissions)).orDie)
        result <- RootPaths.resolve(child).either
        seam   <- FileRoots.live.resolve(child)
      yield assertTrue(result == Left(RootPathError.AccessDenied(child)), seam.isEmpty)
    },
  )

  private def scratch: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(
      ZIO.attemptBlocking {
        Files.createTempDirectory(WritableTmp.directory(), "root-paths").toRealPath()
      }.orDie
    )(path => ZIO.attemptBlocking(DirTree.remove(path)).orDie)
end RootPathsSpec
