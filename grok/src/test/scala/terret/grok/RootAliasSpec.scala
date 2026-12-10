package terret.grok

import terret.proc.DirTree
import zio.test.*
import zio.{Chunk, ZIO}

import java.nio.file.{Files, LinkOption, Path}

object RootAliasSpec extends ZIOSpecDefault:
  def spec =
    TestHome.prepare()
    suite("root aliases")(
      TestHome.seatbelt(
        test("a granted root retains both spellings and its readlink literal without granting neighbors") {
          ZIO.scoped {
            for
              root    <- ZIO.acquireRelease(TestHome.scratch("root-alias-profile"))(remove)
              dirs    <- fixture(root)
              sandbox <- ShellSandbox.make(dirs.home)
              profile <- sandbox.profile(dirs.bounds)
              quiet   <- sandbox.profile(dirs.readOnly)
            yield
              val lines      = profile.split('\n')
              val quietLines = quiet.split('\n')
              val neighbors  = Chunk(root, dirs.home, dirs.workspace, dirs.sibling)
              assertTrue(
                profile.startsWith("(version 1)\n(deny default (with message \"" + DenialTag.probe.text + "\"))\n"),
                lines.contains(readSub(dirs.alias)),
                lines.contains(readSub(dirs.target)),
                lines.contains(writeSub(dirs.alias)),
                lines.contains(writeSub(dirs.target)),
                lines.contains(data(dirs.alias)),
              ) && assertTrue(
                quietLines.contains(readSub(dirs.alias)),
                quietLines.contains(readSub(dirs.target)),
                quietLines.contains(data(dirs.alias)),
                !quietLines.contains(writeSub(dirs.alias)),
                !quietLines.contains(writeSub(dirs.target)),
                neighbors.forall(path => !lines.contains(readSub(path)) && !lines.contains(writeSub(path))),
                neighbors.forall(path => !quietLines.contains(readSub(path)) && !quietLines.contains(writeSub(path))),
              )
          }
        }
      ),
      TestHome.seatbelt(
        test("both root spellings create in the target but cannot escape or write with read-only bounds") {
          ZIO.scoped {
            for
              root    <- ZIO.acquireRelease(TestHome.scratch("root-alias-kernel"))(remove)
              dirs    <- fixture(root)
              sandbox <- ShellSandbox.make(dirs.home)
              aliasDir = dirs.alias.resolve("via-alias")
              realDir  = dirs.target.resolve("via-target")
              sibling  = dirs.sibling.resolve("denied")
              escaped  = dirs.alias.resolve("escape").resolve("denied-escape")
              aliasRO  = dirs.alias.resolve("denied-alias-read-only")
              realRO   = dirs.target.resolve("denied-target-read-only")
              aliasMade <- sandbox.run(Chunk("/bin/mkdir", aliasDir.toString), dirs.bounds)
              realMade  <- sandbox.run(Chunk("/bin/mkdir", realDir.toString), dirs.bounds)
              aliasRead <- sandbox.run(Chunk("/bin/cat", dirs.alias.resolve("note").toString), dirs.bounds)
              realRead  <- sandbox.run(Chunk("/bin/cat", dirs.target.resolve("note").toString), dirs.bounds)
              outside   <- sandbox.run(Chunk("/bin/mkdir", sibling.toString), dirs.bounds)
              escape    <- sandbox.run(Chunk("/bin/mkdir", escaped.toString), dirs.bounds)
              aliasDeny <- sandbox.run(Chunk("/bin/mkdir", aliasRO.toString), dirs.readOnly)
              realDeny  <- sandbox.run(Chunk("/bin/mkdir", realRO.toString), dirs.readOnly)
              landed    <- ZIO.attemptBlocking {
                Files.isDirectory(dirs.target.resolve("via-alias"), LinkOption.NOFOLLOW_LINKS) &&
                Files.isDirectory(dirs.target.resolve("via-target"), LinkOption.NOFOLLOW_LINKS)
              }.orDie
              absent <- ZIO.attemptBlocking {
                Chunk(
                  sibling,
                  dirs.sibling.resolve("denied-escape"),
                  dirs.target.resolve("denied-alias-read-only"),
                  realRO,
                ).forall(path => !Files.exists(path, LinkOption.NOFOLLOW_LINKS))
              }.orDie
            yield assertTrue(
              aliasMade.code == 0,
              realMade.code == 0,
              landed,
              aliasRead.code == 0,
              aliasRead.stdout == "root-note",
              realRead.code == 0,
              realRead.stdout == "root-note",
              TestHome.denied(outside, sibling),
              TestHome.denied(escape, escaped),
              TestHome.denied(aliasDeny, aliasRO),
              TestHome.denied(realDeny, realRO),
              absent,
            )
          }
        }
      ),
    )

  private def fixture(root: Path) =
    ZIO.attemptBlocking {
      val home      = root.resolve("home")
      val workspace = root.resolve("workspace")
      val target    = root.resolve("real-target")
      val sibling   = root.resolve("ungranted-sibling")
      val alias     = root.resolve("alias")
      Files.createDirectories(home)
      Files.createDirectories(workspace)
      Files.createDirectories(target)
      Files.createDirectories(sibling)
      Files.createSymbolicLink(alias, target)
      Files.createSymbolicLink(target.resolve("escape"), sibling)
      Files.writeString(target.resolve("note"), "root-note")
      Dirs(home, workspace, target, sibling, alias)
    }.orDie

  private def remove(root: Path) =
    ZIO.attemptBlocking(DirTree.remove(root)).orDie

  private def readSub(path: Path): String =
    s"(allow file-read* (subpath \"$path\"))"

  private def writeSub(path: Path): String =
    s"(allow file-write* (subpath \"$path\"))"

  private def data(path: Path): String =
    s"(allow file-read-data (require-all (literal \"$path\") (vnode-type SYMLINK)))"

  private final case class Dirs(home: Path, workspace: Path, target: Path, sibling: Path, alias: Path):
    def bounds: ShellBounds =
      ShellBounds(workspace, Chunk(alias), Chunk(alias), network = false, writable = true)

    def readOnly: ShellBounds =
      bounds.copy(writes = Chunk.empty, writable = false)
  end Dirs
end RootAliasSpec
