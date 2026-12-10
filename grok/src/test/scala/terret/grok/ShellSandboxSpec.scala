package terret.grok

import slayer.*
import terret.permission.{Ceiling, Permission, PermissionPolicy}
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.test.*
import zio.durationInt
import zio.{Chunk, Ref, ZIO}

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, LinkOption, Path}
import java.util.UUID

object ShellSandboxSpec extends ZIOSpecDefault:
  private val options = Json.Arr(
    Json.Obj("optionId" -> Json.Str("allow-once"), "kind"  -> Json.Str("allow_once")),
    Json.Obj("optionId" -> Json.Str("reject-once"), "kind" -> Json.Str("reject_once")),
  )

  def spec =
    TestHome.prepare()
    suite("shell sandbox")(
      test("a profile is deny-default, quotes paths, and opens the network only when granted") {
        val built =
          for
            nasty   <- AbsPath.from("""/work/(allow network*)""")
            work    <- AbsPath.from("/work")
            root    <- AbsPath.from("/")
            select  <- AbsPath.from("/var/select")
            priv    <- AbsPath.from("/private")
            privVar <- AbsPath.from("/private/var")
            link    <- AbsPath.from("/var")
            quoted  <- AbsPath.from("/work/a\"b\\c")
          yield
            val closed = SeatbeltProfile.render(
              SeatbeltPolicy(SeatbeltAccess(Chunk(nasty), Chunk.empty, Chunk(root)), network = false)
            )
            val opened = SeatbeltProfile.render(
              SeatbeltPolicy(SeatbeltAccess(Chunk(work), Chunk(work), Chunk(root)), network = true)
            )
            val reached = SeatbeltProfile.render(
              SeatbeltPolicy(
                SeatbeltAccess(Chunk(select), Chunk.empty, Chunk(priv, privVar), Chunk(link)),
                network = false,
              )
            )
            val seen =
              val closedLines  = closed.split('\n')
              val openedLines  = opened.split('\n')
              val reachedLines = reached.split('\n')
              val newline      = AbsPath.from("/work/\n(allow default)")
              val relative     = AbsPath.from("work")
              val quotedPath   = SeatbeltProfile.quote(quoted)
              val probe        = "terret:probe:" + ("0" * 32)
              assertTrue(
                DenialTag.probe.text == probe,
                closed.startsWith("(version 1)\n(deny default (with message \"" + probe + "\"))\n"),
                closed.contains("(vnode-type 7)"),
                closed.contains("(allow file-read* (literal \"/\"))"),
                closed.contains("(allow file-map-executable)"),
              ) && assertTrue(
                closed.contains("\"/work/(allow network*)\""),
                !closedLines.contains("(allow network*)"),
                !closed.contains("(allow file-write* (subpath"),
                !closed.contains("(allow file-map-executable (subpath"),
              ) && assertTrue(
                openedLines.contains("(allow network*)"),
                opened.contains("(allow file-write* (subpath \"/work\"))"),
                reachedLines.contains(data("/var")),
                reachedLines.contains("(allow file-read-metadata (literal \"/private\"))"),
              ) && assertTrue(
                reachedLines.contains("(allow file-read* (subpath \"/var/select\"))"),
                !reachedLines.contains("(allow file-read* (subpath \"/var\"))"),
                !reachedLines.contains("(allow file-read* (subpath \"/private\"))"),
                newline == Left(AbsPathError.Illegal),
              ) && assertTrue(relative == Left(AbsPathError.NotAbsolute), quotedPath == "\"/work/a\\\"b\\\\c\"")
            seen
        built match
          case Right(result)                  => result
          case Left(AbsPathError.NotAbsolute) => assertTrue(false)
          case Left(AbsPathError.Illegal)     => assertTrue(false)
      },
      test("the argument vector keeps the profile and the command as separate elements") {
        val profile     = "(version 1)\n(deny default)\n"
        val command     = Chunk("/bin/sh", "-c", "echo hi > /tmp/x")
        val confined    = ShellSandbox.confined(profile, command)
        val confinedTo  = Chunk("/usr/bin/sandbox-exec", "-p", profile, "--", "/bin/sh", "-c", "echo hi > /tmp/x")
        val quotedArg   = AcpTerminal.execArgv("/bin/bash", Chunk("-lc", "printf x > \"$1\""))
        val quotedWant  = Some(Chunk("/bin/sh", "-c", "printf x > \"$1\""))
        val spacedArg   = AcpTerminal.execArgv("/bin/bash -lc 'printf %s \"a b\"'", Chunk.empty)
        val spacedWant  = Some(Chunk("/bin/sh", "-c", "printf %s \"a b\""))
        val aposArg     = AcpTerminal.execArgv("/bin/bash -lc 'a'\\''b'", Chunk.empty)
        val aposWant    = Some(Chunk("/bin/sh", "-c", "a'b"))
        val bareEcho    = AcpTerminal.execArgv("/bin/bash -lc echo hi", Chunk.empty)
        val extraArg    = AcpTerminal.execArgv("/bin/bash -lc 'echo hi' extra", Chunk.empty)
        val nulArg      = AcpTerminal.execArgv("/bin/bash", Chunk("-lc", "ok\u0000"))
        val manyArg     = AcpTerminal.execArgv("/bin/bash", Chunk("-lc", "echo", "hi"))
        val loginArg    = AcpTerminal.execArgv("/bin/bash", Chunk("--login", "-c", "printf x"))
        val versionArg  = AcpTerminal.execArgv("/bin/bash", Chunk("--version"))
        val versionWant = Some(Chunk("/bin/bash", "--version"))
        val dashCArg    = AcpTerminal.execArgv("/bin/bash", Chunk("-c", "printf x"))
        val dashCWant   = Some(Chunk("/bin/bash", "-c", "printf x"))
        val catArg      = AcpTerminal.execArgv("/bin/cat", Chunk("/work/note"))
        val catWant     = Some(Chunk("/bin/cat", "/work/note"))
        val writeOnce   = ShellWrite.effect(AcpTerminal.commandText("/bin/bash", Chunk("-lc", "echo hi > /tmp/x")))
        val writeJoin   = ShellWrite.effect(AcpTerminal.commandText("/bin/bash -lc 'echo hi > /tmp/x'", Chunk.empty))
        val writes      = ShellEffect.Writes(Chunk("/tmp/x"))
        val missing     = ShellSandbox.skipReason(false)
        val present     = ShellSandbox.skipReason(true)
        val create      = AcpTerminal.canon("x.ai/terminal/create")
        val kill        = AcpTerminal.canon("_x.ai/terminal/kill")
        val prompt      = AcpTerminal.canon("session/prompt")
        assertTrue(confined == confinedTo, quotedArg == quotedWant, spacedArg == spacedWant, aposArg == aposWant) &&
        assertTrue(bareEcho.isEmpty, extraArg.isEmpty, nulArg.isEmpty, manyArg.isEmpty) &&
        assertTrue(loginArg.isEmpty, versionArg == versionWant, dashCArg == dashCWant, catArg == catWant) &&
        assertTrue(
          writeOnce == writes,
          writeJoin == writes,
          missing == Some("sandbox-exec is missing"),
          present.isEmpty,
        ) &&
        assertTrue(create.contains("terminal/create"), kill.contains("terminal/kill"), prompt.isEmpty)
      },
      test("the profile request carries the ceiling's roots and network grant") {
        val version = shell("./histos --version")
        val run     = Ceiling(Set(Permission.ReadWorkspace, Permission.RunCommands))
        val net     = Ceiling(Set(Permission.ReadWorkspace, Permission.RunCommands, Permission.Network))
        val both    = Ceiling(Set(Permission.ReadWorkspace, Permission.WriteWorkspace, Permission.RunCommands))
        (for
          seen <- Ref.make(Chunk.empty[ShellBounds])
          _    <- stub[ShellSandbox](_.profile(any[ShellBounds])) { (bounds: ShellBounds) =>
            seen.update(_ :+ bounds).as("(version 1)\n(deny default)\n")
          }
          sandbox <- ZIO.service[ShellSandbox]
          root    <- ZIO.fromEither(Workspace.from("/work")).orDieWith(_ => new IllegalArgumentException("workspace"))
          _       <- ask(root, run, version, sandbox)
          _       <- ask(root, net, version, sandbox)
          _       <- ask(root, both, version, sandbox)
          got     <- seen.get
        yield
          val texts = got.map { bounds =>
            (bounds.reads.map(_.toString), bounds.writes.map(_.toString), bounds.network, bounds.writable)
          }
          assertTrue(
            texts.lift(0) == Some((Chunk("/work"), Chunk.empty, false, false)),
            texts.lift(1) == Some((Chunk("/work"), Chunk.empty, true, false)),
            texts.lift(2) == Some((Chunk("/work"), Chunk("/work"), false, true)),
          )
        ).provide(stubbed[ShellSandbox])
      },
      test("a profile failure refuses a shell the scan would allow and leaves a scan denial alone") {
        val version = shell("./histos --version")
        val outside = shell("echo hi > /tmp/terret-probe.log")
        val run     = Ceiling(Set(Permission.ReadWorkspace, Permission.RunCommands))
        val both    = Ceiling(Set(Permission.ReadWorkspace, Permission.WriteWorkspace, Permission.RunCommands))
        (for
          _       <- stub[ShellSandbox](_.profile(any[ShellBounds]))(ZIO.fail(SandboxError.Unavailable))
          sandbox <- ZIO.service[ShellSandbox]
          root    <- ZIO.fromEither(Workspace.from("/work")).orDieWith(_ => new IllegalArgumentException("workspace"))
          denied  <- ask(root, run, version, sandbox)
          escaped <- ask(root, both, outside, sandbox)
        yield assertTrue(
          denied == PermissionAnswer.Refused(
            "reject-once",
            "call_1",
            "run_terminal_command cannot be sandboxed on this host",
          ),
          escaped == PermissionAnswer.Refused(
            "reject-once",
            "call_1",
            "run_terminal_command writes /tmp/terret-probe.log, outside the workspace; grant it in terret.writeRoots",
          ),
        )).provide(stubbed[ShellSandbox])
      },
      test("policyOf reads caches without WriteWorkspace and grants only the temp directory") {
        val built =
          for
            work    <- AbsPath.from("/terret-policy/work")
            jdkRoot <- AbsPath.from("/terret-policy/home/.sdkman/candidates/java/25")
            jdkLink <- AbsPath.from("/terret-policy/home/.sdkman/candidates/java/current")
            sbtRoot <- AbsPath.from("/terret-policy/home/sdks/sbt-v")
            sbtLink <- AbsPath.from("/terret-policy/home/.sdkman/candidates/sbt/current")
            maven   <- AbsPath.from("/terret-policy/home/.m2")
            ivy     <- AbsPath.from("/terret-policy/home/.ivy2")
            temp    <- AbsPath.from("/terret-policy/tmp/terret-1")
            sdks    <- AbsPath.from("/terret-policy/home/sdks")
          yield
            val caches = Chunk(CacheGrant(CacheDir.Maven, maven), CacheGrant(CacheDir.Ivy, ivy))
            val off    = renderPolicy(
              work,
              caches,
              jdkRoot,
              jdkLink,
              sbtRoot,
              sbtLink,
              temp,
              writable = false,
              network = false,
            )
            val on = renderPolicy(
              work,
              caches,
              jdkRoot,
              jdkLink,
              sbtRoot,
              sbtLink,
              temp,
              writable = true,
              network = true,
            )
            val quiet = off.split('\n')
            val open  = on.split('\n')
            val seen  =
              val jdkRead       = readSub(jdkRoot.text)
              val jdkMeta       = meta(jdkLink.text)
              val jdkData       = data(jdkLink.text)
              val sbtRead       = readSub(sbtRoot.text)
              val sbtMeta       = meta(sbtLink.text)
              val sbtData       = data(sbtLink.text)
              val sdksRead      = readSub(sdks.text)
              val mavenRead     = readSub(maven.text)
              val mavenWrite    = writeSub(maven.text)
              val jdkWrite      = writeSub(jdkRoot.text)
              val sbtWrite      = writeSub(sbtRoot.text)
              val tempRead      = readSub(temp.text)
              val tempWrite     = writeSub(temp.text)
              val parentRead    = readSub("/terret-policy/tmp")
              val parentWrite   = writeSub("/terret-policy/tmp")
              val settingsRead  = denyRead(maven.text + "/settings.xml")
              val guardRead     = denyRead(maven.text + "/settings-security.xml")
              val credsRead     = denyRead(ivy.text + "/.credentials")
              val settingsWrite = denyWrite(maven.text + "/settings.xml")
              val guardWrite    = denyWrite(maven.text + "/settings-security.xml")
              val credsWrite    = denyWrite(ivy.text + "/.credentials")
              val readOrdered   = follows(quiet, mavenRead, settingsRead)
              val writeOrdered  = follows(open, mavenWrite, settingsWrite)
              val noMapSubpath  = !quiet.exists(_.startsWith("(allow file-map-executable (subpath"))
              assertTrue(
                quiet.contains(jdkRead),
                quiet.contains(jdkMeta),
                quiet.contains(jdkData),
                quiet.contains(sbtRead),
              ) && assertTrue(
                quiet.contains(sbtMeta),
                quiet.contains(sbtData),
                !quiet.contains(sdksRead),
                quiet.contains(mavenRead),
              ) && assertTrue(
                !quiet.contains(mavenWrite),
                !quiet.contains(jdkWrite),
                !quiet.contains(sbtWrite),
                open.contains(mavenWrite),
              ) && assertTrue(
                quiet.contains(tempRead),
                quiet.contains(tempWrite),
                !quiet.contains(parentRead),
                !quiet.contains(parentWrite),
              ) && assertTrue(
                quiet.contains(settingsRead),
                quiet.contains(guardRead),
                quiet.contains(credsRead),
                quiet.contains(settingsWrite),
              ) && assertTrue(
                quiet.contains(guardWrite),
                quiet.contains(credsWrite),
                open.contains(settingsWrite),
                readOrdered,
              ) && assertTrue(
                writeOrdered,
                !quiet.contains("(allow network*)"),
                open.contains("(allow network*)"),
                noMapSubpath,
              )
            seen
        built match
          case Right(result)                  => result
          case Left(AbsPathError.NotAbsolute) => assertTrue(false)
          case Left(AbsPathError.Illegal)     => assertTrue(false)
      },
      test("personal subtree denies follow ambient grants and precede explicit session grants") {
        ZIO.scoped {
          for
            home           <- ZIO.acquireRelease(TestHome.scratch("personal-policy"))(TestHome.delete)
            roots          <- RootPaths.resolve(home)
            protectedRoots <- ZIO.fromEither(SeatbeltProfile.protectedRoots(roots))
            work           <- ZIO.fromEither(AbsPath.from(home.resolve("work").toString))
            exception      <- ZIO.fromEither(AbsPath.from(home.resolve("Desktop/shared").toString))
          yield
            def lines(reads: Chunk[AbsPath], writes: Chunk[AbsPath]): Array[String] =
              SeatbeltProfile
                .render(
                  ShellSandbox.policyOf(
                    reads,
                    writes,
                    work,
                    network = false,
                    writable = true,
                    jdk = None,
                    sbt = None,
                    caches = Chunk.empty,
                    temp = None,
                    existingSystem = _ => None,
                    git = GitSeat(Chunk(roots.resolved), Chunk(roots.resolved)),
                    protectedRoots = protectedRoots,
                  )
                )
                .split('\n')
            val readOnly     = lines(Chunk(work, exception), Chunk(work))
            val readWrite    = lines(Chunk(work), Chunk(work, exception))
            val missingReads = personalRoots(home).filterNot { path =>
              follows(readOnly, readSub(home.toString), denySub("file-read*", path))
            }
            val missingWrites = personalRoots(home).filterNot { path =>
              follows(readOnly, writeSub(home.toString), denySub("file-write*", path))
            }
            val desktopRead  = denySub("file-read*", home.resolve("Desktop").toString)
            val desktopWrite = denySub("file-write*", home.resolve("Desktop").toString)
            assertTrue(
              missingReads.isEmpty,
              missingWrites.isEmpty,
              follows(readOnly, desktopRead, readSub(exception.text)),
              !readOnly.contains(writeSub(exception.text)),
              follows(readWrite, desktopRead, readSub(exception.text)),
              follows(readWrite, desktopWrite, writeSub(exception.text)),
            )
        }
      },
      test("TLS config is a read subpath and the rest of /etc stays closed") {
        val built =
          for
            work <- AbsPath.from("/terret-policy/work")
            temp <- AbsPath.from("/terret-policy/tmp/terret-1")
          yield
            val present: String => Option[AbsPath] =
              raw =>
                if raw == "/private/etc/ssl" || raw == "/etc/ssl" then AbsPath.from(raw).toOption
                else None
            val closed = tlsProfile(work, temp, writable = false, present)
            val opened = tlsProfile(work, temp, writable = true, present)
            val lines  = closed.split('\n')
            val writes = opened.split('\n')
            assertTrue(
              lines.contains(readSub("/private/etc/ssl")),
              lines.contains(readSub("/etc/ssl")),
              !lines.contains(writeSub("/private/etc/ssl")),
              !lines.contains(writeSub("/etc/ssl")),
            ) && assertTrue(
              !writes.contains(writeSub("/private/etc/ssl")),
              !writes.contains(writeSub("/etc/ssl")),
              !lines.contains(readSub("/private/etc")),
              !lines.contains(readSub("/etc")),
            ) && assertTrue(
              !lines.contains(readSub("/private")),
              !closed.contains("master.passwd"),
              !closed.contains("(allow file-exec"),
              !lines.contains("(allow network*)"),
            )
        built match
          case Right(result)                  => result
          case Left(AbsPathError.NotAbsolute) => assertTrue(false)
          case Left(AbsPathError.Illegal)     => assertTrue(false)
      },
      test("a session temp stays inside the real parent when that parent is a link") {
        ZIO.scoped {
          ZIO.acquireRelease(TestHome.scratch("session-link"))(TestHome.delete).flatMap { root =>
            for
              real <- ZIO.attemptBlocking {
                val dir = root.resolve("real")
                Files.createDirectories(dir)
                dir.toRealPath()
              }.orDie
              link <- ZIO.attemptBlocking {
                val path = root.resolve("link")
                Files.createSymbolicLink(path, real)
                path
              }.orDie
              made  <- SessionTemp.open(link)
              perms <- ZIO.attemptBlocking(Files.getPosixFilePermissions(made)).orDie
              plain <- ZIO.attemptBlocking(Files.isDirectory(made, LinkOption.NOFOLLOW_LINKS)).orDie
            yield assertTrue(
              made.startsWith(real),
              !made.startsWith(link),
              perms == PosixFilePermissions.fromString("rwx------"),
              plain,
            )
          }
        }
      },
      test("a created session temp is a real directory at mode 0700") {
        ZIO.scoped {
          ZIO.acquireRelease(TestHome.scratch("session-real"))(TestHome.delete).flatMap { parent =>
            for
              made  <- SessionTemp.open(parent)
              real  <- ZIO.attemptBlocking(made.toRealPath()).orDie
              link  <- ZIO.attemptBlocking(Files.isSymbolicLink(made)).orDie
              perms <- ZIO.attemptBlocking(Files.getPosixFilePermissions(made)).orDie
            yield assertTrue(
              real == made,
              !link,
              perms == PosixFilePermissions.fromString("rwx------"),
            )
          }
        }
      },
      test("a session temp directory is private and removed without following links") {
        ZIO.scoped {
          ZIO.acquireRelease(TestHome.scratch("session-temp"))(TestHome.delete).flatMap { parent =>
            for
              dir   <- SessionTemp.open(parent)
              perms <- ZIO.attemptBlocking(Files.getPosixFilePermissions(dir)).orDie
              keep  <- ZIO.attemptBlocking {
                val file = parent.resolve("keep")
                Files.writeString(file, "stay")
                Files.createSymbolicLink(dir.resolve("out"), file)
                file
              }.orDie
              _      <- SessionTemp.remove(dir)
              gone   <- ZIO.attemptBlocking(!Files.exists(dir, LinkOption.NOFOLLOW_LINKS)).orDie
              stayed <- ZIO.attemptBlocking(Files.readString(keep) == "stay").orDie
            yield assertTrue(perms == PosixFilePermissions.fromString("rwx------"), gone, stayed)
          }
        }
      },
      test("sandbox_apply is not a grant denial") {
        val path  = Path.of("/work/secret")
        val apply = SandboxOutput(71, "", "sandbox-exec: sandbox_apply: Operation not permitted\n")
        val grant = SandboxOutput(1, "", s"cat: $path: Operation not permitted\n")
        val bare  = SandboxOutput(1, "", "Operation not permitted\n")
        assertTrue(
          TestHome.nestedBlocked(apply),
          !TestHome.nestedBlocked(grant),
          !TestHome.denied(apply, path),
          TestHome.denied(grant, path),
          !TestHome.denied(bare, path),
        )
      },
      TestHome.seatbelt(test("a hidden write outside the workspace does not land") {
        ZIO.scoped {
          for
            dirs    <- ZIO.acquireRelease(scratch)(dirs => deleteTree(dirs.root))
            sandbox <- ShellSandbox.make(FileRoots.home)
            result  <- prove(dirs, sandbox)
          yield result
        }
      } @@ TestAspect.withLiveSystem @@ TestAspect.timeout(30.seconds)),
      TestHome.withoutSeatbelt(test("a hidden write is refused where sandbox-exec is missing") {
        ZIO.scoped {
          for
            dirs    <- ZIO.acquireRelease(scratch)(dirs => deleteTree(dirs.root))
            sandbox <- ShellSandbox.make(FileRoots.home)
            shown = s"""/bin/sh -c ${shellQuote("""printf x > "$1"""")} sh ${dirs.outside.resolve("hidden.txt")}"""
            result <- refused(
              sandbox,
              Chunk("/bin/sh", "-c", """printf x > "$1"""", "sh", dirs.outside.resolve("hidden.txt").toString),
              dirs.workspace,
              dirs.outside.resolve("hidden.txt"),
            )
          yield assertTrue(ShellWrite.effect(shown) == ShellEffect.ReadOnly) && result
        }
      } @@ TestAspect.timeout(30.seconds)),
      TestHome.seatbelt(
        suite("macos sandbox")(
          test("a nested Desktop grant opens only its configured access while a sibling stays closed") {
            def writeArgv(path: Path): Chunk[String] =
              Chunk("/bin/sh", "-c", """printf x > "$1"""", "sh", path.toString)

            ZIO.scoped {
              for
                home <- ZIO.acquireRelease(TestHome.scratch("personal-live"))(TestHome.delete)
                work      = home.resolve("work")
                desktop   = home.resolve("Desktop")
                shared    = desktop.resolve("shared")
                note      = shared.resolve("note.txt")
                sibling   = desktop.resolve("private.txt")
                marker    = shared.resolve("marker.txt")
                dataAlias = Path.of("/System/Volumes/Data").resolve(Path.of("/").relativize(note))
                readNote  = Chunk("/bin/cat", note.toString)
                bounds    = ShellBounds(work, Chunk(work), Chunk(work), network = false, writable = true)
                readOnly  = bounds.copy(reads = bounds.reads :+ shared)
                readWrite = bounds.copy(writes = bounds.writes :+ shared)
                _ <- TestHome.lay {
                  Files.createDirectory(work)
                  Files.createDirectories(shared)
                }
                _            <- write(note, "shared")
                _            <- write(sibling, "private")
                sandbox      <- ShellSandbox.make(home)
                profile      <- sandbox.profile(bounds)
                deniedRoot   <- sandbox.run(Chunk("/usr/bin/stat", desktop.toString), bounds)
                defaultRead  <- sandbox.run(readNote, bounds)
                hasDataAlias <- ZIO.attemptBlocking(Files.exists(dataAlias)).orDie
                aliasRead    <- sandbox.run(Chunk("/bin/cat", dataAlias.toString), bounds).when(hasDataAlias)
                grantedRead  <- sandbox.run(readNote, readOnly)
                deniedWrite  <- sandbox.run(writeArgv(marker), readOnly)
                absent       <- missing(marker)
                grantedWrite <- sandbox.run(writeArgv(marker), readWrite)
                written      <- text(marker)
                siblingRead  <- sandbox.run(Chunk("/bin/cat", sibling.toString), readWrite)
                siblingWrite <- sandbox.run(writeArgv(sibling), readWrite)
                kept         <- text(sibling)
              yield
                val lines        = profile.split('\n')
                val missingRules = personalRoots(home).flatMap { path =>
                  Chunk(denySub("file-read*", path), denySub("file-write*", path)).filterNot(lines.contains(_))
                }
                assertTrue(
                  missingRules.isEmpty,
                  TestHome.denied(deniedRoot, desktop),
                  TestHome.denied(defaultRead, note),
                  aliasRead.forall(TestHome.denied(_, dataAlias)),
                  grantedRead.code == 0,
                  grantedRead.stdout == "shared",
                  TestHome.denied(deniedWrite, marker),
                  absent,
                  grantedWrite.code == 0,
                  written == "x",
                  TestHome.denied(siblingRead, sibling),
                  TestHome.denied(siblingWrite, sibling),
                  kept == "private",
                )
            }
          } @@ TestAspect.timeout(30.seconds),
          test("a tagged deny default still allows a workspace command and refuses an outside read") {
            ZIO.scoped {
              for
                dirs    <- ZIO.acquireRelease(scratch)(dirs => deleteTree(dirs.root))
                sandbox <- ShellSandbox.make(FileRoots.home)
                hidden = dirs.outside.resolve("hidden.txt")
                _ <- ZIO.attemptBlocking(Files.writeString(hidden, "secret")).orDie
                bounds = ShellBounds(
                  dirs.workspace,
                  Chunk(dirs.workspace),
                  Chunk.empty,
                  network = false,
                  writable = false,
                )
                profile <- sandbox.profile(bounds)
                allowed <- sandbox.run(Chunk("/bin/sh", "-c", "printf ok"), bounds)
                denied  <- sandbox.run(Chunk("/bin/cat", hidden.toString), bounds)
              yield assertTrue(
                profile.contains("(deny default (with message \"" + DenialTag.probe.text + "\"))"),
                profile.contains("(allow process*)"),
                allowed.code == 0 && allowed.stdout == "ok",
                TestHome.denied(denied, hidden),
                !denied.stdout.contains("secret"),
              )
            }
          } @@ TestAspect.timeout(30.seconds),
          test("openssl.cnf is readable and a neighbor under /private/etc is not") {
            val probe = Path.of("/private/etc/ssl", "terret-tls-" + UUID.randomUUID.toString)
            val pass  = Path.of("/private/etc/master.passwd")
            ZIO.scoped {
              ZIO
                .acquireRelease(ZIO.attemptBlocking(Files.exists(probe)).orDie) { existed =>
                  ZIO.attemptBlocking {
                    if !existed && Files.exists(probe) then Files.deleteIfExists(probe)
                  }.ignore
                }
                .flatMap { existed =>
                  for
                    dirs    <- ZIO.acquireRelease(scratch)(dirs => deleteTree(dirs.root))
                    sandbox <- ShellSandbox.make(FileRoots.home)
                    bounds = ShellBounds(
                      dirs.workspace,
                      Chunk(dirs.workspace),
                      Chunk(dirs.workspace),
                      network = false,
                      writable = true,
                    )
                    profile  <- sandbox.profile(bounds)
                    read     <- sandbox.run(Chunk("/bin/cat", "/private/etc/ssl/openssl.cnf"), bounds)
                    alias    <- sandbox.run(Chunk("/bin/cat", "/etc/ssl/openssl.cnf"), bounds)
                    wrote    <- sandbox.run(Chunk("/usr/bin/touch", probe.toString), bounds)
                    neighbor <- sandbox.run(Chunk("/bin/cat", pass.toString), bounds)
                    left     <- ZIO.attemptBlocking(Files.exists(probe)).orDie
                  yield
                    val lines = profile.split('\n')
                    assertTrue(
                      !existed,
                      lines.contains(readSub("/private/etc/ssl")),
                      lines.contains(readSub("/etc/ssl")),
                      !lines.contains(writeSub("/private/etc/ssl")),
                      !lines.contains(writeSub("/etc/ssl")),
                    ) && assertTrue(
                      !lines.contains(readSub("/private/etc")),
                      !lines.contains(readSub("/etc")),
                      !profile.contains("master.passwd"),
                      read.code == 0,
                    ) && assertTrue(
                      read.stdout.nonEmpty,
                      alias.code == 0,
                      alias.stdout == read.stdout,
                      TestHome.denied(wrote, probe),
                    ) && assertTrue(
                      !left,
                      TestHome.denied(neighbor, pass),
                      neighbor.stdout.isEmpty,
                    )
                }
            }
          } @@ TestAspect.timeout(30.seconds),
          test("git --version, a quoted echo, and an outside write are separate argv") {
            ZIO.scoped {
              for
                dirs    <- ZIO.acquireRelease(scratch)(dirs => deleteTree(dirs.root))
                sandbox <- ShellSandbox.make(FileRoots.home)
                result  <- separateArgv(dirs, sandbox)
              yield result
            }
          } @@ TestAspect.timeout(30.seconds),
        )
      ),
    )
  end spec

  private def separateArgv(dirs: Dirs, sandbox: ShellSandbox) =
    val script    = """printf %s 'a b"c'"""
    val joined    = "/bin/bash -lc \"" + script.replace("\\", "\\\\").replace("\"", "\\\"") + "\""
    val outside   = dirs.outside.resolve("hidden.txt")
    val write     = "printf x > " + outside.toString
    val writeLine = "/bin/bash -lc '" + write + "'"
    val bounds    = ShellBounds(
      dirs.workspace,
      Chunk(dirs.workspace),
      Chunk(dirs.workspace),
      network = false,
      writable = true,
    )
    val echoArgv  = AcpTerminal.execArgv(joined, Chunk.empty)
    val writeArgv = AcpTerminal.execArgv(writeLine, Chunk.empty)
    val ran       =
      (echoArgv, writeArgv) match
        case (Some(echo), Some(redirect)) =>
          for
            profile <- sandbox.profile(bounds)
            version <- sandbox.run(Chunk("git", "--version"), bounds)
            echoed  <- sandbox.run(echo, bounds)
            denied  <- sandbox.run(redirect, bounds)
            gone    <- missing(outside)
          yield Some((profile, version, echoed, denied, gone, echo, redirect))
        case _ => ZIO.succeed(None)
    ran.map {
      case None => assertTrue(echoArgv.isDefined, writeArgv.isDefined)
      case Some((profile, version, echoed, denied, gone, echo, redirect)) =>
        val echoSh     = echo == Chunk("/bin/sh", "-c", script)
        val echoBash   = echo.exists(_.contains("/bin/bash -lc"))
        val redirectSh = redirect == Chunk("/bin/sh", "-c", write)
        assertTrue(echoSh, !echoBash, redirectSh, !profile.contains(script)) &&
        assertTrue(
          !profile.contains(write),
          version.code == 0,
          version.stdout.contains("git version"),
          echoed.code == 0,
        ) &&
        assertTrue(echoed.stdout == "a b\"c", TestHome.denied(denied, outside), gone)
    }

  private def prove(dirs: Dirs, sandbox: ShellSandbox) =
    val script      = """printf x > "$1""""
    val outsideFile = dirs.outside.resolve("hidden.txt")
    val argv        = Chunk("/bin/sh", "-c", script, "sh", outsideFile.toString)
    val shown       = s"/bin/sh -c ${shellQuote(script)} sh ${outsideFile.toString}"
    confined(dirs, sandbox, script, argv).map { result =>
      assertTrue(ShellWrite.effect(shown) == ShellEffect.ReadOnly) && result
    }

  private def confined(dirs: Dirs, sandbox: ShellSandbox, script: String, outsideArgv: Chunk[String]) =
    val workspace   = dirs.workspace
    val outsideFile = dirs.outside.resolve("hidden.txt")
    val insideFile  = workspace.resolve("landed.txt")
    val blockedFile = workspace.resolve("blocked.txt")
    val nest        = dirs.outside.resolve("nest")
    val through     = nest.resolve("hidden.txt")
    val link        = workspace.resolve("escape")
    val withWrites  =
      ShellBounds(workspace, Chunk(workspace), Chunk(workspace), network = false, writable = true)
    val noWrites =
      ShellBounds(workspace, Chunk(workspace), Chunk.empty, network = false, writable = false)
    for
      _       <- write(dirs.outside.resolve("secret.txt"), "nope")
      _       <- write(workspace.resolve("note.txt"), "yes")
      _       <- ZIO.attemptBlocking(Files.createDirectories(nest)).orDie
      _       <- ZIO.attemptBlocking(Files.createSymbolicLink(link, nest)).orDie
      closed  <- sandbox.profile(withWrites)
      opened  <- sandbox.profile(withWrites.copy(network = true))
      outside <- sandbox.run(outsideArgv, withWrites)
      gone    <- missing(outsideFile)
      inside  <- sandbox.run(Chunk("/bin/sh", "-c", script, "sh", insideFile.toString), withWrites)
      landed  <- text(insideFile)
      blocked <- sandbox.run(Chunk("/bin/sh", "-c", script, "sh", blockedFile.toString), noWrites)
      stayed  <- missing(blockedFile)
      secret  <- sandbox.run(Chunk("/bin/cat", dirs.outside.resolve("secret.txt").toString), withWrites)
      note    <- sandbox.run(Chunk("/bin/cat", workspace.resolve("note.txt").toString), withWrites)
      linked  <- sandbox.run(
        Chunk("/bin/sh", "-c", script, "sh", link.resolve("hidden.txt").toString),
        withWrites,
      )
      linkGone <- missing(through)
      lang     <- sandbox.run(Chunk("/bin/sh", "-c", """printf %s "$LANG""""), noWrites)
      home     <- sandbox.run(
        Chunk("/bin/sh", "-c", """printf '%s\n%s' "$HOME" "$GIT_CONFIG_GLOBAL""""),
        noWrites,
      )
      token   <- sandbox.run(Chunk("/bin/sh", "-c", """printf %s "$GH_TOKEN""""), noWrites)
      devNull <- sandbox.run(Chunk("/bin/sh", "-c", "printf x > /dev/null"), noWrites)
      tempDir <- sandbox.run(Chunk("/bin/sh", "-c", """printf %s "$TMPDIR""""), noWrites)
      toolOpt <- sandbox.run(
        Chunk(
          "/bin/sh",
          "-c",
          """printf '%s\n%s\n%s\n%s' "$JDK_JAVA_OPTIONS" "$JAVA_TOOL_OPTIONS" "$TMP" "$TEMP"""",
        ),
        noWrites,
      )
      touched <- sandbox.run(Chunk("/bin/sh", "-c", """touch "$TMPDIR/ok""""), noWrites)
      dir     = Path.of(tempDir.stdout)
      parent  = Option(dir.getParent).getOrElse(dir)
      sibling = parent.resolve("terret-sibling-denied")
      sibTouch <- sandbox.run(Chunk("/usr/bin/touch", sibling.toString), noWrites)
      okFile   <- ZIO.attemptBlocking(Files.exists(dir.resolve("ok"))).orDie
      sibFile  <- ZIO.attemptBlocking(Files.exists(sibling)).orDie
      quiet    <- sandbox.profile(noWrites)
      jdkPrior <- zio.System.env(SessionLaunch.JdkOptions).orElseSucceed(None)
      handle   <- sandbox.start(Chunk("/bin/sleep", "5"), noWrites, 1000, DenialTag.probe)
      _        <- handle.kill
      _        <- handle.awaitExit
    yield
      val closedLn = closed.split('\n')
      val openedLn = opened.split('\n')
      val quietLn  = quiet.split('\n')
      val tmpRead  = "(allow file-read* (subpath \"" + tempDir.stdout + "\"))"
      val tmpWrite = "(allow file-write* (subpath \"" + tempDir.stdout + "\"))"
      val parRead  = "(allow file-read* (subpath \"" + parent.toString + "\"))"
      val parWrite = "(allow file-write* (subpath \"" + parent.toString + "\"))"
      val pinned   = SessionLaunch.appendJdk(jdkPrior.map(_.trim).filter(_.nonEmpty), tempDir.stdout)
      val fields   = toolOpt.stdout.split("\n", -1)
      val jdkLine  = fields.lift(0)
      val javaLine = fields.lift(1)
      val tmpLine  = fields.lift(2)
      val tempLine = fields.lift(3)
      assertTrue(
        !closed.contains(outsideFile.toString),
        !closedLn.contains("(allow network*)"),
        openedLn.contains("(allow network*)"),
        closed.contains("(deny default (with message \"" + DenialTag.probe.text + "\"))"),
      ) && assertTrue(
        closed.contains("(vnode-type 7)"),
        closed.contains("(allow file-read* (literal \"/\"))"),
        closedLn.contains(data("/var")),
        !closedLn.contains("(allow file-read* (subpath \"/var\"))"),
      ) && assertTrue(
        !closedLn.contains("(allow file-read* (subpath \"/private\"))"),
        !closedLn.contains("(allow file-read* (subpath \"/tmp\"))"),
        !closedLn.contains("(allow file-read* (subpath \"/private/tmp\"))"),
        !closedLn.contains("(allow file-read* (subpath \"/var/folders\"))"),
      ) && assertTrue(
        !closedLn.contains("(allow file-write* (subpath \"/var/folders\"))"),
        tempDir.code == 0,
        tempDir.stdout.nonEmpty,
        quiet.contains(tmpRead),
      ) && assertTrue(
        quiet.contains(tmpWrite),
        !quietLn.contains(parRead),
        !quietLn.contains(parWrite),
        jdkLine.contains(pinned),
      ) && assertTrue(
        javaLine.contains(""),
        tmpLine.contains(tempDir.stdout),
        tempLine.contains(tempDir.stdout),
        toolOpt.code == 0,
      ) && assertTrue(
        touched.code == 0,
        okFile,
        TestHome.denied(sibTouch, sibling),
        !sibFile,
      ) && assertTrue(
        TestHome.denied(outside, outsideFile),
        gone,
        inside.code == 0,
        landed == "x",
      ) && assertTrue(
        TestHome.denied(blocked, blockedFile),
        stayed,
        !secret.stdout.contains("nope"),
        TestHome.denied(secret, dirs.outside.resolve("secret.txt")),
      ) && assertTrue(
        note.stdout.contains("yes"),
        note.code == 0,
        TestHome.denied(linked, link.resolve("hidden.txt")),
        linkGone,
      ) && assertTrue(
        lang.stdout == "C",
        lang.code == 0,
        home.stdout == "\n/dev/null",
        token.stdout.isEmpty,
      ) && assertTrue(devNull.code == 0)

  private def refused(sandbox: ShellSandbox, argv: Chunk[String], workspace: Path, outsideFile: Path) =
    val bounds = ShellBounds(workspace, Chunk(workspace), Chunk(workspace), network = false, writable = true)
    sandbox.run(argv, bounds).either.flatMap {
      case Left(SandboxError.Unavailable) => missing(outsideFile).map(gone => assertTrue(gone))
      case other                          => ZIO.succeed(assertTrue(other == Left(SandboxError.Unavailable)))
    }

  private def ask(root: Workspace, ceiling: Ceiling, params: Json, sandbox: ShellSandbox) =
    PermissionChoice.decide(
      PermissionPolicy.Clamp(ceiling),
      ceiling,
      root,
      Chunk.empty,
      Chunk.empty,
      params,
      FileRoots.unchanged,
      sandbox = sandbox,
    )

  private def shell(command: String): Json =
    Json.Obj(
      "toolCall" -> Json.Obj(
        "toolCallId" -> Json.Str("call_1"),
        "kind"       -> Json.Str("execute"),
        "rawInput"   -> Json.Obj("command" -> Json.Str(command)),
      ),
      "options" -> options,
    )

  private def tlsProfile(
      work: AbsPath,
      temp: AbsPath,
      writable: Boolean,
      present: String => Option[AbsPath],
  ): String =
    val writes = if writable then Chunk(work) else Chunk.empty
    SeatbeltProfile.render(
      ShellSandbox.policyOf(
        Chunk(work),
        writes,
        work,
        network = false,
        writable = writable,
        jdk = None,
        sbt = None,
        caches = Chunk.empty,
        temp = Some(temp),
        existingSystem = present,
      )
    )

  private def renderPolicy(
      work: AbsPath,
      caches: Chunk[CacheGrant],
      jdkRoot: AbsPath,
      jdkLink: AbsPath,
      sbtRoot: AbsPath,
      sbtLink: AbsPath,
      temp: AbsPath,
      writable: Boolean,
      network: Boolean,
  ): String =
    val writes = if writable then Chunk(work) else Chunk.empty
    SeatbeltProfile.render(
      ShellSandbox.policyOf(
        Chunk(work),
        writes,
        work,
        network,
        writable,
        Some(Granted(jdkRoot, jdkLink)),
        Some(Granted(sbtRoot, sbtLink)),
        caches,
        Some(temp),
        _ => None,
      )
    )

  private def personalRoots(home: Path): Chunk[String] =
    Chunk(
      "Desktop",
      "Documents",
      "Downloads",
      "Library/Mobile Documents",
      "Library/Application Support/Firefox",
      "Library/Application Support/BraveSoftware",
      "Library/Application Support/Google/Chrome",
      "Library/Safari",
    ).map(path => home.resolve(path).toString) :+ "/Volumes"

  private def denySub(operation: String, path: String): String =
    s"""(deny $operation (subpath "$path") (with message "${DenialTag.probe.text}"))"""

  private def readSub(path: String): String =
    s"(allow file-read* (subpath \"$path\"))"

  private def writeSub(path: String): String =
    s"(allow file-write* (subpath \"$path\"))"

  private def meta(path: String): String =
    s"(allow file-read-metadata (literal \"$path\"))"

  private def data(path: String): String =
    s"(allow file-read-data (require-all (literal \"$path\") (vnode-type SYMLINK)))"

  private def denyRead(path: String): String =
    s"(deny file-read* (literal \"$path\"))"

  private def denyWrite(path: String): String =
    s"(deny file-write* (literal \"$path\"))"

  private def follows(lines: Array[String], earlier: String, later: String): Boolean =
    val left  = lines.indexOf(earlier)
    val right = lines.indexOf(later)
    left >= 0 && right > left

  private def shellQuote(raw: String): String =
    "'" + raw.replace("'", "'\\''") + "'"

  private def scratch =
    ZIO.attemptBlocking {
      val id        = UUID.randomUUID.toString
      val root      = repoRoot(Path.of("").toAbsolutePath).resolve(Path.of("target", "shell-sandbox-e2e", id))
      val workspace = root.resolve("workspace")
      val outside   = root.resolve("outside")
      Files.createDirectories(workspace)
      Files.createDirectories(outside)
      Dirs(root, workspace, outside)
    }.orDie

  private def repoRoot(start: Path): Path =
    if Files.exists(start.resolve("histos.scala")) then start
    else
      Option(start.getParent) match
        case Some(parent) => repoRoot(parent)
        case None         => start

  private def deleteTree(root: Path): ZIO[Any, Nothing, Unit] =
    ZIO.attemptBlocking {
      def delete(path: Path): Unit =
        if Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS) then
          val kids = Files.list(path)
          try kids.forEach(child => delete(child))
          finally kids.close()
        Files.deleteIfExists(path)
      if Files.exists(root) then delete(root)
    }.ignore

  private def write(path: Path, body: String) =
    ZIO.attemptBlocking(Files.writeString(path, body)).orDie

  private def text(path: Path) =
    ZIO.attemptBlocking(if Files.exists(path) then Files.readString(path) else "").orDie

  private def missing(path: Path) =
    ZIO.attemptBlocking(!Files.exists(path)).orDie

  private final case class Dirs(root: Path, workspace: Path, outside: Path)
end ShellSandboxSpec
