package terret.session

import terret.harness.{ContinuationError, ContinuationRef, HarnessKey, SavedContinuation}
import terret.model.ModelKey
import terret.permission.{Ceiling, Permission, SessionTools, ToolGrant}
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, Promise, Ref, Scope, ZIO, durationInt}

import java.nio.charset.StandardCharsets
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}

object SessionIndexSpec extends ZIOSpecDefault:
  def spec = suite("session index")(
    test("a checkpoint survives reopening and preserves permissions and grants") {
      ZIO.scoped {
        for
          root   <- ZIO.fromEither(Workspace.from("/work"))
          ref    <- ZIO.fromEither(ContinuationRef.from(HarnessKey("scripted"), 1, "conversation/42"))
          legacy <- ZIO.fromEither(ContinuationRef.from(HarnessKey("scripted"), 0, "conversation/42"))
          row = SessionRow(
            SessionId("terret-1"),
            root,
            Ceiling(Set(Permission.ReadWorkspace, Permission.RunCommands)),
            Some(ModelKey("test-model")),
            SessionTools.Chosen(Chunk(ToolGrant("histos", Some(Set("version"))))),
            SavedContinuation.Pending,
          )
          other = row.copy(session = SessionId("terret-2"), continuation = SavedContinuation.ProcessLocal)
          dir <- scratch
          state = dir.resolve("state")
          path  = state.resolve(SessionIndex.FileName)
          index        <- SessionIndex.file(path)
          publish      <- Ref.make(Chunk.empty[CheckpointReceipt])
          _            <- index.publish(row)(receipt => publish.update(_ :+ receipt))
          committed    <- publish.get
          pending      <- SessionIndex.file(path).flatMap(_.get(row.session))
          reserved     <- index.checkpoint(row.session, legacy).either
          missing      <- index.checkpoint(other.session, ref).either
          (receipt, _) <- index.checkpoint(row.session, ref).zipPar(index.save(other).as(other.session))
          reopened     <- SessionIndex.file(path)
          got          <- reopened.get(row.session)
          independent  <- reopened.get(other.session)
          mode         <- ZIO.attemptBlocking(Files.getPosixFilePermissions(path))
          dirMode      <- ZIO.attemptBlocking(Files.getPosixFilePermissions(state))
        yield assertTrue(
          pending.contains(row),
          committed == Chunk(CheckpointReceipt.Durable),
          reserved == Left(SessionIndexError.Unwritable),
          missing == Left(SessionIndexError.Unwritable),
          receipt == CheckpointReceipt.Durable,
          got.contains(row.copy(continuation = SavedContinuation.Saved(ref))),
          independent.contains(other),
          mode == PosixFilePermissions.fromString("rw-------"),
          dirMode == PosixFilePermissions.fromString("rwx------"),
        )
      }
    },
    test("a warm read observes the committed snapshot while the writer still holds its permit") {
      ZIO.scoped {
        for
          root <- ZIO.fromEither(Workspace.from("/work"))
          dir  <- scratch
          row = SessionRow(SessionId("published"), root, Ceiling.closed, None, SessionTools.Unset)
          index     <- SessionIndex.file(dir.resolve(SessionIndex.FileName))
          committed <- Promise.make[Nothing, Unit]
          release   <- Promise.make[Nothing, Unit]
          got       <- ZIO.scoped {
            val write = index.publish(row)(_ => committed.succeed(()) *> release.await)
            (for
              _      <- write.forkScoped
              _      <- committed.await
              reader <- index.get(row.session).timeout(1.second).forkScoped
              _      <- TestClock.adjust(1.second)
              got    <- reader.join
            yield got).ensuring(release.succeed(()))
          }
        yield assertTrue(got.flatten.contains(row))
      }
    },
    test("a no-op index publishes and checkpoints with a process-local receipt") {
      val index = SessionIndex.empty
      for
        root <- ZIO.fromEither(Workspace.from("/work"))
        ref  <- ZIO.fromEither(ContinuationRef.from(HarnessKey("scripted"), 1, "conversation/42"))
        row = SessionRow(SessionId("volatile"), root, Ceiling.closed, None, SessionTools.Unset)
        receipts <- Ref.make(Chunk.empty[CheckpointReceipt])
        _        <- index.publish(row)(receipt => receipts.update(_ :+ receipt))
        publish  <- receipts.get
        saved    <- index.checkpoint(row.session, ref)
        found    <- index.get(row.session)
      yield assertTrue(
        publish == Chunk(CheckpointReceipt.ProcessLocal),
        saved == CheckpointReceipt.ProcessLocal,
        found.isEmpty,
      )
    },
    test("provider keys and continuation payloads are bounded without exposing the payload in diagnostics") {
      val key     = HarnessKey("scripted-2")
      val payload = "é" * (ContinuationRef.MaxPayloadBytes / 2)
      assertTrue(
        HarnessKey.from("scripted-2") == Right(key),
        HarnessKey.from("Scripted").isLeft,
        HarnessKey.from("a" * 65).isLeft,
        ContinuationRef.from(key, 1, payload).exists(ref => ref.payload == payload && !ref.toString.contains(payload)),
        ContinuationRef.from(key, 1, payload + "é") == Left(ContinuationError.PayloadTooLarge),
        ContinuationRef.from(key, -1, "id") == Left(ContinuationError.InvalidVersion),
        ContinuationRef.from(key, 1, "") == Left(ContinuationError.EmptyPayload),
      )
    },
    test("a missing file is empty and a bad file is malformed") {
      ZIO.scoped {
        for
          dir     <- scratch
          missing <- SessionIndex.file(dir.resolve("absent.json"))
          empty   <- missing.get(SessionId("none"))
          path = dir.resolve(SessionIndex.FileName)
          _      <- ZIO.attempt(Files.writeString(path, "{")).orDie
          broken <- SessionIndex.file(path)
          failed <- broken.get(SessionId("none")).either
        yield assertTrue(empty.isEmpty, failed == Left(SessionIndexError.Malformed))
      }
    },
    test("a bad row is skipped and a good row still loads") {
      ZIO.scoped {
        for
          root <- ZIO.fromEither(Workspace.from("/work"))
          ref  <- ZIO.fromEither(ContinuationRef.from(HarnessKey("grok"), 0, """{"sessionId":"terret-1"}"""))
          good = SessionRow(
            SessionId("terret-1"),
            root,
            Ceiling.closed,
            None,
            SessionTools.Unset,
            SavedContinuation.Saved(ref),
          )
          dir <- scratch
          path = dir.resolve(SessionIndex.FileName)
          _ <- ZIO
            .attempt(
              Files.writeString(
                path,
                """{"sessions":[{"session":"","workspace":"/work","allow":[],"model":null,"tools":{"grants":[],"narrowed":false}},{"session":"terret-1","workspace":"/work","allow":["ReadWorkspace"],"model":null,"tools":{"grants":[],"narrowed":false}},{"session":"terret-1","workspace":"/work","allow":[],"model":null,"tools":{"grants":[],"narrowed":false}}]}""",
                StandardCharsets.UTF_8,
              )
            )
            .orDie
          index <- SessionIndex.file(path)
          got   <- index.get(good.session)
          log   <- ZTestLogger.logOutput
        yield assertTrue(
          got == Some(good),
          log.map(_.message()) == Chunk("skipped session row: Session", "skipped session row: Duplicate"),
        )
      }
    },
    test("an unrelated save preserves opaque continuation payloads and future row fields") {
      val legacy =
        """{"session":"legacy","workspace":"/work","allow":["ReadWorkspace"],"tools":{"grants":[],"narrowed":false},"grokHistory":"22222222-2222-2222-2222-222222222222"}"""
      val legacyNoHistory =
        """{"session":"legacy-no-history","workspace":"/work","allow":[],"tools":{"grants":[],"narrowed":true}}"""
      val newRow =
        """{"session":"known","workspace":"/work","allow":[],"tools":{"grants":[],"narrowed":true},"continuation":{"kind":"saved","harness":"scripted","version":1,"payload":"conversation/42"}}"""
      val future =
        """{"session":"future","workspace":"/work","allow":[],"tools":{"grants":[],"narrowed":true},"continuation":{"kind":"saved","harness":"another-harness","version":41,"payload":"opaque.41","checksum":"abc"}}"""
      val futureShape =
        """{"session":"future-shape","workspace":{"root":"/work"},"allow":[],"tools":{"grants":[],"narrowed":false},"continuation":{"kind":"external","resource":"store/17"}}"""
      val retained = List(newRow, future, futureShape).map(_.fromJson[Json])
      ZIO.scoped {
        for
          root <- ZIO.fromEither(Workspace.from("/work"))
          dir  <- scratch
          path = dir.resolve(SessionIndex.FileName)
          _ <- ZIO.attemptBlocking(
            Files.writeString(path, s"""{"sessions":[$legacy,$legacyNoHistory,$newRow,$future,$futureShape]}""")
          )
          index       <- SessionIndex.file(path)
          loaded      <- index.get(SessionId("legacy"))
          noHistory   <- index.get(SessionId("legacy-no-history"))
          unavailable <- index.get(SessionId("future-shape"))
          _           <- index.save(SessionRow(SessionId("unrelated"), root, Ceiling.closed, None, SessionTools.Unset))
          text        <- ZIO.attemptBlocking(Files.readString(path))
          result      <- ZIO.fromEither(text.fromJson[WireDocument]).orElseFail(SessionIndexError.Malformed)
          reopened    <- SessionIndex.file(path)
          migrated    <- reopened.get(SessionId("legacy"))
          migratedNoHistory <- reopened.get(SessionId("legacy-no-history"))
          supported         <- reopened.get(SessionId("known"))
          unknown           <- reopened.get(SessionId("future"))
        yield assertTrue(
          migrated == loaded,
          loaded.exists(row => row.workspace == root && row.allow == Ceiling.closed && row.tools == SessionTools.Unset),
          continuationOf(loaded) == ContinuationRef
            .from(
              HarnessKey("grok"),
              0,
              """{"sessionId":"legacy","history":"22222222-2222-2222-2222-222222222222"}""",
            )
            .toOption,
          migratedNoHistory == noHistory,
          noHistory.exists(_.tools == SessionTools.refused),
          continuationOf(noHistory) == ContinuationRef
            .from(
              HarnessKey("grok"),
              0,
              """{"sessionId":"legacy-no-history"}""",
            )
            .toOption,
          continuationOf(supported) == ContinuationRef.from(HarnessKey("scripted"), 1, "conversation/42").toOption,
          continuationOf(unknown) == ContinuationRef.from(HarnessKey("another-harness"), 41, "opaque.41").toOption,
          unavailable.isEmpty,
          !text.contains("\"grokHistory\""),
          retained.forall(_.exists(result.sessions.contains)),
        )
      }
    },
    test("a failed file commit leaves the cached row unchanged and releases its temp file") {
      ZIO.scoped {
        for
          root <- ZIO.fromEither(Workspace.from("/work"))
          dir  <- scratch
          path   = dir.resolve(SessionIndex.FileName)
          backup = dir.resolve("previous.json")
          row    = SessionRow(SessionId("committed"), root, Ceiling.closed, None, SessionTools.Unset)
          change = row.copy(tools = SessionTools.refused)
          index   <- SessionIndex.file(path)
          _       <- index.save(row)
          receipt <- Ref.make(Option.empty[CheckpointReceipt])
          _       <- ZIO.attemptBlocking {
            Files.move(path, backup)
            Files.createDirectory(path)
          }
          error        <- index.publish(change)(value => receipt.set(Some(value))).flip
          published    <- receipt.get
          got          <- index.get(row.session)
          tempReleased <- ZIO.attemptBlocking {
            val children = Files.list(dir)
            try children.noneMatch(_.getFileName.toString.startsWith(".sessions-"))
            finally children.close()
          }
          previous <- SessionIndex.file(backup).flatMap(_.get(row.session))
        yield assertTrue(
          error == SessionIndexError.Unwritable,
          published.isEmpty,
          got == Some(row),
          previous == Some(row),
          tempReleased,
        )
      }
    },
  )

  private final case class WireDocument(sessions: Chunk[Json]) derives JsonDecoder

  private def continuationOf(row: Option[SessionRow]): Option[ContinuationRef] =
    row.flatMap(_.continuation match
      case SavedContinuation.Saved(ref)                               => Some(ref)
      case SavedContinuation.ProcessLocal | SavedContinuation.Pending => None)

  private def scratch: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(
      ZIO.attempt {
        val root = Path.of("target")
        Files.createDirectories(root)
        Files.createTempDirectory(root, "session-index")
      }.orDie
    )(dir => ZIO.attempt(remove(dir)).ignore)

  private def remove(dir: Path): Unit =
    if Files.isDirectory(dir) then
      val children = Files.list(dir)
      try children.forEach(child => remove(child))
      finally children.close()
    Files.deleteIfExists(dir)
    ()
end SessionIndexSpec
