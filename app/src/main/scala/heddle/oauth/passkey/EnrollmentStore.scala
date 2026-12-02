package heddle.oauth.passkey

import zio.{Chunk, IO, ZIO}

import java.nio.file.{Files, NoSuchFileException, Path, StandardCopyOption}

/** Adapter for Heddle's snapshot: derive the credential IDs from the very rows used to open the store. */
object EnrollmentStore:
  def file(path: Path): IO[PasskeyStoreError, (PasskeyStore, Chunk[Chunk[Byte]])] =
    for
      raw <- ZIO
        .attemptBlocking(Files.readString(path))
        .catchSome { case _: NoSuchFileException => ZIO.succeed("") }
        .mapError(error => PasskeyStoreError.Unreadable(error.getClass.getSimpleName))
      rows <- ZIO.fromEither(PasskeyStore.decode(raw))
      capacity = PasskeyStore.DefaultCapacity
      _     <- ZIO.fail(PasskeyStoreError.Capacity(capacity)).when(rows.size > capacity)
      store <- PasskeyStore.open(capacity, rows, save(path, _))
    yield (store, Chunk.fromIterable(rows.map(_.id)))

  private def save(path: Path, text: String): IO[PasskeyStoreError, Unit] =
    val write = ZIO.scoped {
      for
        dir <- ZIO.attemptBlocking(Files.createDirectories(path.getParent))
        tmp <- ZIO.acquireRelease(ZIO.attemptBlocking(Files.createTempFile(dir, ".passkeys-", ".tmp")))(file =>
          ZIO.attemptBlocking(Files.deleteIfExists(file)).ignore
        )
        _ <- ZIO.attemptBlocking {
          Files.writeString(tmp, text)
          Files.move(tmp, path, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
        }
      yield ()
    }
    write.mapError(error => PasskeyStoreError.Unwritable(error.getClass.getSimpleName))
end EnrollmentStore
