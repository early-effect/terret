package terret.app.watch

import zio.{IO, ZIO}
import zio.test.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.security.MessageDigest

object WatchScriptSpec extends ZIOSpecDefault:
  def spec = suite("watch script assembly")(
    test("the served script matches the assembled linker asset and a missing link stays explicit") {
      for
        expected <- read {
          val repo  = Path.of(sys.env.getOrElse("HISTOS_REPO", "."))
          val asset = repo.resolve("app/src/main/resources/terret/watch.js")
          Option.when(Files.isRegularFile(asset))(digest(Files.readString(asset)))
        }
        response <- ZIO.succeed(WatchScript.response)
        actual   <- read(response.body.text.map(digest))
      yield assertTrue(expected match
        case Some(hash) => response.status.code == 200 && actual.contains(hash)
        case None       => response.status.code == 404 && response.body.text.contains(WatchScript.Missing))
    }
  )

  private enum AssetError:
    case Read(kind: String)

  private def read[A](value: => A): IO[AssetError, A] =
    ZIO.attempt(value).mapError(error => AssetError.Read(error.getClass.getName))

  private def digest(text: String): Vector[Byte] =
    MessageDigest.getInstance("SHA-256").digest(text.getBytes(StandardCharsets.UTF_8)).toVector
end WatchScriptSpec
