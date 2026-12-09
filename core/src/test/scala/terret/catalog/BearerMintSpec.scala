package terret.catalog

import zio.test.*
import zio.{Chunk, Scope, ZIO, durationInt}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

object BearerMintSpec extends ZIOSpecDefault:
  private val minted    = "sk-minted-token"
  private val refreshed = "sk-refreshed-token"

  def spec = suite("bearer mint")(
    test("a token command is cached, and a refresh asks the helper to log in again") {
      ZIO.scoped {
        for
          dir <- scratch
          marker = dir.resolve("runs")
          catalog <- AliasCatalog.files(dir)
          command <- script(dir, marker, login = true)
          _       <- catalog.upsertProvider(provider(command, 5))
          mint    <- BearerMint.live(catalog)
          auth = ThinkerAuth.Provider(AuthProviderName("bedrock-sso"))
          first  <- mint.bearer(auth, refresh = false)
          second <- mint.bearer(auth, refresh = false)
          _      <- TestClock.adjust(3301.seconds)
          third  <- mint.bearer(auth, refresh = false)
          fourth <- mint.bearer(auth, refresh = true)
          runs   <- ZIO.attemptBlocking(Chunk.fromIterable(Files.readAllLines(marker).asScala))
        yield assertTrue(
          first.map(_.wire).contains(minted),
          second.map(_.wire).contains(minted),
          third.map(_.wire).contains(minted),
          fourth.map(_.wire).contains(refreshed),
          runs == Chunk("", "", "1"),
        )
      }
    },
    test("no auth sends nothing, an env var is read, and a missing secret is unavailable") {
      ZIO.scoped {
        for
          dir     <- scratch
          catalog <- AliasCatalog.files(dir)
          mint    <- BearerMint.live(catalog)
          _       <- TestSystem.putEnv("LOCAL_MODEL_TOKEN", minted)
          none    <- mint.bearer(ThinkerAuth.None, refresh = false)
          env     <- mint.bearer(ThinkerAuth.Env(EnvName("LOCAL_MODEL_TOKEN")), refresh = false)
          missing <- mint.bearer(ThinkerAuth.Secret(CredentialName("openai")), refresh = false).either
        yield assertTrue(
          none.isEmpty,
          env.map(_.wire).contains(minted),
          missing == Left(MintFault.Unavailable),
        )
      }
    },
    test("a helper that does not finish is stopped") {
      ZIO.scoped {
        for
          dir     <- scratch
          catalog <- AliasCatalog.files(dir)
          command <- script(dir, dir.resolve("unused"), login = false)
          _       <- catalog.upsertProvider(provider(command, 1))
          mint    <- BearerMint.live(catalog)
          result  <- mint.bearer(ThinkerAuth.Provider(AuthProviderName("bedrock-sso")), refresh = false).either
        yield assertTrue(result == Left(MintFault.TimedOut))
      }
    },
  )

  private def provider(command: HelperCommand, timeout: Long): AuthProvider =
    AuthProvider(AuthProviderName("bedrock-sso"), command, Chunk.empty, None, timeout)

  private def script(dir: Path, marker: Path, login: Boolean): ZIO[Any, HelperReject, HelperCommand] =
    val body =
      if login then s"""#!/bin/sh
           |printf '%s\\n' "$${GROK_AUTH_EXPIRED:-}" >> ${marker}
           |if [ "$$GROK_AUTH_EXPIRED" = "1" ]; then
           |  printf '%s\\n' '{"access_token":"$refreshed","expires_in":3600}'
           |else
           |  printf '%s\\n' '{"access_token":"$minted","expires_in":3600}'
           |fi
           |""".stripMargin
      else """#!/bin/sh
          |exec sleep 30
          |""".stripMargin
    val path = dir.resolve(if login then "mint.sh" else "sleep.sh")
    ZIO
      .attemptBlocking {
        Files.writeString(path, body, UTF_8)
        Files.setPosixFilePermissions(path, PosixFilePermissions.fromString("rwx------"))
        path.toString
      }
      .orDie
      .flatMap(raw => ZIO.fromEither(HelperCommand.from(raw)))

  private def scratch: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(
      ZIO.attempt {
        val root = Path.of("target").toAbsolutePath
        Files.createDirectories(root)
        Files.createTempDirectory(root, "bearer-mint")
      }.orDie
    )(dir => ZIO.attempt(remove(dir)).ignore)

  private def remove(dir: Path): Unit =
    if Files.isDirectory(dir) then
      val children = Files.list(dir)
      try children.forEach(child => remove(child))
      finally children.close()
    Files.deleteIfExists(dir)
    ()
end BearerMintSpec
