package terret.catalog

import zio.test.*
import zio.{Chunk, IO, Ref, Scope, ZIO, durationInt}

import java.nio.file.{Files, Path}

object BearerMintSpec extends ZIOSpecDefault:
  private val minted    = "sk-minted-token"
  private val refreshed = "sk-refreshed-token"
  private val helper    = HelperCommand("/opt/terret/bin/token-helper")

  def spec = suite("bearer mint")(
    test("a token command is cached, and a refresh asks the helper to log in again") {
      ZIO.scoped {
        for
          dir     <- scratch
          seen    <- Ref.make(Chunk.empty[Boolean])
          catalog <- AliasCatalog.files(dir)
          built   <- ZIO.fromEither(provider(helper, 5)).mapError(_ => CatalogFault.Rejected)
          _       <- catalog.upsertProvider(built)
          mint    <- BearerMint.live(catalog, recording(seen))
          auth = ThinkerAuth.Provider(AuthProviderName("bedrock-sso"))
          first  <- mint.bearer(auth, refresh = false)
          second <- mint.bearer(auth, refresh = false)
          _      <- TestClock.adjust(3301.seconds)
          third  <- mint.bearer(auth, refresh = false)
          fourth <- mint.bearer(auth, refresh = true)
          runs   <- seen.get
        yield assertTrue(
          first.map(_.wire).contains(minted),
          second.map(_.wire).contains(minted),
          third.map(_.wire).contains(minted),
          fourth.map(_.wire).contains(refreshed),
          runs == Chunk(false, false, true),
        )
      }
    },
    test("a refresh marks the helper environment and a normal run clears a stale mark") {
      val env = new java.util.HashMap[String, String]()
      env.put(BearerMint.Expired, "stale")
      TokenCommand.loginFlag(env, refresh = false)
      val cleared = Option(env.get(BearerMint.Expired))
      TokenCommand.loginFlag(env, refresh = true)
      assertTrue(cleared.isEmpty, Option(env.get(BearerMint.Expired)).contains("1"))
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
          built   <- ZIO.fromEither(provider(helper, 1)).mapError(_ => CatalogFault.Rejected)
          _       <- catalog.upsertProvider(built)
          mint    <- BearerMint.live(catalog, stuck)
          fiber   <- mint.bearer(ThinkerAuth.Provider(AuthProviderName("bedrock-sso")), refresh = false).either.fork
          _       <- TestClock.adjust(1.second)
          result  <- fiber.join
        yield assertTrue(result == Left(MintFault.TimedOut))
      }
    },
  )

  private def provider(command: HelperCommand, timeout: Long): Either[AuthProvider.Reject, AuthProvider] =
    AuthProvider.from(AuthProviderName("bedrock-sso"), command, Chunk.empty, None, timeout)

  private def recording(seen: Ref[Chunk[Boolean]]): TokenCommand = new:
    def run(provider: AuthProvider, refresh: Boolean): IO[MintFault, (Secret, Long)] =
      val raw = if refresh then refreshed else minted
      seen.update(_ :+ refresh) *>
        ZIO.fromEither(Secret.from(raw)).mapBoth(_ => MintFault.Malformed, secret => (secret, 3600L))

  private val stuck: TokenCommand = new:
    def run(provider: AuthProvider, refresh: Boolean): IO[MintFault, (Secret, Long)] =
      ZIO.never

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
