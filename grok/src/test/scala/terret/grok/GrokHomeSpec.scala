package terret.grok

import terret.proc.PrivateDir
import zio.test.*
import zio.test.Assertion.{anything, isLeft, isSubtype}
import zio.{Random, Scope, UIO, ZIO}

import java.nio.charset.StandardCharsets
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, LinkOption, Path}
import java.util.UUID

object GrokHomeSpec extends ZIOSpecDefault:
  def spec = suite("Grok home")(
    test("a scoped home writes only allowed settings for every ambient MCP spelling") {
      ZIO.scoped {
        for
          root <- scratch
          source = root.resolve("config.toml")
          home   = GrokHome.live(source, root.resolve("state"))
          results <- ZIO.foreach(ambientForms) { ambient =>
            val contents = unknownRoot + ambient + "\n" + sourceConfig
            ZIO.scoped {
              for
                _        <- ZIO.attemptBlocking(Files.writeString(source, contents)).orDie
                history  <- home.reserve
                prepared <- home.open(history.history)
                isolated <- ZIO.attemptBlocking(Files.readString(prepared.path.resolve("config.toml"))).orDie
              yield assertTrue(isolated == expected)
            }
          }
        yield results.reduceOption(_ && _).getOrElse(assertTrue(false))
      }
    },
    test("auth.json beside the source is a symlink and ambient mcp_servers stay out of the home") {
      ZIO.scoped {
        for
          root <- scratch
          source = root.resolve("config.toml")
          auth   = root.resolve("auth.json")
          home   = GrokHome.live(source, root.resolve("state"))
          _ <- ZIO.attemptBlocking {
            Files.writeString(source, ambientInline + "\n" + sourceConfig)
            Files.writeString(auth, "fixture-credential")
          }.orDie
          history  <- home.reserve
          prepared <- home.open(history.history)
          observed <- ZIO.attemptBlocking {
            val link   = prepared.path.resolve("auth.json")
            val target = Option.when(Files.isSymbolicLink(link))(Files.readSymbolicLink(link))
            val config = Files.readString(prepared.path.resolve("config.toml"))
            (target, Files.exists(auth), config)
          }.orDie
          (target, sourceRemains, config) = observed
        yield assertTrue(
          target.contains(auth.toAbsolutePath),
          sourceRemains,
          !config.contains("mcp_servers"),
        )
      }
    },
    test("a missing auth.json leaves no credential link and still drops mcp_servers") {
      ZIO.scoped {
        for
          root <- scratch
          source = root.resolve("config.toml")
          home   = GrokHome.live(source, root.resolve("state"))
          _        <- ZIO.attemptBlocking(Files.writeString(source, ambientInline + "\n" + sourceConfig)).orDie
          history  <- home.reserve
          prepared <- home.open(history.history)
          observed <- ZIO.attemptBlocking {
            val link   = prepared.path.resolve("auth.json")
            val config = Files.readString(prepared.path.resolve("config.toml"))
            (!Files.exists(link, LinkOption.NOFOLLOW_LINKS), config)
          }.orDie
          (absent, config) = observed
        yield assertTrue(absent, !config.contains("mcp_servers"))
      }
    },
    test("invalid TOML and duplicate ignored tables fail before allocating the home state") {
      ZIO.scoped {
        for
          root <- scratch
          source = root.resolve("config.toml")
          state  = root.resolve("state")
          home   = GrokHome.live(source, state)
          _      <- ZIO.attemptBlocking(Files.writeString(source, "[mcp_servers.bad\ncommand = 'ignored'")).orDie
          broken <- home.reserve.either
          _      <- ZIO.attemptBlocking(Files.writeString(source, "[mcp_servers.bad]\n['mcp_servers'.bad]\n")).orDie
          dupe   <- home.reserve.either
          exists <- ZIO.attemptBlocking(Files.exists(state)).orDie
        yield assertTrue(!exists) && assertMalformed(broken) && assertMalformed(dupe)
      }
    },
    test("an isolated copy has private permissions and its history outlives the scoped home") {
      ZIO.scoped {
        for
          dir <- scratch
          source   = dir.resolve("config.toml")
          state    = dir.resolve("state")
          original = ambientInline + "\n" + sourceConfig
          _     <- ZIO.attemptBlocking(Files.writeString(source, original)).orDie
          first <- ZIO
            .scoped {
              for
                homes <- ZIO.service[GrokHome]
                fresh <- homes.reserve
                home  <- homes.open(fresh.history)
                _     <- fresh.retain
                file = home.path.resolve("config.toml")
                mode     <- ZIO.attemptBlocking(Files.getPosixFilePermissions(file)).orDie
                dirMode  <- ZIO.attemptBlocking(Files.getPosixFilePermissions(home.path)).orDie
                history  <- ZIO.attemptBlocking(home.path.resolve("sessions").toRealPath()).orDie
                empty    <- homes.backing(fresh.history).map(_ == GrokHome.Backing.Empty)
                _        <- ZIO.attemptBlocking(Files.writeString(history.resolve("marker"), "owned")).orDie
                occupied <- homes.backing(fresh.history).map(_ == GrokHome.Backing.Occupied)
              yield (home, history, mode, dirMode, empty && occupied)
            }
            .provideLayer(GrokHome.layer(source, state))
          (home, history, fileMode, dirMode, guarded) = first
          second <- ZIO.scoped(
            GrokHome.live(source, state).open(home.history).flatMap { found =>
              ZIO.attemptBlocking(Files.readString(found.path.resolve("sessions/marker"))).orDie.map(found -> _)
            }
          )
          (restored, marker) = second
          observed <- ZIO.attemptBlocking {
            (!Files.exists(home.path), !Files.exists(restored.path), Files.readString(source), state.toRealPath())
          }.orDie
          (gone, restoredGone, unchanged, realState) = observed
        yield assertTrue(
          home.path != restored.path,
          home.history == restored.history,
          gone && restoredGone,
          history.startsWith(realState),
          marker == "owned",
          guarded,
          unchanged == original,
          fileMode == PosixFilePermissions.fromString("rw-------"),
          dirMode == PosixFilePermissions.fromString("rwx------"),
        )
      }
    },
    test("missing source and a symlink substituted for a restored history directory are refused") {
      ZIO.scoped {
        for
          root <- scratch
          source = root.resolve("config.toml")
          state  = root.resolve("state")
          legacy = root.resolve("old-sessions")
          homes  = GrokHome.live(source, state)
          missing <- homes.reserve.either
          _       <- ZIO.attemptBlocking {
            Files.writeString(source, sourceConfig)
            Files.createDirectory(legacy)
            Files.writeString(legacy.resolve("record"), "old")
            val store = Files.createDirectories(
              state.resolve("grok-history"),
              PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rwx------")),
            )
            Files.createSymbolicLink(store.resolve(historyId.toString), legacy)
          }.orDie
          escaped <- ZIO.scoped(homes.open(historyId)).either
          old     <- ZIO.attemptBlocking(Files.readString(legacy.resolve("record"))).orDie
        yield assertTrue(
          missing == Left(GrokHomeError.SourceUnreadable),
          escaped == Left(GrokHomeError.HistoryUnavailable),
          old == "old",
        )
      }
    },
    test("a permission store key percent-encodes the workspace path") {
      assertTrue(
        encodeCwd("/Users/russ/projects/early-effect/terret") ==
          Right("%2FUsers%2Fruss%2Fprojects%2Fearly-effect%2Fterret"),
        encodeCwd("/work/a b") == Right("%2Fwork%2Fa%20b"),
        encodeCwd("x" * 256) == Left(StoreKey.TooLong),
      )
    },
  )

  private def encodeCwd(raw: String): Either[StoreKey, String] =
    val encoded = raw
      .getBytes(StandardCharsets.UTF_8)
      .map { byte =>
        val value = byte & 0xff
        if unreserved(value) then value.toChar.toString else percent(value)
      }
      .mkString
    if encoded.length > 255 then Left(StoreKey.TooLong) else Right(encoded)

  private def unreserved(value: Int): Boolean =
    (value >= 'A' && value <= 'Z') ||
      (value >= 'a' && value <= 'z') ||
      (value >= '0' && value <= '9') ||
      value == '-' || value == '_' || value == '.' || value == '~'

  private def percent(value: Int): String =
    s"%${hex(value >>> 4)}${hex(value & 0xf)}"

  private def hex(nibble: Int): Char =
    val code = if nibble < 10 then '0' + nibble else 'A' + (nibble - 10)
    code.toChar

  private enum StoreKey:
    case TooLong

  private[grok] val historyId: UUID = UUID.fromString("22222222-2222-2222-2222-222222222222")

  private[grok] val stub: GrokHome = new:
    def reserve: UIO[GrokHome.Reservation]            = Random.nextUUID.map(GrokHome.Reservation(_, ZIO.unit))
    def backing(history: UUID): UIO[GrokHome.Backing] = ZIO.succeed(GrokHome.Backing.Occupied)
    def open(history: UUID): UIO[GrokHome.Prepared]   =
      ZIO.succeed(GrokHome.Prepared(Path.of("/isolated-grok-home", history.toString), history))

  private[grok] def scratch: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(
      PrivateDir.open(Path.of("target").toAbsolutePath).orDieWith(_ => new IllegalStateException("target"))
    )(
      PrivateDir.remove
    )

  private val ambientInline = "mcp_servers = { local = { command = 'ambient-inline' } }"

  private val ambientForms = List(
    ambientInline,
    "'mcp_servers'.local.command = 'ambient-dotted'",
    "\"mcp_\\u0073ervers\" = false",
    "[mcp_servers.local]\ncommand = 'ambient-table'",
    "['mcp_servers'.\"local.with.dot\"]\ncommand = 'ambient-quoted-table'",
    "[[mcp_servers.local]]\ncommand = 'ambient-array'\n[[mcp_servers.local]]\ncommand = 'second'",
    "[[\"mcp_\\u0073ervers\".local]]\ncommand = 'ambient-escaped-table'",
  )

  private val unknownRoot = "future_setting = 'root-only'\n"

  private val sourceConfig =
    """|[models]
       |default = "grok-4.7-bedrock"
       |disabled_models = []
       |future_default = "unknown-default"
       |
       |[model."grok-4.7-bedrock"]
       |model = "us.xai.grok-4.7"
       |name = "Grok 4.7 (Local Test)"
       |model_provider = "bedrock.test"
       |context_window = 500_000
       |context_windows = [500_000, 1_000_000]
       |max_completion_tokens = 128_000
       |reasoning_efforts = [{ value = "low" }, { value = "high", default = true }]
       |future_model_setting = { secret = "unknown-model-value" }
       |
       |[model_providers."bedrock.test"]
       |base_url = "https://example.invalid/openai/v1"
       |api_backend = "chat_completions"
       |auth_provider = "bedrock-sso"
       |extra_headers = { "X-Test.Trace" = '  qa, "quoted" C:\logs  ' }
       |env_key = "TEST_TOKEN"
       |query_params = {}
       |future_provider_setting = "unknown-provider-value"
       |
       |[model_providers.unused]
       |base_url = "https://unused.example.invalid/v1"
       |
       |[auth_provider.bedrock-sso]
       |command = "/sandbox/bin/token-helper"
       |args = ["--json", "--region", "test-region", "--profile", '  qa,prod  ', "--format", "v1", "--role", "test", "--audience", "grok", "--quiet"]
       |token_ttl_secs = 3600
       |timeout_secs = 300
       |future_auth_setting = "unknown-auth-value"
       |
       |[auth_provider.unused]
       |command = "/sandbox/bin/unused-helper"
       |
       |["mcp_servers.literal"]
       |enabled = false
       |""".stripMargin

  private val expected =
    """|[auth_provider."bedrock-sso"]
       |args = ["--json", "--region", "test-region", "--profile", "  qa,prod  ", "--format", "v1", "--role", "test", "--audience", "grok", "--quiet"]
       |command = "/sandbox/bin/token-helper"
       |timeout_secs = 300
       |token_ttl_secs = 3600
       |
       |[model."grok-4.7-bedrock"]
       |context_window = 500000
       |context_windows = [500000, 1000000]
       |max_completion_tokens = 128000
       |model = "us.xai.grok-4.7"
       |model_provider = "bedrock.test"
       |name = "Grok 4.7 (Local Test)"
       |reasoning_efforts = [{ value = "low" }, { default = true, value = "high" }]
       |
       |[model_providers."bedrock.test"]
       |api_backend = "chat_completions"
       |auth_provider = "bedrock-sso"
       |base_url = "https://example.invalid/openai/v1"
       |env_key = "TEST_TOKEN"
       |extra_headers = { "X-Test.Trace" = "  qa, \"quoted\" C:\\logs  " }
       |query_params = {}
       |
       |[models]
       |default = "grok-4.7-bedrock"
       |disabled_models = []
       |""".stripMargin

  private def assertMalformed(result: Either[GrokHomeError, GrokHome.Reservation]): TestResult =
    assert(result)(isLeft(isSubtype[GrokHomeError.SourceMalformed](anything)))
end GrokHomeSpec
