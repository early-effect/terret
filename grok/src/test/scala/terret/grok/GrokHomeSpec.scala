package terret.grok

import org.tomlj.Toml
import terret.proc.PrivateDir
import zio.test.*
import zio.{Random, Scope, UIO, ZIO}

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}
import java.util.UUID

object GrokHomeSpec extends ZIOSpecDefault:
  def spec = suite("Grok home")(
    test("sanitizes every semantic form of a root MCP key and keeps typed values and model tables") {
      ZIO
        .foreach(ambientForms) { ambient =>
          GrokToml.withoutAmbientMcp(ambient + "\n" + safe).map { sanitized =>
            val result = Toml.parse(sanitized)
            assertTrue(
              !result.hasErrors(),
              !result.keySet().contains("mcp_servers"),
              Toml.equals(result, Toml.parse(safe)),
              sanitized.contains("[models]"),
              sanitized.contains("[model.\"grok-4.7-bedrock\"]"),
            )
          }
        }
        .map(_.reduceOption(_ && _).getOrElse(assertTrue(false)))
    },
    test("malformed TOML and a duplicate semantic key fail closed") {
      for
        broken <- GrokToml.withoutAmbientMcp("[mcp_servers.bad\ncommand = 'ignored'").either
        dupe   <- GrokToml.withoutAmbientMcp("mcp_servers = {}\n'mcp_servers' = {}").either
      yield assertTrue(broken == Left(GrokHomeError.SourceMalformed), dupe == Left(GrokHomeError.SourceMalformed))
    },
    test("an isolated copy has private permissions and its history outlives the scoped home") {
      ZIO.scoped {
        for
          dir <- scratch
          source   = dir.resolve("config.toml")
          state    = dir.resolve("state")
          original = ambientInline + "\n" + safe
          _     <- ZIO.attemptBlocking(Files.writeString(source, original)).orDie
          first <- ZIO
            .scoped {
              for
                home <- ZIO.serviceWithZIO[GrokHome](_.open(GrokHome.History.Fresh))
                file = home.path.resolve("config.toml")
                mode    <- ZIO.attemptBlocking(Files.getPosixFilePermissions(file)).orDie
                dirMode <- ZIO.attemptBlocking(Files.getPosixFilePermissions(home.path)).orDie
                history <- ZIO.attemptBlocking(home.path.resolve("sessions").toRealPath()).orDie
                _       <- ZIO.attemptBlocking(Files.writeString(history.resolve("marker"), "owned")).orDie
              yield (home, history, mode, dirMode)
            }
            .provideLayer(GrokHome.layer(source, state))
          (home, history, fileMode, dirMode) = first
          second <- ZIO.scoped(
            GrokHome.live(source, state).open(GrokHome.History.Resume(home.history)).flatMap { found =>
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
          missing <- homes.open(GrokHome.History.Fresh).either
          _       <- ZIO.attemptBlocking {
            Files.writeString(source, safe)
            Files.createDirectory(legacy)
            Files.writeString(legacy.resolve("record"), "old")
            val store = Files.createDirectories(
              state.resolve("grok-history"),
              PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rwx------")),
            )
            Files.createSymbolicLink(store.resolve(historyId.toString), legacy)
          }.orDie
          escaped <- ZIO.scoped(homes.open(GrokHome.History.Resume(historyId))).either
          old     <- ZIO.attemptBlocking(Files.readString(legacy.resolve("record"))).orDie
        yield assertTrue(
          missing == Left(GrokHomeError.SourceUnreadable),
          escaped == Left(GrokHomeError.HistoryUnavailable),
          old == "old",
        )
      }
    },
  )

  private[grok] val historyId: UUID = UUID.fromString("22222222-2222-2222-2222-222222222222")

  private[grok] val stub: GrokHome = new:
    def open(history: GrokHome.History): UIO[GrokHome.Prepared] =
      val id = history match
        case GrokHome.History.Fresh      => Random.nextUUID
        case GrokHome.History.Resume(id) => ZIO.succeed(id)
      id.map(uuid => GrokHome.Prepared(Path.of("/isolated-grok-home", uuid.toString), uuid))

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

  private val safe =
    """|[models]
       |default = "grok-4.7-bedrock"
       |
       |[model."grok-4.7-bedrock"]
       |env_key = "AWS_PROFILE"
       |max_context = 100_000
       |temperature = 0.0
       |limited = false
       |expires = 2026-12-02T14:00:00-05:00
       |launch = 2026-12-02
       |deadline = 2026-12-02T14:00:00
       |clock = 14:00:00
       |limits = [inf, -inf, nan, -0.0]
       |metadata = { "" = "kept", "unicode.key" = "雪", "quote'" = "it’s a 'quote'", mcp_servers = "nested" }
       |prompt = '''
       |[mcp_servers.this_is_text]
       |mcp_servers = 'also text'
       |'''
       |
       |[[model."grok-4.7-bedrock".reasoning_efforts]]
       |name = "low"
       |[[model."grok-4.7-bedrock".reasoning_efforts]]
       |name = "high"
       |
       |["mcp_servers.literal"]
       |enabled = false
       |""".stripMargin
end GrokHomeSpec
