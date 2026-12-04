package terret.grok

import terret.model.{CatalogDiagnostic, CatalogError, ModelKey}
import zio.{Chunk, ConfigProvider, ZIO}
import zio.test.*

import java.nio.file.{Files, Path}
object GrokModelsSpec extends ZIOSpecDefault:
  def spec = suite("Grok models")(
    test("default rereads [models].default and is independent of the catalog") {
      ZIO.scoped {
        for
          root <- GrokHomeSpec.scratch
          path = root.resolve("config.toml")
          _    <- ZIO.attemptBlocking(Files.writeString(path, "[models]\ndefault = 'grok-4.7'\n")).orDie
          read <- GrokModels.read(path).default
        yield assertTrue(read.contains(ModelKey("grok-4.7")))
      }
    },
    test("known rereads the source and sorts model names, including quoted keys and empty tables") {
      val original =
        """|[model.vertigo-qwen]
           |[model."grok-4.7"]
           |name = "Grok"
           |[models]
           |default = "grok-4.7"
           |[other.table]
           |name = "ignored"
           |""".stripMargin
      ZIO.scoped {
        for
          root <- GrokHomeSpec.scratch
          path  = root.resolve("config.toml")
          known = GrokModels.read(path).known
          _       <- ZIO.attemptBlocking(Files.writeString(path, original)).orDie
          initial <- known
          _       <- ZIO.attemptBlocking(Files.writeString(path, "[model.replacement]\nname = 'Replacement'\n")).orDie
          updated <- known
          _       <- ZIO.attemptBlocking(Files.delete(path)).orDie
          gone    <- known.either
        yield assertTrue(
          initial == Chunk(ModelKey("grok-4.7"), ModelKey("vertigo-qwen")),
          updated == Chunk(ModelKey("replacement")),
          gone == Left(CatalogError.Unreadable(path.toString)),
        )
      }
    },
    test("fromMap decodes typed fields, dotted names, indexed arrays, and references through the same seam") {
      val provider = ConfigProvider.fromMap(
        Map(
          "models/default"                        -> "example.v2",
          "models/allowed_models[0]"              -> "example.v2",
          "models/disabled_models"                -> "<nil>",
          "model/example.v2/context_windows[0]"   -> "256000",
          "model/example.v2/vision"               -> "true",
          "model/example.v2/model_provider"       -> "custom.v1",
          "model_providers/custom.v1/api_backend" -> "responses",
          "model_providers/custom.v1/env_key"     -> "TEST_TOKEN",
          "mcp_servers/ambient/command"           -> "ignored",
        ),
        pathDelim = "/",
      )
      GrokConfigSource.decode(provider).map { settings =>
        val model      = settings.models.get("example.v2")
        val connection = settings.modelProviders.get("custom.v1")
        assertTrue(
          settings.defaults.default.contains("example.v2"),
          settings.defaults.allowedModels.contains(Chunk("example.v2")),
          settings.defaults.disabledModels.contains(Chunk.empty),
          settings.defaults.hiddenModels.isEmpty,
          model.flatMap(_.contextWindows).contains(Chunk(256000L)),
          model.flatMap(_.vision).contains(true),
          connection.flatMap(_.apiBackend).contains(GrokSettings.ApiBackend.Responses),
          connection.flatMap(_.envKey).contains(GrokSettings.EnvKey.Single("TEST_TOKEN")),
          !GrokToml.encode(settings).contains("mcp_servers"),
        )
      }
    },
    test("launch and catalog diagnostics omit rejected primitive values and dynamic keys") {
      ZIO.scoped {
        for
          root <- GrokHomeSpec.scratch
          path   = root.resolve("config.toml")
          state  = root.resolve("state")
          config = "[model.synthetic-private-name]\nvision = 'synthetic-rejected-boolean'\n" +
            "max_retries = 'synthetic-rejected-integer'\ntemperature = 'synthetic-rejected-decimal'\n"
          _       <- ZIO.attemptBlocking(Files.writeString(path, config)).orDie
          catalog <- GrokModels.read(path).known.either
          launch  <- GrokHome.live(path, state).open(GrokHome.History.Fresh).either
        yield assertTrue(
          catalog == Left(CatalogError.Malformed(path.toString, CatalogDiagnostic.InvalidSettings)),
          launch == Left(
            GrokHomeError.SourceMalformed(
              GrokConfigDiagnostic.InvalidSettings(
                Chunk("model.<name>.max_retries", "model.<name>.temperature", "model.<name>.vision")
              )
            )
          ),
        )
      }
    },
    test("a present array entry without its required value and a nested scalar both fail decoding") {
      ZIO.scoped {
        for
          root <- GrokHomeSpec.scratch
          path = root.resolve("config.toml")
          _ <- ZIO
            .attemptBlocking(
              Files.writeString(
                path,
                "[model.example]\nreasoning_efforts = [{ default = true }]\nvision = { flag = true }\n",
              )
            )
            .orDie
          result <- GrokConfigSource.toml(path).load.either
        yield assertTrue(
          result == Left(
            GrokConfigSource.Error.Malformed(
              GrokConfigDiagnostic.InvalidSettings(
                Chunk("model.<name>.reasoning_efforts", "model.<name>.vision")
              )
            )
          )
        )
      }
    },
    test("reserved path delimiters cannot turn an ignored TOML key into a model setting") {
      val separators = Chunk("\uFEFF", "\\" + "uFeFf", "\\" + "U0000FEFF")
      ZIO.scoped {
        for
          root <- GrokHomeSpec.scratch
          path = root.resolve("config.toml")
          errors <- ZIO.foreach(separators) { separator =>
            val input = s"\"model${separator}example${separator}vision\" = true\n"
            ZIO.attemptBlocking(Files.writeString(path, input)).orDie *> GrokModels.read(path).known.either
          }
        yield assertTrue(
          errors == separators.map(_ =>
            Left(CatalogError.Malformed(path.toString, CatalogDiagnostic.ReservedDelimiter))
          )
        )
      }
    },
    test("empty and bracket-suffixed model names cannot silently enter the catalog") {
      val names = Chunk("", "example[0]")
      ZIO.scoped {
        for
          root <- GrokHomeSpec.scratch
          path = root.resolve("config.toml")
          errors <- ZIO.foreach(names) { name =>
            val input = s"[model.\"$name\"]\nvision = true\n"
            ZIO.attemptBlocking(Files.writeString(path, input)).orDie *> GrokModels.read(path).known.either
          }
        yield assertTrue(
          errors == names.map(_ => Left(CatalogError.Malformed(path.toString, CatalogDiagnostic.InvalidSettings)))
        )
      }
    },
    test("duplicate model tables fail decoding") {
      ZIO.scoped {
        for
          root <- GrokHomeSpec.scratch
          path = root.resolve("config.toml")
          _      <- ZIO.attemptBlocking(Files.writeString(path, "[model.example]\n[model.\"example\"]\n")).orDie
          result <- GrokModels.read(path).known.either
        yield assertTrue(
          result == Left(
            CatalogError.Malformed(
              path.toString,
              CatalogDiagnostic.InvalidSyntax,
            )
          )
        )
      }
    },
    test("an override path is kept, an empty path is rejected, and absent is the default file") {
      assertTrue(
        GrokModels.resolve(Some("/var/terret/grok.toml")) == Right(Path.of("/var/terret/grok.toml")),
        GrokModels.resolve(Some("")) == Left(GrokModelsPathError.Empty),
        GrokModels.resolve(Some("  ")) == Left(GrokModelsPathError.Empty),
        GrokModels.resolve(Some("broken\u0000path")) == Left(GrokModelsPathError.Invalid),
        GrokModels.resolve(None) == Right(GrokModels.defaultPath),
      )
    },
  )
