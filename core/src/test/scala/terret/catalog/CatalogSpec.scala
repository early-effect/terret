package terret.catalog

import terret.model.ModelKey
import terret.redact.Redact
import zio.test.*
import zio.{Chunk, Scope, ZIO}

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}

object CatalogSpec extends ZIOSpecDefault:
  private val token = "sk-test-secret"
  private val row   = AliasRow(
    Alias("sol"),
    Provider.OpenAi(BaseUrl("https://api.openai.com/v1")),
    UpstreamModel("gpt-6.2-sol"),
    ThinkerAuth.Secret(CredentialName("openai")),
    Worker.Unset,
    StrategyName.FailClosed,
  )

  def spec = suite("alias catalog")(
    test("a picker name is the alias, drive, or drive/run") {
      assertTrue(
        Route.parse("sol") == Right((Route.Proxy, Alias("sol"))),
        Route.parse("drive/sol") == Right((Route.Drive, Alias("sol"))),
        Route.parse("drive/run/sol") == Right((Route.DriveRun, Alias("sol"))),
        Route.names(Alias("sol")) == Chunk("sol", "drive/sol", "drive/run/sol"),
        Route.parse("drive") == Left(PickerFault.IllFormed),
        Route.parse("drive/run") == Left(PickerFault.IllFormed),
        Route.parse("run") == Left(PickerFault.IllFormed),
        Route.parse("drive/run/run") == Left(PickerFault.IllFormed),
        Route.parse("drive//sol") == Left(PickerFault.IllFormed),
        Alias.from("") == Left(AliasReject.Empty),
        Alias.from("drive") == Left(AliasReject.Illegal),
      )
    },
    test("a base url is https without a query, fragment, user info, or trailing slash") {
      assertTrue(
        BaseUrl.from("https://api.openai.com/v1") == Right(BaseUrl("https://api.openai.com/v1")),
        BaseUrl.from("http://api.openai.com/v1") == Left(BaseUrlReject.NotHttps),
        BaseUrl.from("http://127.0.0.1:11434/v1") == Right(BaseUrl("http://127.0.0.1:11434/v1")),
        BaseUrl.from("http://localhost:8080/v1") == Right(BaseUrl("http://localhost:8080/v1")),
        BaseUrl.from("https://api.openai.com/v1?q=1") == Left(BaseUrlReject.HasQuery),
        BaseUrl.from("https://api.openai.com/v1#x") == Left(BaseUrlReject.HasFragment),
        BaseUrl.from("https://user:secret@api.openai.com/v1") == Left(BaseUrlReject.HasUserInfo),
        BaseUrl.from("https://api.openai.com/v1/") == Left(BaseUrlReject.BadPath),
        BaseUrl.from("") == Left(BaseUrlReject.Empty),
      )
    },
    test("fail closed returns the transcript it was given") {
      val transcript = Chunk("system", "user")
      ContextStrategy.failClosed.forward(StrategyName.FailClosed, transcript).map { got =>
        assertTrue(got == transcript)
      }
    },
    test("the models file keeps the row and not the secret") {
      ZIO.scoped {
        for
          dir     <- scratch
          secret  <- ZIO.fromEither(Secret.from(token))
          catalog <- AliasCatalog.files(dir)
          refused <- AliasCatalog.files(Path.of("target")).either
          _       <- catalog.upsert(row)
          _       <- catalog.writeCredential(CredentialName("openai"), secret)
          listed  <- catalog.list
          again   <- AliasCatalog.files(dir).flatMap(_.resolve("drive/run/sol"))
          models  <- ZIO.attemptBlocking(Files.readString(dir.resolve(AliasCatalog.ModelsFile)))
          keys    <- ZIO.attemptBlocking(Files.readString(dir.resolve(AliasCatalog.CredentialsFile)))
          mode    <- ZIO.attemptBlocking(Files.getPosixFilePermissions(dir.resolve(AliasCatalog.ModelsFile)))
          keyMode <- ZIO.attemptBlocking(Files.getPosixFilePermissions(dir.resolve(AliasCatalog.CredentialsFile)))
          dirMode <- ZIO.attemptBlocking(Files.getPosixFilePermissions(dir))
          gone    <- catalog.delete(row.alias) *> catalog.resolve("sol")
          kept    <- catalog.readCredential(CredentialName("openai"))
        yield assertTrue(
          refused == Left(CatalogFault.Unwritable),
          listed == Chunk(
            RedactedAlias(
              row.alias,
              row.provider,
              row.upstream,
              ShownAuth.Secret(CredentialName("openai"), saved = true),
              Worker.Unset,
              StrategyName.FailClosed,
            )
          ),
          again == Resolution.Found(Route.DriveRun, row),
          Route.names(row.alias) == Chunk("sol", "drive/sol", "drive/run/sol"),
          !models.contains(token),
          keys.contains(token),
          secret.toString == Redact.Token,
          mode == PosixFilePermissions.fromString("rw-------"),
          keyMode == PosixFilePermissions.fromString("rw-------"),
          dirMode == PosixFilePermissions.fromString("rwx------"),
          gone == Resolution.Unknown,
          kept.contains(secret),
        )
      }
    },
    test("a selected worker is stored and an empty one is refused") {
      val selected = row.copy(worker = Worker.Selected(ModelKey("gpt-6.2-sol")))
      ZIO.scoped {
        for
          dir      <- scratch
          catalog  <- AliasCatalog.files(dir)
          _        <- catalog.upsert(selected)
          resolved <- catalog.resolve("sol")
        yield assertTrue(
          resolved == Resolution.Found(Route.Proxy, selected),
          Worker.select("gpt-6.2-sol") == Right(Worker.Selected(ModelKey("gpt-6.2-sol"))),
          Worker.select("") == Left(WorkerReject.Illegal),
        )
      }
    },
    test("an alias can name no key or a shared token command") {
      val built = AuthProvider.from(
        AuthProviderName("bedrock-sso"),
        HelperCommand("/opt/terret/bin/token-helper"),
        Chunk("--json", "--region", "us-west-2"),
        Some(3600),
        AuthProvider.DefaultTimeoutSecs.value,
      )
      ZIO.fromEither(built).mapError(_ => CatalogFault.Rejected).flatMap { helper =>
        val bedrock = row.copy(
          alias = Alias("bedrock"),
          provider = Provider.OpenAi(BaseUrl("https://bedrock-runtime.us-west-2.amazonaws.com/openai/v1")),
          upstream = UpstreamModel("us.xai.grok-4.7"),
          auth = ThinkerAuth.Provider(helper.name),
        )
        val local = row.copy(
          alias = Alias("qwen"),
          provider = Provider.OpenAi(BaseUrl("http://127.0.0.1:11434/v1")),
          upstream = UpstreamModel("unsloth"),
          auth = ThinkerAuth.None,
        )
        ZIO.scoped {
          for
            dir      <- scratch
            catalog  <- AliasCatalog.files(dir)
            missing  <- catalog.upsert(bedrock).either
            _        <- catalog.upsertProvider(helper)
            _        <- catalog.upsert(bedrock) *> catalog.upsert(local)
            models   <- ZIO.attemptBlocking(Files.readString(dir.resolve(AliasCatalog.ModelsFile)))
            resolved <- AliasCatalog.files(dir).flatMap(_.resolve("qwen"))
            held     <- catalog.deleteProvider(helper.name).either
            _        <- catalog.delete(bedrock.alias) *> catalog.deleteProvider(helper.name)
            gone     <- catalog.readProvider(helper.name)
          yield assertTrue(
            missing == Left(CatalogFault.Rejected),
            resolved == Resolution.Found(Route.Proxy, local),
            held == Left(CatalogFault.Rejected),
            gone.isEmpty,
            !models.contains(token),
            models.contains("bedrock-sso"),
            models.contains("/opt/terret/bin/token-helper"),
          )
        }
      }
    },
    test("a malformed models file is refused and an unknown name is not a row") {
      ZIO.scoped {
        for
          dir <- scratch
          _   <- ZIO.attemptBlocking {
            Files.createDirectories(dir)
            Files.writeString(dir.resolve(AliasCatalog.ModelsFile), "{\"aliases\":[{\"alias\":\"sol\"}]}\n")
          }
          catalog <- AliasCatalog.files(dir)
          bad     <- catalog.resolve("sol").either
          missing <- AliasCatalog.files(dir.resolve("empty")).flatMap(_.resolve("missing"))
          shaped  <- catalog.resolve("drive/")
        yield assertTrue(
          bad == Left(CatalogFault.Malformed),
          missing == Resolution.Unknown,
          shaped == Resolution.IllFormed,
        )
      }
    },
  )

  private def scratch: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(
      ZIO.attempt {
        val root = Path.of("target").toAbsolutePath
        Files.createDirectories(root)
        Files.createTempDirectory(root, "alias-catalog")
      }.orDie
    )(dir => ZIO.attempt(remove(dir)).ignore)

  private def remove(dir: Path): Unit =
    if Files.isDirectory(dir) then
      val children = Files.list(dir)
      try children.forEach(child => remove(child))
      finally children.close()
    Files.deleteIfExists(dir)
    ()
end CatalogSpec
