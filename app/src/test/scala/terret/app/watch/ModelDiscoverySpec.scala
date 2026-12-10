package terret.app.watch

import zio.test.*
import zio.{Chunk, Ref}

object ModelDiscoverySpec extends ZIOSpecDefault:
  private val openai =
    """{"data":[{"id":"grok-4","object":"model"},{"id":"grok-4","object":"model"}]}"""

  private val profiles =
    """{"inferenceProfileSummaries":[{"inferenceProfileId":"us.xai.grok-4.7","status":"ACTIVE"}]}"""

  def spec = suite("model discovery")(
    test("fixture lists keep the ids and drop a repeat") {
      assertTrue(
        ModelLists.openai(openai) == Right(Chunk("grok-4")),
        ModelLists.bedrock(profiles) == Right(Chunk("us.xai.grok-4.7")),
        ModelLists.openai("[]").isLeft,
      )
    },
    test("a host becomes the base the lister would call") {
      assertTrue(
        ModelLists.endpoint("llama.example") == Right("https://llama.example/v1"),
        ModelLists.endpoint("localhost:11434") == Right("http://localhost:11434/v1"),
        ModelLists.endpoint("10.0.0.4:8080") == Right("https://10.0.0.4:8080/v1"),
      )
    },
    test("a public host that is not loopback must be https") {
      assertTrue(ModelLists.endpoint("http://llama.example").isLeft)
    },
    test("a 401 with a stored secret retries once") {
      for
        calls <- Ref.make(0)
        transport = stub(calls, bearer => if bearer.isEmpty then (401, "") else (200, openai))
        listed <- ModelDiscovery.readOpenAi("https://host.example/v1/models", Some("sk-test"), transport)
        count  <- calls.get
      yield assertTrue(listed == SourceList.Ready(Chunk("grok-4")), count == 2)
    },
    test("a 401 with nothing stored is a missing key and does not retry") {
      for
        calls <- Ref.make(0)
        transport = stub(calls, _ => (401, ""))
        listed <- ModelDiscovery.readOpenAi("https://host.example/v1/models", None, transport)
        count  <- calls.get
      yield assertTrue(listed == SourceList.Unavailable("a key is missing"), count == 1)
    },
    test("an sso config keeps the role and drops a region that is only a partition") {
      val profiles = BedrockGrant.parse(config)
      val chosen   = BedrockGrant.choose(profiles, None, None)
      assertTrue(
        profiles.map(_.name) == Chunk("us-dev", "other"),
        chosen.map(_.role).contains("DefaultDevEngineeringAccess"),
        chosen.toOption.flatMap(_.region).isEmpty,
        profiles.find(_.name == "other").flatMap(_.region).contains("us-west-2"),
        BedrockGrant.loginArgv("us-dev") == Right(List("aws", "sso", "login", "--profile", "us-dev")),
        BedrockGrant.loginArgv("-nope").isLeft,
        BedrockGrant.loginArgv("has space").isLeft,
        BedrockGrant.profilesArgv("us west", "us-dev").isLeft,
      )
    },
    test("a wildcard allow keeps the catalog except a denied id") {
      val grant = BedrockGrant.policies(Chunk(allowAll, denyAstra))
      val ids   = BedrockGrant.visible(grant, "us-west-2", Chunk("us.xai.grok-4.7", "us.xai.astra"))
      assertTrue(ids == Chunk("us.xai.grok-4.7"))
    },
    test("an explicit allow keeps an id only when the region catalog also names it") {
      val grant = BedrockGrant.policies(Chunk(explicit))
      val ids   =
        BedrockGrant.visible(grant, "us-west-2", Chunk("us.xai.grok-4.7", "us.xai.astra", "us.anthropic.claude"))
      assertTrue(
        ids == Chunk("us.anthropic.claude", "us.xai.grok-4.7"),
        BedrockGrant
          .saveBase("openai.gpt-6.2-sol", "us-west-2")
          .contains("https://bedrock-mantle.us-west-2.api.aws/openai/v1"),
        BedrockGrant
          .saveBase("us.xai.grok-4.7", "us-west-2")
          .contains(
            "https://bedrock-runtime.us-west-2.amazonaws.com/openai/v1"
          ),
        BedrockGrant.saveBase("us.anthropic.claude", "us-west-2").isEmpty,
      )
    },
    test("a profile that is not in the config never starts login") {
      for
        calls  <- Ref.make(0)
        result <- ModelDiscovery.signIn(
          "-nope",
          "us-west-2",
          Chunk.empty,
          terret.catalog.AliasCatalog.empty,
          new ModelDiscovery.AwsRun:
            def run(argv: List[String])   = zio.ZIO.fail("no")
            def login(argv: List[String]) = calls.update(_ + 1).unit
          ,
          zio.ZIO.succeed(config),
          zio.ZIO.succeed(None),
        )
        count <- calls.get
      yield assertTrue(result.isLeft, count == 0)
    },
    test("an expired fixture shows Sign in and does not list models") {
      for
        editor <- ModelDiscovery.form(
          terret.catalog.AliasCatalog.empty,
          terret.model.ModelCatalog.empty,
          WatchQuery.default.copy(view = WatchView.Models, source = ModelSource.Bedrock),
          expired,
          zio.ZIO.succeed(config),
          zio.ZIO.succeed(None),
        )
        html <- WatchPage.render(
          Chunk.empty,
          None,
          Chunk.empty,
          WatchQuery.default.copy(view = WatchView.Models, source = ModelSource.Bedrock),
          None,
          "csrf",
          Chunk.empty,
          form = editor,
        )
      yield assertTrue(
        editor.session == AwsSession.SignedOut,
        editor.models.isEmpty,
        editor.profile == "us-dev",
        html.contains("Sign in"),
        html.contains("aws login expired"),
      )
    },
    test("the model combo is the allowlist, and an unreadable policy is not the catalog") {
      for
        calls  <- Ref.make(Chunk.empty[List[String]])
        editor <- ModelDiscovery.form(
          terret.catalog.AliasCatalog.empty,
          terret.model.ModelCatalog.empty,
          WatchQuery.default.copy(view = WatchView.Models, source = ModelSource.Bedrock, region = Some("us-west-2")),
          answering(calls),
          zio.ZIO.succeed(config),
          zio.ZIO.succeed(None),
        )
        html <- WatchPage.render(
          Chunk.empty,
          None,
          Chunk.empty,
          WatchQuery.default.copy(view = WatchView.Models, source = ModelSource.Bedrock),
          None,
          "csrf",
          Chunk.empty,
          form = editor,
        )
        asked  <- calls.get
        unread <- ModelDiscovery.form(
          terret.catalog.AliasCatalog.empty,
          terret.model.ModelCatalog.empty,
          WatchQuery.default.copy(view = WatchView.Models, source = ModelSource.Bedrock),
          unreadable,
          zio.ZIO.succeed(config),
          zio.ZIO.succeed(None),
        )
      yield assertTrue(
        editor.models == Chunk("us.anthropic.claude", "us.xai.grok-4.7"),
        !editor.models.contains("us.xai.astra"),
        html.contains("us.xai.grok-4.7"),
        html.contains("Refresh session"),
        !html.contains("us.xai.astra"),
        asked.exists(_.contains("list-inference-profiles")),
        unread.unavailable.contains(BedrockGrant.PolicyUnreadable),
        unread.models.isEmpty,
        unread.session == AwsSession.SignedIn,
      )
    },
  )

  private val config =
    """[profile us-dev]
      |sso_session = us
      |sso_role_name = DefaultDevEngineeringAccess
      |region = us
      |[profile other]
      |sso_role_name = OtherRole
      |region = us-west-2
      |[profile static]
      |aws_access_key_id = hidden
      |""".stripMargin

  private val identity =
    """{"Arn":"arn:aws:sts::000000000000:assumed-role/AWSReservedSSO_DefaultDevEngineeringAccess_ab/session"}"""

  private val allowAll =
    """{"Statement":[{"Effect":"Allow","Action":"bedrock:*","Resource":"*"}]}"""

  private val denyAstra =
    """{"Statement":[{"Effect":"Deny","Action":"bedrock:InvokeModel","Resource":"arn:aws:bedrock:us-west-2:000000000000:inference-profile/us.xai.astra"}]}"""

  private val explicit =
    """{"Statement":[
      |{"Effect":"Allow","Action":["bedrock:InvokeModel","bedrock:InvokeModelWithResponseStream","bedrock:Converse"],
      |"Resource":[
      |"arn:aws:bedrock:us-west-2:000000000000:inference-profile/us.xai.grok-4.7",
      |"arn:aws:bedrock:us-west-2:000000000000:inference-profile/us.anthropic.claude",
      |"arn:aws:bedrock:us-east-1:000000000000:inference-profile/openai.gpt-6.2-sol"
      |]}
      |]}""".stripMargin

  private val catalogJson =
    """{"inferenceProfileSummaries":[
      |{"inferenceProfileId":"us.xai.grok-4.7"},
      |{"inferenceProfileId":"us.xai.astra"},
      |{"inferenceProfileId":"us.anthropic.claude"}
      |]}""".stripMargin

  private val attached =
    """{"AttachedPolicies":[{"PolicyArn":"arn:aws:iam::000000000000:policy/bedrock"}]}"""

  private val versionMeta =
    """{"Policy":{"DefaultVersionId":"v1"}}"""

  private val expired: ModelDiscovery.AwsRun = new:
    def run(argv: List[String])   = zio.ZIO.fail("aws login expired")
    def login(argv: List[String]) = zio.ZIO.unit

  private val unreadable: ModelDiscovery.AwsRun = new:
    def run(argv: List[String]) =
      if argv.contains("get-caller-identity") then zio.ZIO.succeed(identity)
      else zio.ZIO.fail("AccessDenied")
    def login(argv: List[String]) = zio.ZIO.unit

  private def answering(calls: Ref[Chunk[List[String]]]): ModelDiscovery.AwsRun = new:
    def run(argv: List[String]) =
      calls.update(_ :+ argv) *> (
        if argv.contains("get-caller-identity") then zio.ZIO.succeed(identity)
        else if argv.contains("list-attached-role-policies") then zio.ZIO.succeed(attached)
        else if argv.contains("get-policy") then zio.ZIO.succeed(versionMeta)
        else if argv.contains("get-policy-version") then zio.ZIO.succeed(explicit)
        else if argv.contains("list-role-policies") then zio.ZIO.succeed("""{"PolicyNames":[]}""")
        else if argv.contains("list-inference-profiles") then zio.ZIO.succeed(catalogJson)
        else zio.ZIO.fail("unexpected")
      )
    def login(argv: List[String]) = zio.ZIO.unit

  private def stub(calls: Ref[Int], reply: Option[String] => (Int, String)): ModelDiscovery.Transport =
    new ModelDiscovery.Transport:
      def send(url: String, bearer: Option[String]) =
        calls.update(_ + 1).as {
          val (status, body) = reply(bearer)
          ModelDiscovery.Reply(status, body)
        }
end ModelDiscoverySpec
