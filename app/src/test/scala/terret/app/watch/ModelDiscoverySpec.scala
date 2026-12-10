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
  )

  private def stub(calls: Ref[Int], reply: Option[String] => (Int, String)): ModelDiscovery.Transport =
    new ModelDiscovery.Transport:
      def send(url: String, bearer: Option[String]) =
        calls.update(_ + 1).as {
          val (status, body) = reply(bearer)
          ModelDiscovery.Reply(status, body)
        }
end ModelDiscoverySpec
