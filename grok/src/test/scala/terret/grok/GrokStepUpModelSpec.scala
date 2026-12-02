package terret.grok

import heddle.client.{Client, ClientError}
import heddle.http.{Method, Request, Response, Status}
import terret.model.ModelKey
import zio.{IO, Ref, Scope, ZIO}
import zio.json.*
import zio.json.ast.Json
import zio.test.*

import java.nio.file.{Files, Path}

object GrokStepUpModelSpec extends ZIOSpecDefault:
  import GrokStepUpModel.Error

  private val response =
    """{"status":"completed","output":[{"type":"reasoning"},{"type":"message","role":"assistant",
      |"status":"completed","content":[{"type":"output_text","text":"require_step_up"}]}]}""".stripMargin

  private val named = """[models]
                        |default = "review"
                        |[model.review]
                        |model = "configured-model"
                        |model_provider = "gateway"
                        |[model_providers.gateway]
                        |base_url = "https://inference.example/v1"
                        |api_backend = "responses"
                        |env_key = ["CLASSIFIER_MISSING", "CLASSIFIER_TOKEN"]
                        |""".stripMargin

  def spec = suite("Grok step-up inference")(
    test("the configured model/provider and credential produce a stateless, tool-free Responses request") {
      val metadata = """{"action":"call","readOnly":false,"permissions":[]}"""
      ZIO.scoped {
        for
          file <- config(named)
          seen <- Ref.make(Option.empty[Request])
          _    <- TestSystem.putEnv("CLASSIFIER_TOKEN", "fixture-token")
          http = client(req => seen.set(Some(req)).as(Response.json(response)))
          text <- GrokStepUpModel.live(file, None, http)("system instructions", metadata)
          sent <- seen.get.someOrFailException
          body = sent.body.text.flatMap(_.fromJson[Json.Obj].toOption)
        yield assertTrue(
          text == "require_step_up",
          sent.method == Method.POST,
          sent.url.render == "https://inference.example/v1/responses",
          sent.header("Authorization").contains("Bearer fixture-token"),
          body.flatMap(_.get("model")).contains(Json.Str("configured-model")),
          body.flatMap(_.get("instructions")).contains(Json.Str("system instructions")),
          body.flatMap(_.get("input")).contains(Json.Str(metadata)),
          body.flatMap(_.get("store")).contains(Json.Bool(false)),
          body.flatMap(_.get("tools")).isEmpty,
          !sent.body.text.exists(_.contains("fixture-token")),
        )
      }
    },
    test("the direct xAI default uses XAI_API_KEY and never forwards it to a custom endpoint") {
      ZIO.scoped {
        for
          direct <- config("[models]\ndefault = 'grok-4.7'\n")
          custom <- config(named.replace("env_key = [\"CLASSIFIER_MISSING\", \"CLASSIFIER_TOKEN\"]", ""))
          seen   <- Ref.make(List.empty[Request])
          _      <- TestSystem.putEnv("XAI_API_KEY", "fixture-xai-token")
          http = client(req => seen.update(req :: _).as(Response.json(response)))
          text   <- GrokStepUpModel.live(direct, None, http)("system", "metadata")
          denied <- GrokStepUpModel.live(custom, None, http)("system", "metadata").either
          sent   <- seen.get
        yield assertTrue(
          text == "require_step_up",
          denied == Left(Error.Unavailable),
          sent.size == 1,
          sent.headOption.exists(_.url.render == "https://api.x.ai/v1/responses"),
          sent.headOption.flatMap(_.header("Authorization")).contains("Bearer fixture-xai-token"),
        )
      }
    },
    test("an explicitly configured chat backend also requires one completed assistant response") {
      val completed =
        """{"choices":[{"index":0,"finish_reason":"stop","message":{"role":"assistant","content":"deny"}}]}"""
      ZIO.scoped {
        for
          file <- config(named.replace("responses", "chat_completions"))
          seen <- Ref.make(Option.empty[Request])
          _    <- TestSystem.putEnv("CLASSIFIER_TOKEN", "fixture-token")
          http = client(req => seen.set(Some(req)).as(Response.json(completed)))
          text <- GrokStepUpModel.live(file, Some(ModelKey("review")), http)("system", "metadata")
          sent <- seen.get.someOrFailException
          body = sent.body.text.flatMap(_.fromJson[Json.Obj].toOption)
        yield assertTrue(
          text == "deny",
          sent.url.render == "https://inference.example/v1/chat/completions",
          body
            .flatMap(_.get("messages"))
            .contains(
              Json.Arr(
                Json.Obj("role" -> Json.Str("system"), "content" -> Json.Str("system")),
                Json.Obj("role" -> Json.Str("user"), "content"   -> Json.Str("metadata")),
              )
            ),
        )
      }
    },
    test("HTTP errors, incomplete output, refusals, extra output items, and oversized bodies fail closed") {
      val broken = List(
        Response.json(response.replace("completed", "incomplete")),
        Response.json(response.replace("output_text", "refusal")),
        Response.json(response.replace("reasoning", "function_call")),
        Response.json(response + (" " * 65536)),
      )
      ZIO.scoped {
        for
          file <- config(named)
          _    <- TestSystem.putEnv("CLASSIFIER_TOKEN", "fixture-token")
          bad  <- ZIO.foreach(broken) { reply =>
            GrokStepUpModel.live(file, None, client(_ => ZIO.succeed(reply)))("system", "metadata").either
          }
          down <- GrokStepUpModel
            .live(file, None, client(_ => ZIO.succeed(Response.empty(Status.ServiceUnavailable))))(
              "system",
              "metadata",
            )
            .either
        yield assertTrue(bad.forall(_ == Left(Error.InvalidResponse)), down == Left(Error.Unavailable))
      }
    },
    test("unknown model, insecure endpoint, and mismatched credential scope refuse without an HTTP request") {
      val never = client(_ => ZIO.dieMessage("unexpected HTTP request"))
      ZIO.scoped {
        for
          file     <- config(named)
          insecure <- config(named.replace("https://", "http://"))
          mismatch <- config(
            named.replace("model_provider =", "base_url = 'https://other.example/v1'\nmodel_provider =")
          )
          unknown <- GrokStepUpModel.live(file, Some(ModelKey("missing")), never)("system", "metadata").either
          invalid <- GrokStepUpModel.live(insecure, None, never)("system", "metadata").either
          leaked  <- GrokStepUpModel.live(mismatch, None, never)("system", "metadata").either
        yield assertTrue(unknown == Left(Error.Unavailable), invalid == unknown, leaked == unknown)
      }
    },
  )

  private def client(send: Request => IO[ClientError, Response]): Client = new:
    def batched(req: Request): IO[ClientError, Response]           = send(req)
    def streaming(req: Request): ZIO[Scope, ClientError, Response] = send(req)

  private def config(text: String): ZIO[Scope, Nothing, Path] =
    for
      root <- GrokHomeSpec.scratch
      file = root.resolve("config.toml")
      _ <- ZIO.attemptBlocking(Files.writeString(file, text)).orDie
    yield file
end GrokStepUpModelSpec
