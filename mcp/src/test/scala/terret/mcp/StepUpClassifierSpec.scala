package terret.mcp

import terret.mcp.McpStepUpAction.*
import terret.mcp.StepUpClassifier.{Decision, Input, ModelError, Reason}
import terret.permission.Permission
import zio.{Duration, Promise, Ref, ZIO, durationInt}
import zio.json.*
import zio.json.ast.Json
import zio.test.*

object StepUpClassifierSpec extends ZIOSpecDefault:
  private val unknown = Input(Call)
  private val safe    = Decision.Allow(Reason.ReadOnly)
  private val mutate  = Decision.RequireStepUp(Reason.Mutation)
  private val approve = Decision.RequireStepUp(Reason.UnknownTool)

  def spec = suite("MCP step-up classifier")(
    test("the default layer is disabled and a stub layer can supply a decision") {
      val classify = StepUpClassifier.classify(unknown)
      for
        disabled <- classify.provideLayer(StepUpClassifier.layer)
        stubbed  <- classify.provideLayer(StepUpClassifier.stubLayer(Decision.Deny(Reason.ModelDenied)))
      yield assertTrue(disabled == Decision.Allow(Reason.Disabled), stubbed == Decision.Deny(Reason.ModelDenied))
    },
    test("deterministic mode approves verified reads and requires step-up for unknown calls or mutations") {
      for
        status     <- StepUpClassifier.classify(Input(Status)).provideLayer(StepUpClassifier.deterministicLayer)
        opened     <- StepUpClassifier.deterministic.classify(Input(Open, readOnly = true))
        mutable    <- StepUpClassifier.deterministic.classify(Input(Open))
        verified   <- StepUpClassifier.deterministic.classify(Input(Call, readOnly = true))
        unverified <- StepUpClassifier.deterministic.classify(unknown)
        forced     <- StepUpClassifier.deterministic.classify(Input(RemoveWorktree, readOnly = true))
        listed     <- StepUpClassifier.deterministic.classify(Input(Models))
        saved      <- StepUpClassifier.deterministic.classify(Input(UpsertAlias))
        dropped    <- StepUpClassifier.deterministic.classify(Input(DeleteAlias))
        registered <- StepUpClassifier.deterministic.classify(Input(RegisterAlias))
      yield assertTrue(
        status == safe,
        opened == safe,
        mutable == mutate,
        verified == safe,
        unverified == approve,
        forced == mutate,
        listed == safe,
        saved == Decision.Allow(Reason.AppCatalog),
        dropped == Decision.Allow(Reason.AppCatalog),
        registered == Decision.Allow(Reason.AgentCatalog),
      )
    },
    test("resolved actions skip the model and ambiguity sends only bounded structured metadata") {
      for
        seen <- Ref.make(List.empty[String])
        classifier = StepUpClassifier.withModel((_, input) => seen.update(input :: _).as("deny"), 1.second)
        read    <- classifier.classify(Input(Call, readOnly = true))
        write   <- classifier.classify(Input(GhPush))
        before  <- seen.get
        unknown <- classifier.classify(Input(Call, permissions = Set(Permission.Network, Permission.ReadWorkspace)))
        after   <- seen.get
        expected = Json.Obj(
          "action"      -> Json.Str("call"),
          "readOnly"    -> Json.Bool(false),
          "permissions" -> Json.Arr(Json.Str("ReadWorkspace"), Json.Str("Network")),
        )
      yield assertTrue(
        read == safe,
        write == mutate,
        before.isEmpty,
        unknown == Decision.Deny(Reason.ModelDenied),
        after.map(_.fromJson[Json]) == List(Right(expected)),
      )
    },
    test("a deterministic deny stops evaluation before a fallback can allow") {
      val classifier = StepUpClassifier
        .rulesFirst(_ => Some(Decision.Deny(Reason.ModelDenied)), _ => ZIO.dieMessage("fallback should not run"))
      classifier.classify(unknown).map(result => assertTrue(result == Decision.Deny(Reason.ModelDenied)))
    },
    test("model tokens produce advisory decisions and unexpected output requires approval") {
      for
        allow <- StepUpClassifier.withModel((_, _) => ZIO.succeed("allow"), 1.second).classify(unknown)
        raise <- StepUpClassifier.withModel((_, _) => ZIO.succeed("require_step_up\n"), 1.second).classify(unknown)
        junk  <- ZIO.foreach(List("", "ALLOW", "deny allow", "```deny```", "{\"decision\":\"deny\"}")) { raw =>
          StepUpClassifier.withModel((_, _) => ZIO.succeed(raw), 1.second).classify(unknown)
        }
      yield assertTrue(
        allow == Decision.Allow(Reason.ModelAllowed),
        raise == Decision.RequireStepUp(Reason.ModelStepUp),
        junk.forall(_ == Decision.RequireStepUp(Reason.ModelInvalid)),
      )
    },
    test("typed failures, effect defects, and synchronous defects each require approval") {
      val failure = new IllegalStateException("sensitive diagnostic")
      for
        typed   <- StepUpClassifier.withModel((_, _) => ZIO.fail(ModelError.Unavailable), 1.second).classify(unknown)
        invalid <- StepUpClassifier
          .withModel((_, _) => ZIO.fail(ModelError.InvalidResponse), 1.second)
          .classify(unknown)
        defect <- StepUpClassifier.withModel((_, _) => ZIO.die(failure), 1.second).classify(unknown)
        thrown <- StepUpClassifier.withModel((_, _) => throw failure, 1.second).classify(unknown)
      yield assertTrue(
        typed == Decision.RequireStepUp(Reason.ModelUnavailable),
        invalid == Decision.RequireStepUp(Reason.ModelInvalid),
        defect == Decision.RequireStepUp(Reason.ClassifierDefect),
        thrown == Decision.RequireStepUp(Reason.ClassifierDefect),
      )
    },
    test("a stalled model requires approval at the deadline even if cancellation is delayed") {
      for
        entered <- Promise.make[Nothing, Unit]
        release <- Promise.make[Nothing, Unit]
        model = StepUpClassifier.withModel(
          (_, _) => (entered.succeed(()) *> release.await).uninterruptible.as("allow"),
          1.second,
        )
        fiber  <- model.classify(unknown).fork
        _      <- entered.await
        _      <- TestClock.adjust(1.second)
        denied <- fiber.join.ensuring(release.succeed(()))
      yield assertTrue(denied == Decision.RequireStepUp(Reason.ModelTimeout))
    },
    test("an unbounded timeout fails closed without invoking the model") {
      StepUpClassifier
        .withModel((_, _) => ZIO.dieMessage("model should not run"), Duration.Infinity)
        .classify(unknown)
        .map(result => assertTrue(result == Decision.RequireStepUp(Reason.ModelTimeout)))
    },
  )
end StepUpClassifierSpec
