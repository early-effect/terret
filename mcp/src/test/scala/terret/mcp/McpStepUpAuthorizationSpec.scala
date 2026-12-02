package terret.mcp

import terret.find.{ServerName, ToolId}
import terret.permission.Permission
import terret.proc.WritableTmp
import terret.session.SessionId
import zio.{Chunk, Clock, Promise, ZIO, ZLayer, durationInt}
import zio.test.*

import java.nio.file.Files

object McpStepUpAuthorizationSpec extends ZIOSpecDefault:
  import McpStepUpAction.*
  import McpStepUpAuthorization.Decision.*

  private val version = ReadOnlyCall(ServerName.from("histos").toOption.get, ToolId.from("version").toOption.get)
  private val first   = SessionId.from("first").toOption.get
  private val second  = SessionId.from("second").toOption.get
  private val policy  = McpStepUpPolicy(enabled = true, autoAllowReads = true, readOnlyCalls = Set(version))

  def spec = suite("MCP step-up authorization")(
    test("disabled policy ignores scopes, TTL, and classifiers") {
      for
        service   <- ZIO.service[McpStepUpAuthorization]
        decisions <- ZIO.foreach(McpStepUpAction.values.toList)(action => service.decide(StepUpRequest(action)))
      yield assertTrue(decisions.forall(_ == Allow))
    }.provide(
      StepUpClassifier.stubLayer(StepUpClassifier.Decision.Deny(StepUpClassifier.Reason.ModelDenied)),
      McpStepUpAuthorization.layer(McpStepUpPolicy(), ApprovedReadRoots.empty, 1.second),
    ),
    test("scoped auto-allow respects separate workspace and tool roots and exact pairs") {
      scratch { tmp =>
        for
          workspace <- ZIO.attemptBlocking(Files.createDirectory(tmp.resolve("workspace"))).orDie
          child     <- ZIO.attemptBlocking(Files.createDirectory(workspace.resolve("child"))).orDie
          tools     <- ZIO.attemptBlocking(Files.createDirectory(tmp.resolve("tools"))).orDie
          escape    <- ZIO.attemptBlocking(Files.createSymbolicLink(workspace.resolve("escape"), tools)).orDie
          roots     <- ApprovedReadRoots.validate(Chunk(workspace), Some(tools), tmp)
          service   <- authorizer(policy, roots)
          results   <- ZIO.foreach(
            List(
              StepUpRequest(Open, Some(child), readOnly = true, permissions = Set(Permission.ReadWorkspace)),
              StepUpRequest(Open, Some(escape), readOnly = true),
              StepUpRequest(Open, Some(child), readOnly = true, permissions = Set(Permission.RunCommands)),
              StepUpRequest(GhPrList, Some(child), readOnly = true),
              StepUpRequest(GhPrList, Some(tools), readOnly = true),
              StepUpRequest(Find, Some(tools), readOnly = true),
              StepUpRequest(Find, Some(child), readOnly = true),
              StepUpRequest(Call, Some(tools), readOnly = true, call = Some(version), definition = Some("prepared")),
              StepUpRequest(Call, Some(tools), readOnly = true, definition = Some("prepared")),
              StepUpRequest(Call, Some(workspace), readOnly = true, call = Some(version), definition = Some("prepared")),
            )
          )(service.decide)
        yield assertTrue(
          results == List(
            Allow,
            RequireStepUp,
            RequireStepUp,
            Allow,
            RequireStepUp,
            Allow,
            RequireStepUp,
            Allow,
            RequireStepUp,
            RequireStepUp,
          )
        )
      }
    },
    test("a grant stays session-local, expires at its original deadline, and cannot approve escalations") {
      for
        service <- authorizer(policy.copy(sessionGrantTtl = 30.seconds), ApprovedReadRoots.empty)
        now     <- Clock.nanoTime
        _       <- service.grant(first, now)
        earlier <- service.decide(StepUpRequest(Run, session = Some(first)))
        other   <- service.decide(StepUpRequest(Run, session = Some(second)))
        resume  <- service.decide(StepUpRequest(Resume, session = Some(first)))
        push    <- service.decide(StepUpRequest(GhPush, session = Some(first)))
        _       <- TestClock.adjust(29.seconds)
        before  <- service.decide(StepUpRequest(Run, session = Some(first)))
        _       <- TestClock.adjust(1.second)
        expired <- service.decide(StepUpRequest(Run, session = Some(first)))
      yield assertTrue(
        earlier == Allow,
        other == RequireStepUp,
        resume == RequireStepUp,
        push == RequireStepUp,
        before == Allow,
        expired == RequireStepUp,
      )
    },
    test("classifier Allow cannot outrank scope, mutation, or explicit fresh approval rules") {
      scratch { tmp =>
        for
          project <- ZIO.attemptBlocking(Files.createDirectory(tmp.resolve("project"))).orDie
          roots   <- ApprovedReadRoots.validate(Chunk(project), Some(project), tmp)
          service <- authorizer(
            policy.copy(alwaysRequire = Set(GhPrList)),
            roots,
            StepUpClassifier.stub(StepUpClassifier.Decision.Allow(StepUpClassifier.Reason.ReadOnly)),
          )
          results <- ZIO.foreach(
            List(
              StepUpRequest(GhPrList, Some(project), readOnly = true),
              StepUpRequest(Open, Some(project), readOnly = true, permissions = Set(Permission.WriteWorkspace)),
              StepUpRequest(GhPrMerge, Some(project), readOnly = true),
              StepUpRequest(GhPrView, Some(tmp), readOnly = true),
              StepUpRequest(Call, Some(project), readOnly = true, definition = Some("prepared")),
              StepUpRequest(Call, Some(tmp), readOnly = true, call = Some(version), definition = Some("prepared")),
            )
          )(service.decide)
        yield assertTrue(results.forall(_ == RequireStepUp))
      }
    },
    test("classifier timeout and defects require fresh verification even on an otherwise eligible read") {
      scratch { tmp =>
        for
          project <- ZIO.attemptBlocking(Files.createDirectory(tmp.resolve("project"))).orDie
          roots   <- ApprovedReadRoots.validate(Chunk(project), None, tmp)
          request = StepUpRequest(GhPrView, Some(project), readOnly = true)
          broken  <- authorizer(policy, roots, _ => ZIO.dieMessage("broken classifier"))
          defect  <- broken.decide(request)
          entered <- Promise.make[Nothing, Unit]
          hanging <- authorizer(policy, roots, _ => entered.succeed(()) *> ZIO.never)
          fiber   <- hanging.decide(request).fork
          _       <- entered.await *> TestClock.adjust(1.second)
          timeout <- fiber.join
        yield assertTrue(defect == RequireStepUp, timeout == RequireStepUp)
      }
    },
  )

  private def authorizer(
      policy: McpStepUpPolicy,
      roots: ApprovedReadRoots,
      classifier: StepUpClassifier = StepUpClassifier.disabled,
  ) = ZIO
    .service[McpStepUpAuthorization]
    .provide(ZLayer.succeed(classifier), McpStepUpAuthorization.layer(policy, roots, 1.second))

  private def scratch[R, E, A](use: java.nio.file.Path => ZIO[R, E, A]): ZIO[R, E, A] =
    ZIO.scoped {
      ZIO
        .acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory(WritableTmp.directory(), "step-up")).orDie) {
          path =>
            ZIO.attemptBlocking {
              import scala.jdk.CollectionConverters.*
              val paths = Files.walk(path)
              try paths.iterator().asScala.toList.reverse.foreach(Files.deleteIfExists)
              finally paths.close()
            }.ignore
        }
        .flatMap(use)
    }
end McpStepUpAuthorizationSpec
