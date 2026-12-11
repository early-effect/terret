package terret.mcp

import heddle.mcp.Mcp
import heddle.mcp.approval.StepUp
import heddle.mcp.events.{Events, WebhookTransport}
import heddle.mcp.protocol.{ClientRequest, Message, RequestId, ToolName}
import heddle.oauth.passkey.PasskeyStore
import terret.Terret
import terret.config.TerretConfig
import terret.find.{CallError, Calls, FindResult, ServerName, ToolId, Access, Grant}
import terret.github.{Gh, GhAccess, GhError, GhGrant, GhOp, PushResult}
import terret.harness.{ContinuationRef, HarnessKey, SavedContinuation}
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.milestone.Milestones
import terret.permission.{Ceiling, Permission, PermissionPolicy, SessionTools}
import terret.session.{CheckpointReceipt, SessionClosure, SessionId, SessionIndex, SessionIndexError, SessionRow}
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.durationInt
import zio.{Chunk, IO, Ref, UIO, ZIO, ZLayer}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

object StepUpSpec extends ZIOSpecDefault:
  private type Env = Milestones & Events.Env & StepUp.Env

  def spec = suite("passkey step-up")(
    test("mutating tools need no assertion when step-up is disabled with a registered passkey") {
      withStore(StepUpSupport.registered, mcpStepUp = false) { (_, mcp) =>
        for
          args   <- ZIO.fromEither(obj(openAll))
          opened <- StepUpSupport.send(mcp, ToolName("open"), args, 1, Json.Obj())
          listed <- mcp.handle(Message.stateless(RequestId.Num(2), ClientRequest.ListTools(None)).json)
          names = tools(listed)
        yield assertTrue(
          text(opened, "session").exists(_.nonEmpty),
          StepUpSupport.codeOf(opened).isEmpty,
          names.exists(tool => tool.name == "open" && !tool.stepUp),
        )
      }
    },
    test("opt-in requires a fresh assertion before a mutating tool runs") {
      withStore(StepUpSupport.registered, mcpStepUp = true) { (terret, mcp) =>
        val tool = ToolName("open")
        for
          args   <- ZIO.fromEither(obj(openAll))
          first  <- StepUpSupport.send(mcp, tool, args, 1, Json.Obj())
          before <- terret.list
          id     <- ZIO.fromOption(StepUpSupport.challengeOf(first)).orElseFail("no challenge")
          signed <- StepUpSupport.assertion(id)
          opened <- StepUpSupport.send(mcp, tool, args, 2, StepUpSupport.meta(id, signed))
          after  <- terret.list
        yield assertTrue(
          StepUpSupport.codeOf(first).contains(StepUp.ApprovalRequired),
          before.isEmpty,
          StepUpSupport.codeOf(opened).isEmpty,
          after.map(_.id.value) == Chunk.fromIterable(text(opened, "session")),
          after.length == 1,
        )
      }
    },
    test("the same assertion is a replay") {
      withStore(StepUpSupport.registered, mcpStepUp = true) { (_, mcp) =>
        for
          tool  <- ZIO.fromEither(ToolName.from("open")).mapError(_ => "open")
          args  <- ZIO.fromEither(obj(openAll))
          first <- StepUpSupport.send(mcp, tool, args, 1, Json.Obj())
          id    <- ZIO.fromOption(StepUpSupport.challengeOf(first)).orElseFail("no challenge")
          row   <- StepUpSupport.assertion(id)
          ok    <- StepUpSupport.send(mcp, tool, args, 2, StepUpSupport.meta(id, row))
          again <- StepUpSupport.send(mcp, tool, args, 3, StepUpSupport.meta(id, row))
        yield assertTrue(StepUpSupport.codeOf(ok).isEmpty, StepUpSupport.codeOf(again).contains(StepUp.Replay))
      }
    },
    test("a flipped signature does not move the counter") {
      withStore(StepUpSupport.registered, mcpStepUp = true) { (_, mcp) =>
        for
          tool     <- ZIO.fromEither(ToolName.from("open")).mapError(_ => "open")
          args     <- ZIO.fromEither(obj(openAll))
          first    <- StepUpSupport.send(mcp, tool, args, 1, Json.Obj())
          id       <- ZIO.fromOption(StepUpSupport.challengeOf(first)).orElseFail("no challenge")
          row      <- StepUpSupport.signed(id, 4L)
          forged   <- ZIO.fromOption(StepUpSupport.forged(row)).orElseFail("signature")
          bad      <- StepUpSupport.send(mcp, tool, args, 2, StepUpSupport.meta(id, forged))
          kept     <- ZIO.serviceWithZIO[PasskeyStore](_.get(StepUpSupport.id))
          fresh    <- StepUpSupport.send(mcp, tool, args, 3, Json.Obj())
          next     <- ZIO.fromOption(StepUpSupport.challengeOf(fresh)).orElseFail("no challenge")
          good     <- StepUpSupport.signed(next, 4L)
          ok       <- StepUpSupport.send(mcp, tool, args, 4, StepUpSupport.meta(next, good.assertion))
          advanced <- ZIO.serviceWithZIO[PasskeyStore](_.get(StepUpSupport.id))
        yield assertTrue(
          StepUpSupport.codeOf(bad).contains(StepUp.BadSignature),
          kept.map(_.signCount).contains(0L),
          StepUpSupport.codeOf(ok).isEmpty,
          advanced.map(_.signCount).contains(4L),
        )
      }
    },
    test("an empty store denies the assertion") {
      withStore(StepUpSupport.present, mcpStepUp = true) { (terret, mcp) =>
        for
          tool   <- ZIO.fromEither(ToolName.from("open")).mapError(_ => "open")
          args   <- ZIO.fromEither(obj(openAll))
          first  <- StepUpSupport.send(mcp, tool, args, 1, Json.Obj())
          id     <- ZIO.fromOption(StepUpSupport.challengeOf(first)).orElseFail("no challenge")
          row    <- StepUpSupport.assertion(id)
          denied <- StepUpSupport.send(mcp, tool, args, 2, StepUpSupport.meta(id, row))
          opened <- terret.list
        yield assertTrue(StepUpSupport.codeOf(denied).contains(StepUp.UnknownCredential), opened.isEmpty)
      }
    },
    test("opt-in denies an assertion from an enrolled passkey when no origins are configured") {
      val policy = StepUpSupport.policy.copy(origins = Set.empty)
      withStore(StepUpSupport.registeredWithPolicy(policy), mcpStepUp = true) { (terret, mcp) =>
        for
          denied <- StepUpSupport.exchange(mcp, "open", openAll, 1)
          opened <- terret.list
        yield assertTrue(StepUpSupport.codeOf(denied).contains(StepUp.Origin), opened.isEmpty)
      }
    },
    test("read-only tools do not ask for an assertion") {
      withStore(StepUpSupport.registered, mcpStepUp = true) { (_, mcp) =>
        for
          opened   <- StepUpSupport.exchange(mcp, "open", openAll, 1)
          session  <- ZIO.fromOption(text(opened, "session")).orElseFail("no session")
          status   <- StepUpSupport.exchange(mcp, "status", SessionJob(session), 3)
          exported <- StepUpSupport.exchange(mcp, "export", SessionJob(session), 5)
          listed   <- mcp.handle(Message.stateless(RequestId.Num(7), ClientRequest.ListTools(None)).json)
          names = tools(listed)
        yield assertTrue(
          StepUpSupport.codeOf(status).isEmpty,
          StepUpSupport.codeOf(exported).isEmpty,
          StepUpSupport.challengeOf(status).isEmpty,
          names.exists(tool => tool.name == "open" && tool.stepUp),
          names.exists(tool => tool.name == "status" && !tool.stepUp),
          names.exists(tool => tool.name == "export" && !tool.stepUp),
        )
      }
    },
    test("find and exact granted read pairs auto-allow only at the approved tool root") {
      withFile { path =>
        val root = Path.of(path).toAbsolutePath.getParent
        for
          workspace  <- ZIO.fromEither(Workspace.from(root.toString))
          calls      <- Ref.make(Chunk.empty[(ServerName, ToolId, String)])
          definition <- Ref.make("original")
          policy     <- scopedPolicy(root, Some(root))
          result     <- withStore(
            StepUpSupport.registered,
            mcpStepUp = true,
            tools = surface(Some(workspace), definition, calls),
            authorization = Some(policy),
          ) { (_, mcp) =>
            for
              found    <- invoke(mcp, ToolName("find"), FindJob("issues", 1), 1)
              read     <- invoke(mcp, ToolName("call"), CallJob(Some("issues"), "read", "{}"), 2)
              other    <- invoke(mcp, ToolName("call"), CallJob(Some("other"), "read", "{}"), 3)
              denied   <- invoke(mcp, ToolName("call"), CallJob(Some("unknown"), "read", "{}"), 4)
              observed <- calls.get
            yield assertTrue(
              found.get("isError").forall(_ == Json.Bool(false)),
              text(read, "text").contains("original"),
              StepUpSupport.codeOf(other).contains(StepUp.ApprovalRequired),
              denied.get("isError").contains(Json.Bool(true)),
              StepUpSupport.challengeOf(denied).isEmpty,
              observed == Chunk((ServerName("issues"), ToolId("read"), "original")),
            )
          }
          outside <- withStore(
            StepUpSupport.registered,
            mcpStepUp = true,
            tools = surface(None, definition, calls),
            authorization = Some(policy),
          ) { (_, mcp) =>
            for
              find <- invoke(mcp, ToolName("find"), FindJob("issues", 1), 1)
              call <- invoke(mcp, ToolName("call"), CallJob(Some("issues"), "read", "{}"), 2)
            yield assertTrue(
              StepUpSupport.codeOf(find).contains(StepUp.ApprovalRequired),
              StepUpSupport.codeOf(call).contains(StepUp.ApprovalRequired),
            )
          }
        yield result && outside
      }
    },
    test("inline approval is bound to the resolved delegated server definition") {
      for
        calls      <- Ref.make(Chunk.empty[(ServerName, ToolId, String)])
        definition <- Ref.make("original")
        result     <- withStore(StepUpSupport.registered, mcpStepUp = true, tools = surface(None, definition, calls)) {
          (_, mcp) =>
            val job  = CallJob(Some("issues"), "read", "{}")
            val tool = ToolName("call")
            for
              args     <- ZIO.fromEither(obj(job))
              first    <- StepUpSupport.send(mcp, tool, args, 1, Json.Obj())
              id       <- ZIO.fromOption(StepUpSupport.challengeOf(first)).orElseFail("no challenge")
              proof    <- StepUpSupport.assertion(id)
              _        <- definition.set("replacement")
              refused  <- StepUpSupport.send(mcp, tool, args, 2, StepUpSupport.meta(id, proof))
              observed <- calls.get
              accepted <- StepUpSupport.exchange(mcp, "call", job, 3)
            yield assertTrue(
              StepUpSupport.codeOf(refused).contains(StepUp.Mismatch),
              observed.isEmpty,
              text(accepted, "text").contains("replacement"),
            )
        }
      yield result
    },
    test("ReadWorkspace-only open and GitHub reads use approved workspaces while GitHub mutations step up") {
      withFile { path =>
        val root = Path.of(path).toAbsolutePath.getParent
        for
          workspace <- ZIO.fromEither(Workspace.from(root.toString))
          policy    <- scopedPolicy(root, None)
          seen      <- Ref.make(Chunk.empty[Workspace])
          gh = new Gh:
            def perform(op: GhOp, workspace: Workspace, access: GhAccess): IO[GhError, String] =
              seen.update(_ :+ workspace).as("[]")
            def push(workspace: Workspace, access: GhAccess): IO[GhError, PushResult] =
              ZIO.dieMessage("push ran before approval")
          result <- withStore(
            StepUpSupport.registered,
            mcpStepUp = true,
            config = TerretConfig(PermissionPolicy.Inherit, Some(workspace)),
            authorization = Some(policy),
            gh = gh,
            access = GhAccess(Set(GhGrant.Read, GhGrant.Write)),
          ) { (_, mcp) =>
            val read = OpenJob(root.toString, Chunk(Permission.ReadWorkspace))
            for
              opened   <- invoke(mcp, ToolName("open"), read, 1)
              session  <- ZIO.fromOption(text(opened, "session")).orElseFail("read open did not run")
              write    <- invoke(mcp, ToolName("open"), read.copy(allow = read.allow :+ Permission.WriteWorkspace), 2)
              viewed   <- invoke(mcp, ToolName("gh_pr_view"), GhPrViewJob(session, 1), 3)
              pushed   <- invoke(mcp, ToolName("gh_push"), GhPushJob(session), 4)
              observed <- seen.get
            yield assertTrue(
              StepUpSupport.codeOf(write).contains(StepUp.ApprovalRequired),
              text(viewed, "text").contains("[]"),
              StepUpSupport.codeOf(pushed).contains(StepUp.ApprovalRequired),
              observed == Chunk(workspace),
            )
          }
        yield result
      }
    },
    test("a session grant allows run within its window and resume still requires fresh approval") {
      withFile { path =>
        for
          policy <- scopedPolicy(Path.of(path).toAbsolutePath.getParent, None, 10.seconds)
          result <- withStore(StepUpSupport.registered, mcpStepUp = true, authorization = Some(policy)) { (_, mcp) =>
            for
              opened  <- StepUpSupport.exchange(mcp, "open", openAll, 1)
              session <- ZIO.fromOption(text(opened, "session")).orElseFail("approved open did not run")
              run     <- invoke(mcp, ToolName("run"), RunJob(session, "hello"), 3)
              resume  <- invoke(mcp, ToolName("resume"), SessionJob(session), 4)
              _       <- TestClock.adjust(10.seconds)
              expired <- invoke(mcp, ToolName("run"), RunJob(session, "again"), 5)
            yield assertTrue(
              text(run, "session").contains(session),
              StepUpSupport.codeOf(resume).contains(StepUp.ApprovalRequired),
              StepUpSupport.codeOf(expired).contains(StepUp.ApprovalRequired),
            )
          }
        yield result
      }
    },
    test("resume challenges before attaching a persisted session") {
      for
        id        <- ZIO.fromEither(SessionId.from("persisted"))
        workspace <- ZIO.fromEither(Workspace.from("/work"))
        ref       <- ZIO.fromEither(ContinuationRef.from(HarnessKey("memory"), 1, id.value))
        row = SessionRow(id, workspace, Ceiling.closed, None, SessionTools.Unset, SavedContinuation.Saved(ref))
        rows   <- Ref.make(row)
        result <- withStore(StepUpSupport.registered, mcpStepUp = true, index = persisted(rows)) { (terret, mcp) =>
          val job = SessionJob(id.value)
          for
            status     <- invoke(mcp, ToolName("status"), job, 1)
            exported   <- invoke(mcp, ToolName("export"), ExportJob(id.value), 2)
            challenged <- invoke(mcp, ToolName("resume"), job, 3)
            before     <- terret.list
            resumed    <- StepUpSupport.exchange(mcp, "resume", job, 4)
            after      <- terret.list
          yield assertTrue(
            text(status, "session").contains(id.value),
            text(exported, "session").contains(id.value),
            StepUpSupport.codeOf(challenged).contains(StepUp.ApprovalRequired),
            before.isEmpty,
            text(resumed, "session").contains(id.value),
            after.map(_.id) == Chunk(id),
          )
        }
      yield result
    },
    test("open with resume binds approval to the saved workspace and effective permissions before attaching") {
      for
        id          <- ZIO.fromEither(SessionId.from("saved"))
        workspace   <- ZIO.fromEither(Workspace.from("/saved"))
        replacement <- ZIO.fromEither(Workspace.from("/replacement"))
        ref         <- ZIO.fromEither(ContinuationRef.from(HarnessKey("memory"), 1, id.value))
        grants = Ceiling(Set(Permission.ReadWorkspace, Permission.WriteWorkspace))
        row    = SessionRow(id, workspace, Ceiling.closed, None, SessionTools.Unset, SavedContinuation.Saved(ref))
        rows   <- Ref.make(row)
        result <- withStore(
          StepUpSupport.registered,
          mcpStepUp = true,
          config = TerretConfig(PermissionPolicy.Inherit, None),
          index = persisted(rows),
        ) { (terret, mcp) =>
          val input = OpenJob("/caller", Chunk(Permission.ReadWorkspace), resume = Some(id.value))
          val tool  = ToolName("open")
          for
            args      <- ZIO.fromEither(obj(input))
            first     <- StepUpSupport.send(mcp, tool, args, 1, Json.Obj())
            challenge <- ZIO.fromOption(StepUpSupport.challengeOf(first)).orElseFail("resume approval missing")
            proof     <- StepUpSupport.assertion(challenge)
            _         <- rows.set(row.copy(workspace = replacement, allow = grants))
            rejected  <- StepUpSupport.send(mcp, tool, args, 2, StepUpSupport.meta(challenge, proof))
            before    <- terret.list
            accepted  <- StepUpSupport.exchange(mcp, "open", input, 3)
            after     <- terret.list
          yield assertTrue(
            StepUpSupport.codeOf(rejected).contains(StepUp.Mismatch),
            before.isEmpty,
            text(accepted, "session").contains(id.value),
            text(accepted, "workspace").contains(replacement.path.toString),
            after.map(session => (session.id, session.workspace, session.effective)) == Chunk((id, replacement, grants)),
          )
        }
      yield result
    },
    test("watch approval shows the saved workspace and grants for open with resume") {
      ZIO.scoped {
        for
          id        <- ZIO.fromEither(SessionId.from("saved-watch"))
          workspace <- ZIO.fromEither(Workspace.from("/saved"))
          ref       <- ZIO.fromEither(ContinuationRef.from(HarnessKey("memory"), 1, id.value))
          grants = Ceiling(Set(Permission.WriteWorkspace))
          rows   <- Ref.make(SessionRow(id, workspace, grants, None, SessionTools.Unset, SavedContinuation.Saved(ref)))
          queue  <- McpApprovalQueue.make(McpApprovalQueue.Lifetime.default, watchUrl)
          result <- withStore(
            StepUpSupport.registered,
            mcpStepUp = true,
            approvals = Some(queue),
            config = TerretConfig(PermissionPolicy.Inherit, None),
            index = persisted(rows),
          ) { (terret, mcp) =>
            val input = OpenJob("/caller", Chunk(Permission.ReadWorkspace), resume = Some(id.value))
            for
              waiting  <- invoke(mcp, ToolName("open"), input, 1).forkScoped
              row      <- pending(queue)
              before   <- terret.list
              proof    <- assertion(row.id)
              _        <- queue.approve(row.id, proof)
              accepted <- waiting.join
            yield assertTrue(
              row.target == "workspace: /saved · session: saved-watch",
              row.arguments == "allow: WriteWorkspace",
              before.isEmpty,
              text(accepted, "workspace").contains(workspace.path.toString),
            )
          }
        yield result
      }
    },
    test("an invalid model reply queues Touch ID before a delegated tool can run") {
      ZIO.scoped {
        for
          definition <- Ref.make("original")
          calls      <- Ref.make(Chunk.empty[(ServerName, ToolId, String)])
          queue      <- McpApprovalQueue.make(McpApprovalQueue.Lifetime.default, watchUrl)
          classifier = StepUpClassifier.withModel((_, _) => ZIO.succeed("unexpected"), 1.second)
          policy <- ZIO
            .service[McpStepUpAuthorization]
            .provide(
              ZLayer.succeed(classifier) >>> McpStepUpAuthorization.layer(
                McpStepUpPolicy(enabled = true),
                ApprovedReadRoots.empty,
                1.second,
              )
            )
          result <- withStore(
            StepUpSupport.registered,
            mcpStepUp = true,
            approvals = Some(queue),
            tools = surface(None, definition, calls),
            authorization = Some(policy),
          ) { (_, mcp) =>
            for
              waiting <- invoke(mcp, ToolName("call"), CallJob(Some("issues"), "write", "{}"), 1).forkScoped
              row     <- pending(queue)
              before  <- calls.get
              proof   <- assertion(row.id)
              _       <- queue.approve(row.id, proof)
              ran     <- waiting.join
              after   <- calls.get
            yield assertTrue(
              row.tool == "call",
              before.isEmpty,
              text(ran, "text").contains("original"),
              after.size == 1,
            )
          }
        yield result
      }
    },
    test("a watch assertion releases only its original call even when another call has identical arguments") {
      ZIO.scoped {
        for
          queue  <- McpApprovalQueue.make(McpApprovalQueue.Lifetime.default, watchUrl)
          result <- withStore(StepUpSupport.registered, mcpStepUp = true, approvals = Some(queue)) { (terret, mcp) =>
            for
              args   <- ZIO.fromEither(obj(openAll))
              first  <- StepUpSupport.send(mcp, ToolName("open"), args, 1, Json.Obj()).forkScoped
              one    <- pending(queue)
              second <- StepUpSupport.send(mcp, ToolName("open"), args, 2, Json.Obj()).forkScoped
              two    <- queue.changes.filter(_.size == 2).runHead.someOrFail("second approval missing")
              other  <- ZIO.fromOption(two.find(_.id != one.id)).orElseFail("second approval missing")
              before <- terret.list
              proof  <- assertion(one.id)
              wrong  <- queue.approve(other.id, proof).either
              _      <- queue.approve(one.id, proof)
              opened <- first.join
              replay <- queue.approve(one.id, proof).either
              _      <- queue.deny(other.id)
              denied <- second.join
              after  <- terret.list
              empty  <- queue.snapshot
            yield assertTrue(
              one.tool == "open",
              one.target.contains("/work"),
              one.createdAt.isBefore(one.expiresAt),
              before.isEmpty,
              wrong.isLeft,
              replay == Left(McpApprovalQueue.DecisionError.Gone),
              after.map(_.id.value) == Chunk.fromIterable(text(opened, "session")),
              after.size == 1,
              StepUpSupport.codeOf(denied).contains("approval_denied"),
              empty.isEmpty,
            )
          }
        yield result
      }
    },
    test("timeout and interruption remove queued calls and leave no approval to reuse") {
      ZIO.scoped {
        for
          queue  <- McpApprovalQueue.make(McpApprovalQueue.Lifetime.default, watchUrl)
          result <- withStore(StepUpSupport.registered, mcpStepUp = true, approvals = Some(queue)) { (terret, mcp) =>
            for
              args     <- ZIO.fromEither(obj(openAll))
              waiting  <- StepUpSupport.send(mcp, ToolName("open"), args, 1, Json.Obj()).forkScoped
              timed    <- pending(queue)
              _        <- TestClock.adjust(120.seconds)
              expired  <- waiting.join
              late     <- queue.deny(timed.id).either
              waiting2 <- StepUpSupport.send(mcp, ToolName("open"), args, 2, Json.Obj()).forkScoped
              stopped  <- pending(queue)
              _        <- waiting2.interrupt
              gone     <- queue.deny(stopped.id).either
              rows     <- queue.snapshot
              opened   <- terret.list
            yield assertTrue(
              StepUpSupport.codeOf(expired).contains("approval_timeout"),
              text(expired, "watchUrl").contains(watchUrl),
              late == Left(McpApprovalQueue.DecisionError.Gone),
              gone == Left(McpApprovalQueue.DecisionError.Gone),
              rows.isEmpty,
              opened.isEmpty,
            )
          }
        yield result
      }
    },
    test("the watch queue keeps explicit inline and read-only MCP calls out of the queue") {
      for
        queue  <- McpApprovalQueue.make(McpApprovalQueue.Lifetime.default, watchUrl)
        result <- withStore(StepUpSupport.registered, mcpStepUp = true, approvals = Some(queue)) { (_, mcp) =>
          for
            args  <- ZIO.fromEither(obj(openAll))
            start <- StepUpSupport.send(
              mcp,
              ToolName("open"),
              args,
              1,
              Json.Obj("terret/stepUpMode" -> Json.Str("inline")),
            )
            id     <- ZIO.fromOption(StepUpSupport.challengeOf(start)).orElseFail("inline challenge missing")
            proof  <- assertion(id)
            opened <- StepUpSupport.send(mcp, ToolName("open"), args, 2, StepUpSupport.meta(id, proof))
            target <- ZIO.fromOption(text(opened, "session")).orElseFail("inline open failed")
            status <- StepUpSupport.exchange(mcp, "status", SessionJob(target), 3)
            rows   <- queue.snapshot
          yield assertTrue(StepUpSupport.codeOf(status).isEmpty, rows.isEmpty)
        }
      yield result
    },
    test("a file store reloads the key and the counter") {
      withFile { path =>
        for
          _ <- StepUpSupport.register.provide(PasskeyStore.file(path).mapError(StepUpSupport.Fault.Store(_)))
          _ <- withStore(StepUpSupport.file(path), mcpStepUp = true) { (_, mcp) =>
            for
              tool  <- ZIO.fromEither(ToolName.from("open")).mapError(_ => "open")
              args  <- ZIO.fromEither(obj(openAll))
              first <- StepUpSupport.send(mcp, tool, args, 1, Json.Obj())
              id    <- ZIO.fromOption(StepUpSupport.challengeOf(first)).orElseFail("no challenge")
              row   <- StepUpSupport.signed(id, 3L)
              _     <- StepUpSupport.send(mcp, tool, args, 2, StepUpSupport.meta(id, row.assertion))
            yield ()
          }
          got <- ZIO
            .serviceWithZIO[PasskeyStore](_.get(StepUpSupport.id))
            .provide(PasskeyStore.file(path))
        yield assertTrue(got.map(_.signCount).contains(3L), got.exists(_.coseKey.nonEmpty))
      }
    },
  ) @@ TestAspect.timeout(60.seconds)

  private def persisted(rows: Ref[SessionRow]): SessionIndex = new SessionIndex:
    def publish(row: SessionRow)(onCommit: CheckpointReceipt => UIO[Unit]): IO[SessionIndexError, Unit] =
      (rows.set(row) *> onCommit(CheckpointReceipt.Durable)).uninterruptible

    def checkpoint(id: SessionId, ref: ContinuationRef): IO[SessionIndexError, CheckpointReceipt] =
      ZIO.fail(SessionIndexError.Unwritable)

    def get(id: SessionId): IO[SessionIndexError, Option[SessionRow]] =
      rows.get.map(row => Option.when(row.session == id)(row))

    def end(id: SessionId, closure: SessionClosure): IO[SessionIndexError, Unit]      = ZIO.unit
    def drop(id: SessionId): IO[SessionIndexError, Unit]                              = ZIO.unit
    def forget(workspace: Workspace): IO[SessionIndexError, Chunk[SavedContinuation]] =
      ZIO.succeed(Chunk.empty)

  private val openAll = OpenJob("/work", Chunk(Permission.ReadWorkspace))

  private val watchUrl = "https://watch.example/watch"

  private def pending(queue: McpApprovalQueue): ZIO[Any, String, McpApprovalQueue.Pending] =
    queue.changes.flatMap(rows => zio.stream.ZStream.fromChunk(rows)).runHead.someOrFail("approval missing")

  private def assertion(id: String): ZIO[Any, StepUpSupport.Fault | String, Json.Obj] =
    StepUpSupport.assertion(id).flatMap {
      case proof: Json.Obj => ZIO.succeed(proof)
      case _               => ZIO.fail("assertion is not an object")
    }

  private def invoke[A: JsonEncoder](mcp: Mcp[Env], tool: ToolName, input: A, id: Long): ZIO[Env, String, Json.Obj] =
    ZIO.fromEither(obj(input)).flatMap(StepUpSupport.send(mcp, tool, _, id, Json.Obj()))

  private def scopedPolicy(root: Path, toolRoot: Option[Path], ttl: zio.Duration = zio.Duration.Zero) =
    val policy = McpStepUpPolicy(
      enabled = true,
      autoAllowReads = true,
      readOnlyCalls = Set(ReadOnlyCall(ServerName("issues"), ToolId("read"))),
      sessionGrantTtl = ttl,
    )
    ApprovedReadRoots.validate(Chunk(root), toolRoot, Path.of("/Users/fixture")).flatMap { roots =>
      ZIO
        .service[McpStepUpAuthorization]
        .provide(
          StepUpClassifier.layer >>>
            McpStepUpAuthorization.layer(policy, roots, 1.second)
        )
    }

  private def surface(
      at: Option[Workspace],
      definition: Ref[String],
      calls: Ref[Chunk[(ServerName, ToolId, String)]],
  ): ToolSurface = new ToolSurface:
    val root            = at
    private val servers = Set(ServerName("issues"), ServerName("other"))
    private val grant   = Access(Chunk.fromIterable(servers.map(Grant(_, None))), servers)

    def find(query: String, k: Int) = ZIO.succeed(FindResult.empty)

    override def prepareFind(query: String, k: Int) =
      ZIO.succeed(ToolSurface.PreparedFind(root, find(query, k), readOnly = true))

    def prepareCall(server: Option[String], tool: String, arguments: String): IO[CallError, ToolSurface.PreparedCall] =
      ZIO.fromEither(Calls.decide(server, tool, grant)).flatMap { (name, id) =>
        definition.get.map { target =>
          ToolSurface.PreparedCall(
            root,
            name,
            id,
            Some(target),
            calls.update(_ :+ (name, id, target)).as(target),
            pinnedDefinition = true,
          )
        }
      }

  private final case class Listed(name: String, stepUp: Boolean)

  private def withStore[E, E1, A](
      layer: ZLayer[Any, E, StepUp.Env & PasskeyStore],
      mcpStepUp: Boolean,
      approvals: Option[McpApprovalQueue] = None,
      config: TerretConfig = TerretConfig.closed,
      tools: ToolSurface = ToolSurface.closed,
      gh: Gh = Gh.closed,
      access: GhAccess = GhAccess.empty,
      authorization: Option[McpStepUpAuthorization] = None,
      index: SessionIndex = SessionIndex.empty,
  )(
      use: (Terret, Mcp[Env]) => ZIO[Env & PasskeyStore & zio.Scope, E1, A]
  ): ZIO[Any, zio.Config.Error | TerretMcpError | E | E1, A] =
    ZIO.scoped {
      for
        memory <- InMemory.make(Script.echo)
        terret <- Terret.make(memory, config, Hooks.identity, index = index)
        served <- ZIO.fromEither(
          TerretMcp.served(
            terret,
            "test",
            tools = tools,
            gh = gh,
            access = access,
            mcpStepUp = mcpStepUp,
            approvals = approvals,
            authorization = authorization,
          )
        )
        mcp = served.mcp
        env    <- (mcp.eventsLayer ++ WebhookTransport.unavailable ++ Milestones.live ++ layer).build
        result <- use(terret, mcp).provideSomeEnvironment[zio.Scope](_ ++ env)
      yield result
    }

  private def obj[A: zio.json.JsonEncoder](value: A): Either[String, Json.Obj] =
    value.toJsonAST.flatMap {
      case found: Json.Obj => Right(found)
      case other           => Left(other.toJson)
    }

  private def text(body: Json.Obj, name: String): Option[String] =
    body.get("structuredContent") match
      case Some(content: Json.Obj) =>
        content.get(name) match
          case Some(Json.Str(value)) => Some(value)
          case _                     => None
      case _ => None

  private def tools(message: Option[Json]): Chunk[Listed] =
    message match
      case Some(obj: Json.Obj) =>
        Message.decode(obj).toOption match
          case Some(Message.Result(_, body)) =>
            body.get("tools") match
              case Some(Json.Arr(rows)) =>
                rows.flatMap {
                  case row: Json.Obj =>
                    row.get("name") match
                      case Some(Json.Str(name)) =>
                        val mark = row.get("_meta") match
                          case Some(meta: Json.Obj) =>
                            meta.get(StepUp.ApprovalKey).contains(Json.Str(StepUp.Mark))
                          case _ => false
                        Chunk(Listed(name, mark))
                      case _ => Chunk.empty
                  case _ => Chunk.empty
                }
              case _ => Chunk.empty
          case _ => Chunk.empty
      case _ => Chunk.empty

  private enum FileFault:
    case TemporaryDirectory(cause: Throwable)

  private def withFile[E, A](use: String => ZIO[Any, E, A]): ZIO[Any, FileFault | E, A] =
    ZIO.scoped {
      ZIO
        .acquireRelease(
          ZIO
            .attemptBlocking {
              val root = Path.of("target")
              Files.createDirectories(root)
              Files.createTempDirectory(root, "terret-passkeys")
            }
            .mapError(FileFault.TemporaryDirectory(_))
        )(deleteTree)
        .flatMap(dir => use(dir.resolve("passkeys.json").toString))
    }

  private def deleteTree(path: Path): zio.UIO[Unit] =
    ZIO.attemptBlocking {
      if Files.exists(path) then
        val walk = Files.walk(path)
        try
          walk.iterator.asScala.toList.sortBy(_.getNameCount).reverse.foreach(file => Files.deleteIfExists(file))
        finally walk.close()
    }.ignore
end StepUpSpec
