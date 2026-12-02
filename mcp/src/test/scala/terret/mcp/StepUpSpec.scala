package terret.mcp

import heddle.mcp.Mcp
import heddle.mcp.approval.StepUp
import heddle.mcp.events.{Events, WebhookTransport}
import heddle.mcp.protocol.{ClientRequest, Message, RequestId, ToolName}
import heddle.oauth.passkey.PasskeyStore
import terret.Terret
import terret.config.TerretConfig
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.milestone.Milestones
import terret.permission.Permission
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.durationInt
import zio.{Chunk, ZIO, ZLayer}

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
          signed <- StepUpSupport.assertion(id).mapError(_.toString)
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
          row   <- StepUpSupport.assertion(id).mapError(_.toString)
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
          row      <- StepUpSupport.signed(id, 4L).mapError(_.toString)
          forged   <- ZIO.fromOption(StepUpSupport.forged(row)).orElseFail("signature")
          bad      <- StepUpSupport.send(mcp, tool, args, 2, StepUpSupport.meta(id, forged))
          kept     <- ZIO.serviceWithZIO[PasskeyStore](_.get(StepUpSupport.id))
          fresh    <- StepUpSupport.send(mcp, tool, args, 3, Json.Obj())
          next     <- ZIO.fromOption(StepUpSupport.challengeOf(fresh)).orElseFail("no challenge")
          good     <- StepUpSupport.signed(next, 4L).mapError(_.toString)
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
          row    <- StepUpSupport.assertion(id).mapError(_.toString)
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
          _ <- StepUpSupport.register
            .provide(PasskeyStore.file(path).mapError(StepUpSupport.Fault.Store(_)))
            .mapError(_.toString)
          _ <- withStore(StepUpSupport.file(path), mcpStepUp = true) { (_, mcp) =>
            for
              tool  <- ZIO.fromEither(ToolName.from("open")).mapError(_ => "open")
              args  <- ZIO.fromEither(obj(openAll))
              first <- StepUpSupport.send(mcp, tool, args, 1, Json.Obj())
              id    <- ZIO.fromOption(StepUpSupport.challengeOf(first)).orElseFail("no challenge")
              row   <- StepUpSupport.signed(id, 3L).mapError(_.toString)
              _     <- StepUpSupport.send(mcp, tool, args, 2, StepUpSupport.meta(id, row.assertion))
            yield ()
          }
          got <- ZIO
            .serviceWithZIO[PasskeyStore](_.get(StepUpSupport.id))
            .provide(PasskeyStore.file(path))
            .mapError(_.toString)
        yield assertTrue(got.map(_.signCount).contains(3L), got.exists(_.coseKey.nonEmpty))
      }
    },
  ) @@ TestAspect.timeout(60.seconds)

  private val openAll = OpenJob("/work", Chunk(Permission.ReadWorkspace))

  private val watchUrl = "https://watch.example/watch"

  private def pending(queue: McpApprovalQueue): ZIO[Any, String, McpApprovalQueue.Pending] =
    queue.changes.flatMap(rows => zio.stream.ZStream.fromChunk(rows)).runHead.someOrFail("approval missing")

  private def assertion(id: String): ZIO[Any, StepUpSupport.Fault | String, Json.Obj] =
    StepUpSupport.assertion(id).flatMap {
      case proof: Json.Obj => ZIO.succeed(proof)
      case _               => ZIO.fail("assertion is not an object")
    }

  private final case class Listed(name: String, stepUp: Boolean)

  private def withStore[E, E1, A](
      layer: ZLayer[Any, E, StepUp.Env & PasskeyStore],
      mcpStepUp: Boolean,
      approvals: Option[McpApprovalQueue] = None,
  )(use: (Terret, Mcp[Env]) => ZIO[Env & PasskeyStore & zio.Scope, E1, A]): ZIO[Any, String | E1, A] =
    ZIO.scoped {
      for
        memory <- InMemory.make(Script.echo)
        terret <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
        served <- ZIO
          .fromEither(TerretMcp.served(terret, "test", mcpStepUp = mcpStepUp, approvals = approvals))
          .mapError(_.toString)
        mcp = served.mcp
        env <- (mcp.eventsLayer ++ WebhookTransport.unavailable ++ Milestones.live ++ layer).build
          .mapError(_.toString)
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

  private def withFile[A](use: String => ZIO[Any, String, A]): ZIO[Any, String, A] =
    ZIO.scoped {
      ZIO
        .acquireRelease(
          ZIO
            .attemptBlocking {
              val root = Path.of("target")
              Files.createDirectories(root)
              Files.createTempDirectory(root, "terret-passkeys")
            }
            .mapError(_.toString)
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
