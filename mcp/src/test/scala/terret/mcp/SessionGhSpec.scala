package terret.mcp

import terret.Terret
import terret.config.TerretConfig
import terret.error.TerretError
import terret.event.Event
import terret.github.*
import terret.harness.*
import terret.hooks.Hooks
import terret.memory.{InMemory, Script}
import terret.permission.{Ceiling, Permission, PermissionPolicy}
import terret.prompt.Prompt
import terret.session.{
  SessionGhAdmission,
  SessionGhConnection,
  SessionGhCredential,
  SessionGhId,
  SessionGhOutcome,
  SessionId,
  SessionState,
  TurnRef,
}
import terret.workspace.Workspace
import heddle.http.{Body, Method, Request, Status}
import zio.json.*
import zio.json.ast.Json
import zio.stream.ZStream
import zio.test.*
import zio.{Chunk, Exit, Promise, Ref, Scope, UIO, ZIO}

import scala.annotation.unused

import java.nio.charset.StandardCharsets

object SessionGhSpec extends ZIOSpecDefault:
  private val both  = GhAccess(Set(GhGrant.Read, GhGrant.Write))
  private val read  = Ceiling(Set(Permission.ReadWorkspace, Permission.GitHubRead))
  private val write = Ceiling(Set(Permission.ReadWorkspace, Permission.GitHubWrite))
  private val sha   = "a" * 40

  def spec = suite("session GitHub binding")(
    test("intersection keeps only the grants both sides allow, and write does not include read") {
      val process = GhAccess(Set(GhGrant.Read, GhGrant.Write))
      assertTrue(
        SessionGhGrants.intersect(Set(Permission.GitHubRead), process) == GhAccess(Set(GhGrant.Read)),
        SessionGhGrants.intersect(Set(Permission.GitHubWrite), process) == GhAccess(Set(GhGrant.Write)),
        SessionGhGrants.intersect(Set(Permission.GitHubRead, Permission.GitHubWrite), GhAccess(Set(GhGrant.Write))) ==
          GhAccess(Set(GhGrant.Write)),
        SessionGhGrants.intersect(Set(Permission.GitHubWrite), GhAccess(Set(GhGrant.Read))) == GhAccess.empty,
        SessionGhGrants.intersect(Set(Permission.ReadWorkspace), process) == GhAccess.empty,
      )
    },
    test("a server id is 32 hex digits and is not a session id") {
      for
        minted <- SessionGhId.mint
        sample <- ZIO.fromEither(SessionId.from("11111111-1111-1111-1111-111111111111"))
      yield assertTrue(
        SessionGhId.from(minted.value).contains(minted),
        minted.value.length == 32,
        SessionGhId.from(sample.value).isEmpty,
        SessionGhId.from("gg" * 16).isEmpty,
      )
    },
    test("tools omit session, follow the bound session, and die when the binding is revoked") {
      ZIO.scoped {
        for
          seen      <- Ref.make(Chunk.empty[String])
          gh        <- ZIO.succeed(recording(seen))
          memory    <- InMemory.make(Script.echo)
          terret    <- Terret.make(memory, TerretConfig(PermissionPolicy.Inherit, None), Hooks.identity)
          port      <- SessionGh.make
          _         <- port.install(terret, gh, both)
          left      <- workspace("/work")
          right     <- workspace("/other")
          reader    <- terret.open(left, read)
          writer    <- terret.open(right, write)
          leftConn  <- SessionGhConnection.mint
          rightConn <- SessionGhConnection.mint
          leftId    <- port.bind(reader.id, reader.effective.allow, leftConn)
          rightId   <- port.bind(writer.id, writer.effective.allow, rightConn)
          again     <- port.bind(reader.id, reader.effective.allow, leftConn)
          listed    <- call(port, leftId, leftConn, rpc("tools/list"))
          noted     <- call(port, leftId, leftConn, note("notifications/initialized"))
          quiet     <- call(port, leftId, leftConn, note("tools/list"))
          hidden    <- call(port, rightId, rightConn, rpc("tools/list"))
          viewed    <- call(port, leftId, leftConn, tool("gh_pr_view", Json.Obj("number" -> Json.Num(4))))
          paths     <- seen.get
          stolen    <- call(
            port,
            leftId,
            leftConn,
            tool("gh_pr_view", Json.Obj("number" -> Json.Num(4), "session" -> Json.Str(writer.id.value))),
          )
          afterSteal <- seen.get
          crossed    <- port.handle(must(leftId), rightConn, rpc("tools/list"))
          denied     <- call(port, leftId, leftConn, tool("gh_pr_merge", Json.Obj()))
          limit      <- call(
            port,
            leftId,
            leftConn,
            tool("gh_pr_list", Json.Obj("limit" -> Json.Num(0), "state" -> Json.Str("Open"))),
          )
          pushed    <- call(port, rightId, rightConn, tool("gh_push", Json.Obj()))
          leftPage  <- terret.page(reader.id, None)
          rightPage <- terret.page(writer.id, None)
          _         <- port.revoke(must(leftId))
          revoked   <- port.handle(must(leftId), leftConn, rpc("tools/list"))
          unknown   <- port.handle(SessionGhId.trusted("b" * 32), leftConn, rpc("tools/list"))
        yield assertTrue(
          leftId == again,
          leftId != rightId,
          noted == SessionGhOutcome.Noted,
          quiet == SessionGhOutcome.Noted,
          names(listed).contains("gh_pr_list"),
          !names(listed).contains("gh_push"),
          schemaKeys(listed, "gh_pr_list").contains("limit"),
          !schemaKeys(listed, "gh_pr_list").contains("session"),
          names(hidden) == Set(
            "gh_pr_create",
            "gh_pr_comment",
            "gh_pr_merge",
            "gh_issue_create",
            "gh_issue_comment",
            "gh_push",
          ),
          !names(hidden).contains("gh_pr_list"),
          toolText(viewed) == Some((false, """{"number":1}""")),
          paths == Chunk("/work"),
          toolText(stolen).exists((failed, text) => failed && text.contains("not a tool argument")),
          afterSteal == paths,
          refused(crossed).exists(_.contains("different connection")),
          toolText(denied).exists((failed, text) => failed && text.contains("GitHub write")),
          toolText(limit).exists((failed, text) => failed && text.contains("outside 1..30")),
          toolText(pushed) == Some((false, s"feature $sha")),
          !leftPage.events.exists(entry => pushedEvent(entry.event)),
          rightPage.events.exists(_.event == Event.Pushed("feature", sha)),
          refused(revoked).exists(_.contains("revoked")),
          refused(unknown).exists(_.contains("unknown or revoked")),
        )
      }
    },
    test("a process grant the session did not ask for is not a binding") {
      ZIO.scoped {
        for
          memory <- InMemory.make(Script.echo)
          terret <- Terret.make(memory, TerretConfig(PermissionPolicy.Inherit, None), Hooks.identity)
          port   <- SessionGh.make
          _      <- port.install(terret, Gh.closed, GhAccess(Set(GhGrant.Read)))
          root   <- workspace("/work")
          opened <- terret.open(root, write)
          conn   <- SessionGhConnection.mint
          bound  <- port.bind(opened.id, opened.effective.allow, conn)
        yield assertTrue(bound.isEmpty)
      }
    },
    test("a credential stays until the session ends, and ended is not revoked") {
      ZIO.scoped {
        for
          memory  <- InMemory.make(Script.echo)
          terret  <- Terret.make(memory, TerretConfig(PermissionPolicy.Inherit, None), Hooks.identity)
          port    <- SessionGh.make
          _       <- port.install(terret, Gh.closed, both)
          root    <- workspace("/work")
          opened  <- terret.open(root, read)
          conn    <- SessionGhConnection.mint
          id      <- port.bind(opened.id, opened.effective.allow, conn)
          unknown <- port.issue(SessionGhId.trusted("d" * 32))
          first   <- port.issue(must(id))
          second  <- port.issue(must(id))
          live    <- admit(port, first)
          _       <- terret.start(opened.id, Prompt("hi"))
          _       <- untilEnded(terret, opened.id)
          ended   <- admit(port, first)
          still   <- port.issue(must(id))
          _       <- port.revoke(must(id))
          revoked <- admit(port, first)
          foreign <- SessionGhCredential.mint.flatMap(port.admit)
        yield assertTrue(
          unknown.isEmpty,
          first == second,
          first == still,
          live.exists {
            case SessionGhAdmission.Live(_, connection, session) => connection == conn && session == opened.id
            case _                                               => false
          },
          ended.exists {
            case SessionGhAdmission.Live(_, connection, session) => connection == conn && session == opened.id
            case _                                               => false
          },
          revoked.contains(SessionGhAdmission.Revoked),
          foreign == SessionGhAdmission.Foreign,
        )
      }
    },
    test("HTTP admits a live or settled bearer and refuses a foreign or revoked one without a challenge") {
      ZIO.scoped {
        for
          memory <- InMemory.make(Script.echo)
          terret <- Terret.make(memory, TerretConfig(PermissionPolicy.Inherit, None), Hooks.identity)
          port   <- SessionGh.make
          _      <- port.install(terret, Gh.closed, both)
          root   <- workspace("/work")
          opened <- terret.open(root, read)
          conn   <- SessionGhConnection.mint
          id     <- port.bind(opened.id, opened.effective.allow, conn)
          minted <- port.issue(must(id))
          token = bearer(minted)
          body  = rpc("tools/list").toJson
          listed        <- http(port, Some(s"Bearer $token"), body)
          blank         <- http(port, None, body)
          shaped        <- http(port, Some("Bearer nope"), body)
          other         <- SessionGhCredential.mint
          unknown       <- http(port, Some(s"bearer ${other.value}"), body)
          probe         <- http(port, None, "{}")
          nameless      <- http(port, None, """{"jsonrpc":"2.0","id":1}""")
          noted         <- http(port, None, note("notifications/initialized").toJson)
          broken        <- http(port, Some(s"Bearer $token"), "not-json")
          gotten        <- http(port, Some(s"Bearer $token"), body, method = Method.GET)
          deleted       <- http(port, None, body, method = Method.DELETE)
          foreignOrigin <- http(port, Some(s"Bearer $token"), body, origin = Some("http://127.0.0.1:1"))
          localOrigin   <- http(port, Some(s"Bearer $token"), body, origin = Some("http://127.0.0.1:8091"))
          omitted       <- http(port, Some(s"Bearer $token"), body, protocol = None)
          version       <- http(port, Some(s"Bearer $token"), body, protocol = Some("2024-11-05"))
          current       <- http(port, Some(s"Bearer $token"), body, protocol = Some(SessionGhProtocol.June.value))
          started       <- http(
            port,
            Some(s"Bearer $token"),
            rpc("initialize", Json.Obj("protocolVersion" -> Json.Str(SessionGhProtocol.June.value))).toJson,
            protocol = None,
          )
          _       <- terret.start(opened.id, Prompt("hi"))
          _       <- untilEnded(terret, opened.id)
          settled <- http(port, Some(s"Bearer $token"), body)
          _       <- port.revoke(must(id))
          gone    <- http(port, Some(s"Bearer $token"), body)
          absent  <- SessionGhCredential.mint
          missing <- http(SessionGh.inactive, Some(s"Bearer ${absent.value}"), body)
        yield assertTrue(
          listed.status == Status.Ok,
          !textOf(listed).contains(token),
          blank.status == Status.Forbidden,
          textOf(blank).isEmpty,
          challenge(blank).isEmpty,
          shaped.status == Status.Forbidden,
          textOf(shaped).isEmpty,
          unknown.status == Status.Forbidden,
          textOf(unknown).isEmpty,
          !textOf(unknown).contains(other.value),
          probe.status == Status.BadRequest,
          nameless.status == Status.BadRequest,
          noted.status == Status.Accepted,
          textOf(noted).isEmpty,
          broken.status == Status.BadRequest,
          gotten.status == Status.MethodNotAllowed,
          deleted.status == Status.MethodNotAllowed,
          foreignOrigin.status == Status.Forbidden,
          textOf(foreignOrigin).isEmpty,
          localOrigin.status == Status.Ok,
          omitted.status == Status.BadRequest,
          version.status == Status.BadRequest,
          current.status == Status.Ok,
          started.status == Status.Ok,
          echoed(started) == Some(SessionGhProtocol.June.value),
          settled.status == Status.Ok,
          gone.status == Status.Forbidden,
          textOf(gone).isEmpty,
          challenge(gone).isEmpty,
          !textOf(gone).contains(token),
          missing.status == Status.ServiceUnavailable,
          !textOf(missing).contains(absent.value),
        )
      }
    },
    test("initialize echoes a supported revision, a later header must match, and discover is method not found") {
      ZIO.scoped {
        for
          memory <- InMemory.make(Script.echo)
          terret <- Terret.make(memory, TerretConfig(PermissionPolicy.Inherit, None), Hooks.identity)
          port   <- SessionGh.make
          _      <- port.install(terret, Gh.closed, both)
          root   <- workspace("/work")
          opened <- terret.open(root, read)
          conn   <- SessionGhConnection.mint
          id     <- port.bind(opened.id, opened.effective.allow, conn)
          minted <- port.issue(must(id))
          token = bearer(minted)
          auth  = Some(s"Bearer $token")
          june     <- http(port, auth, initialize(SessionGhProtocol.June.value), protocol = None)
          listed   <- http(port, auth, rpc("tools/list").toJson, protocol = Some(SessionGhProtocol.June.value))
          november <- http(port, auth, initialize(SessionGhProtocol.November.value), protocol = None)
          again    <- http(port, auth, rpc("tools/list").toJson, protocol = Some(SessionGhProtocol.November.value))
          drifted  <- http(port, auth, rpc("tools/list").toJson, protocol = Some(SessionGhProtocol.June.value))
          ancient  <- http(port, auth, rpc("tools/list").toJson, protocol = Some("2024-11-05"))
          omitted  <- http(port, auth, rpc("tools/list").toJson, protocol = None)
          offered  <- http(port, auth, initialize("2024-11-05"), protocol = None)
          discover <- http(port, auth, rpc("server/discover").toJson, protocol = Some("2026-07-28"))
          after    <- http(port, auth, rpc("tools/list").toJson, protocol = Some(SessionGhProtocol.November.value))
          noInit   <- http(port, None, initialize(SessionGhProtocol.November.value), protocol = None)
          noDisc   <- http(port, None, rpc("server/discover").toJson, protocol = Some("2026-07-28"))
          badInit  <- http(port, Some("Bearer nope"), initialize(SessionGhProtocol.June.value), protocol = None)
          probe    <- http(port, None, "{}")
        yield assertTrue(
          june.status == Status.Ok,
          echoed(june) == Some(SessionGhProtocol.June.value),
          challenge(june).isEmpty,
          listed.status == Status.Ok,
          httpNames(listed).contains("gh_pr_list"),
          november.status == Status.Ok,
          echoed(november) == Some(SessionGhProtocol.November.value),
          challenge(november).isEmpty,
          again.status == Status.Ok,
          httpNames(again).contains("gh_pr_list"),
          drifted.status == Status.BadRequest,
          !textOf(drifted).contains("GitHub request is not a JSON-RPC request"),
          challenge(drifted).isEmpty,
          ancient.status == Status.BadRequest,
          challenge(ancient).isEmpty,
          omitted.status == Status.BadRequest,
          challenge(omitted).isEmpty,
          offered.status == Status.Ok,
          echoed(offered) == Some(SessionGhProtocol.November.value),
          discover.status == Status.Ok,
          rpcCode(discover) == Some(-32601),
          challenge(discover).isEmpty,
          after.status == Status.Ok,
          noInit.status == Status.Forbidden,
          textOf(noInit).isEmpty,
          challenge(noInit).isEmpty,
          noDisc.status == Status.Forbidden,
          textOf(noDisc).isEmpty,
          challenge(noDisc).isEmpty,
          badInit.status == Status.Forbidden,
          textOf(badInit).isEmpty,
          challenge(badInit).isEmpty,
          probe.status == Status.BadRequest,
        )
      }
    },
    test(
      "a streamed body is the JSON-RPC message: initialize echoes the revision, and a bad or unreadable stream is 400"
    ) {
      ZIO.scoped {
        for
          memory <- InMemory.make(Script.echo)
          terret <- Terret.make(memory, TerretConfig(PermissionPolicy.Inherit, None), Hooks.identity)
          port   <- SessionGh.make
          _      <- port.install(terret, Gh.closed, both)
          root   <- workspace("/work")
          opened <- terret.open(root, read)
          conn   <- SessionGhConnection.mint
          id     <- port.bind(opened.id, opened.effective.allow, conn)
          minted <- port.issue(must(id))
          token  = bearer(minted)
          auth   = s"Bearer $token"
          listen = SessionGhListen(8091)
          posted <- SessionGhHttp.answer(listen, port, streamed(initialize(SessionGhProtocol.June.value), Some(auth)))
          listed <- SessionGhHttp.answer(
            listen,
            port,
            streamed(rpc("tools/list").toJson, Some(auth), Some(SessionGhProtocol.June.value)),
          )
          garbage <- SessionGhHttp.answer(listen, port, streamed("not-json", Some(auth)))
          failed  <- SessionGhHttp.answer(listen, port, unreadable(auth))
        yield assertTrue(
          posted.status == Status.Ok,
          echoed(posted) == Some(SessionGhProtocol.June.value),
          listed.status == Status.Ok,
          httpNames(listed).contains("gh_pr_list"),
          garbage.status == Status.BadRequest,
          textOf(garbage) == "GitHub request is not a JSON-RPC request",
          failed.status == Status.BadRequest,
          textOf(failed) == "GitHub request is not a JSON-RPC request",
        )
      }
    },
    test("a streamed discovery during opening is admitted, then the session is open") {
      ZIO.scoped {
        for
          slot   <- Promise.make[Nothing, Terret]
          port   <- SessionGh.make
          found  <- Ref.make(Chunk.empty[heddle.http.Response])
          terret <- Terret.make(
            discovering(slot, port, found),
            TerretConfig(PermissionPolicy.Inherit, None),
            Hooks.identity,
          )
          _      <- port.install(terret, Gh.closed, both)
          _      <- slot.succeed(terret)
          root   <- workspace("/work")
          opened <- terret.open(root, read)
          steps  <- found.get
          status <- terret.status(opened.id)
          init   = steps.lift(0)
          noted  = steps.lift(1)
          listed = steps.lift(2)
          gotten = steps.lift(3)
        yield assertTrue(
          steps.length == 4,
          init.exists(_.status == Status.Ok),
          init.exists(step => echoed(step).contains(SessionGhProtocol.November.value)),
          init.forall(step => challenge(step).isEmpty),
          noted.exists(_.status == Status.Accepted),
          noted.forall(step => textOf(step).isEmpty),
          listed.exists(_.status == Status.Ok),
          listed.exists(step => httpNames(step).contains("gh_pr_list")),
          gotten.exists(_.status == Status.MethodNotAllowed),
          status.state == SessionState.Open,
        )
      }
    },
    test("a session whose open failed is refused") {
      ZIO.scoped {
        for
          port   <- SessionGh.make
          issued <- Ref.make(Option.empty[(SessionId, String)])
          terret <- Terret.make(failingOpen(port, issued), TerretConfig(PermissionPolicy.Inherit, None), Hooks.identity)
          _      <- port.install(terret, Gh.closed, both)
          root   <- workspace("/work")
          opened <- terret.open(root, read).exit
          record <- issued.get
          issuedRow <- ZIO.fromOption(record).orElseFail(TerretError.Harness(HarnessFailure.Exited(1)))
          (id, token) = issuedRow
          refused <- SessionGhHttp.answer(
            SessionGhListen(8091),
            port,
            hostPost(hostInitialize, s"Bearer $token", None),
          )
          gone <- terret.status(id).exit
        yield assertTrue(
          opened.isFailure,
          record.nonEmpty,
          refused.status == Status.Forbidden,
          textOf(refused).isEmpty,
          challenge(refused).isEmpty,
          gone.isFailure,
        )
      }
    },
  )

  private def discovering(
      slot: Promise[Nothing, Terret],
      port: SessionGh,
      found: Ref[Chunk[heddle.http.Response]],
  ): Harness = new:
    val key          = HarnessKey("probe")
    val capabilities = probeCapabilities

    def release(ref: ContinuationRef): UIO[Unit] = ZIO.unit

    def open(id: SessionId, request: SessionRequest): ZIO[Scope, HarnessFailure, HarnessSession] =
      val listen = SessionGhListen(8091)
      for
        terret  <- slot.await
        current <- terret.status(id).mapError(error => adapter(error.toString))
        _       <- ZIO.fail(adapter("session was not opening")).unless(current.state == SessionState.Opening)
        conn    <- SessionGhConnection.mint
        bound   <- port.bind(id, request.ceiling.allow, conn)
        server  <- ZIO.fromOption(bound).orElseFail(adapter("session was not bound"))
        minted  <- port.issue(server)
        token   <- ZIO.fromOption(minted).orElseFail(adapter("bearer was not issued"))
        auth = s"Bearer ${token.value}"
        init   <- SessionGhHttp.answer(listen, port, hostPost(hostInitialize, auth, None))
        noted  <- SessionGhHttp.answer(listen, port, hostPost(hostInitialized, auth, None))
        listed <- SessionGhHttp.answer(
          listen,
          port,
          hostPost(hostTools, auth, Some(SessionGhProtocol.November.value)),
        )
        gotten <- SessionGhHttp.answer(listen, port, hostGet)
        _      <- found.set(Chunk(init, noted, listed, gotten))
      yield parked

  private def failingOpen(port: SessionGh, issued: Ref[Option[(SessionId, String)]]): Harness = new:
    val key          = HarnessKey("probe")
    val capabilities = probeCapabilities

    def release(ref: ContinuationRef): UIO[Unit] = ZIO.unit

    def open(id: SessionId, request: SessionRequest): ZIO[Scope, HarnessFailure, HarnessSession] =
      for
        conn   <- SessionGhConnection.mint
        bound  <- port.bind(id, request.ceiling.allow, conn)
        server <- ZIO.fromOption(bound).orElseFail(adapter("session was not bound"))
        minted <- port.issue(server)
        token  <- ZIO.fromOption(minted).orElseFail(adapter("bearer was not issued"))
        _      <- issued.set(Some((id, token.value)))
        _      <- ZIO.fail(HarnessFailure.Exited(1))
      yield parked

  private def probeCapabilities: HarnessCapabilities = HarnessCapabilities(
    ExecutionSupport.Restricted,
    ModelSelection.DefaultOnly,
    ToolSelection.DefaultsOnly,
    ContinuationSupport.ProcessLocal,
    ReplaySupport.RetainedOnly,
  )

  private def parked: HarnessSession = new:
    def model                                                                             = None
    def continuation                                                                      = SavedContinuation.Pending
    def release: UIO[Unit]                                                                = ZIO.unit
    def prepare(@unused ref: TurnRef, @unused prompt: Prompt, @unused output: TurnOutput) =
      ZIO.succeed(new HarnessTurn:
        def stop = ZIO.unit
        def run  = ZIO.succeed(HarnessOutcome.Completed))

  private def adapter(message: String): HarnessFailure =
    HarnessFailure.Protocol(ProtocolFault.Adapter(message))

  private def hostInitialize: String =
    Json
      .Obj(
        "jsonrpc" -> Json.Str("2.0"),
        "id"      -> Json.Num(0),
        "method"  -> Json.Str("initialize"),
        "params"  -> Json.Obj(
          "protocolVersion" -> Json.Str(SessionGhProtocol.November.value),
          "capabilities"    -> Json.Obj("elicitation" -> Json.Obj("form" -> Json.Obj())),
          "clientInfo"      -> Json.Obj("name" -> Json.Str("Cursor"), "version" -> Json.Str("1.0.0")),
        ),
      )
      .toJson

  private def hostInitialized: String =
    Json.Obj("jsonrpc" -> Json.Str("2.0"), "method" -> Json.Str("notifications/initialized")).toJson

  private def hostTools: String =
    Json
      .Obj(
        "jsonrpc" -> Json.Str("2.0"),
        "id"      -> Json.Num(1),
        "method"  -> Json.Str("tools/list"),
        "params"  -> Json.Obj(),
      )
      .toJson

  private def hostPost(body: String, authorization: String, protocol: Option[String]): Request =
    val bytes  = Chunk.fromArray(body.getBytes(StandardCharsets.UTF_8))
    val posted = Request
      .post("/mcp", Body.stream(ZStream.fromChunk(bytes), None, Some(bytes.length.toLong)))
      .withHeader("Content-Length", bytes.length.toString)
      .withHeader("Content-Type", "application/json")
      .withHeader("Accept", "application/json, text/event-stream")
      .withHeader(SessionGhHttp.Authorization, authorization)
    protocol.fold(posted)(value => posted.withHeader(SessionGhHttp.ProtocolHeader, value))

  private def hostGet: Request =
    Request.get("/mcp").withHeader("Accept", "text/event-stream")

  private def recording(seen: Ref[Chunk[String]]): Gh = new:
    def perform(op: GhOp, workspace: Workspace, access: GhAccess) =
      op match
        case GhOp.PrList(limit, _) if limit < 1 => ZIO.fail(GhError.BadRequest(GhProblem.Limit(limit)))
        case _ => seen.update(_ :+ workspace.path.toString) *> ZIO.succeed("""{"number":1}""")

    def push(workspace: Workspace, access: GhAccess) =
      ZIO.succeed(PushResult("feature", sha))

  private def note(method: String): Json =
    Json.Obj("jsonrpc" -> Json.Str("2.0"), "method" -> Json.Str(method))

  private def rpc(method: String, params: Json = Json.Obj()): Json =
    Json.Obj(
      "jsonrpc" -> Json.Str("2.0"),
      "id"      -> Json.Num(1),
      "method"  -> Json.Str(method),
      "params"  -> params,
    )

  private def tool(name: String, arguments: Json): Json =
    rpc("tools/call", Json.Obj("name" -> Json.Str(name), "arguments" -> arguments))

  private def call(
      port: SessionGh,
      id: Option[SessionGhId],
      connection: SessionGhConnection,
      message: Json,
  ) =
    port.handle(must(id), connection, message)

  private def must(id: Option[SessionGhId]): SessionGhId =
    id.getOrElse(SessionGhId.trusted("c" * 32))

  private def admit(port: SessionGh, credential: Option[SessionGhCredential]) =
    credential match
      case None        => ZIO.none
      case Some(value) => port.admit(value).map(Some(_))

  private def untilEnded(terret: Terret, id: SessionId): ZIO[Any, TerretError, Unit] =
    terret.inspect(id).flatMap { session =>
      session.state match
        case SessionState.Settled(_)                                         => ZIO.unit
        case SessionState.Opening | SessionState.Open | SessionState.Running =>
          ZIO.yieldNow *> untilEnded(terret, id)
    }

  private def bearer(credential: Option[SessionGhCredential]): String =
    credential.fold("")(_.value)

  private def initialize(version: String): String =
    rpc("initialize", Json.Obj("protocolVersion" -> Json.Str(version))).toJson

  private def streamed(body: String, authorization: Option[String], protocol: Option[String] = None): Request =
    val bytes  = Chunk.fromArray(body.getBytes(StandardCharsets.UTF_8))
    val posted = Request
      .post("/mcp", Body.stream(ZStream.fromChunk(bytes), None, Some(bytes.length.toLong)))
      .withHeader("Content-Length", bytes.length.toString)
    val authed = authorization.fold(posted)(posted.withHeader(SessionGhHttp.Authorization, _))
    protocol.fold(authed)(authed.withHeader(SessionGhHttp.ProtocolHeader, _))

  private def unreadable(authorization: String): Request =
    Request
      .post("/mcp", Body.stream(ZStream.fail(new java.io.IOException("closed"))))
      .withHeader(SessionGhHttp.Authorization, authorization)

  private def http(
      github: SessionGh,
      authorization: Option[String],
      body: String,
      method: Method = Method.POST,
      origin: Option[String] = None,
      protocol: Option[String] = Some(SessionGhProtocol.June.value),
      listenPort: Int = 8091,
  ) =
    SessionGhHttp.answer(github, listenPort, method, origin, protocol, authorization, body)

  private def challenge(response: heddle.http.Response): Option[String] =
    response.header("WWW-Authenticate")

  private def textOf(response: heddle.http.Response): String =
    response.body.text.getOrElse("")

  private def echoed(response: heddle.http.Response): Option[String] =
    textOf(response).fromJson[Json] match
      case Right(json) => field(json, "result").flatMap(field(_, "protocolVersion")).collect { case Json.Str(v) => v }
      case Left(_)     => None

  private def rpcCode(response: heddle.http.Response): Option[Int] =
    textOf(response).fromJson[Json] match
      case Right(json) =>
        field(json, "error").flatMap(field(_, "code")) match
          case Some(Json.Num(code)) => scala.util.Try(code.intValueExact).toOption
          case _                    => None
      case Left(_) => None

  private def httpNames(response: heddle.http.Response): Set[String] =
    textOf(response).fromJson[Json] match
      case Right(json) =>
        field(json, "result").flatMap(field(_, "tools")) match
          case Some(Json.Arr(items)) =>
            items.flatMap(item => field(item, "name").collect { case Json.Str(name) => name }).toSet
          case _ => Set.empty
      case Left(_) => Set.empty

  private def refused(outcome: SessionGhOutcome): Option[String] = outcome match
    case SessionGhOutcome.Refused(detail) => Some(detail)
    case SessionGhOutcome.Reply(_)        => None
    case SessionGhOutcome.Noted           => None

  private def names(outcome: SessionGhOutcome): Set[String] =
    result(outcome).flatMap(field(_, "tools")) match
      case Some(Json.Arr(items)) =>
        items.flatMap(item => field(item, "name").collect { case Json.Str(name) => name }).toSet
      case _ => Set.empty

  private def schemaKeys(outcome: SessionGhOutcome, tool: String): Set[String] =
    result(outcome).flatMap(field(_, "tools")) match
      case Some(Json.Arr(items)) =>
        items
          .collectFirst {
            Function.unlift { item =>
              field(item, "name").collect { case Json.Str(name) if name == tool => item }
            }
          }
          .flatMap(field(_, "inputSchema"))
          .flatMap(field(_, "properties")) match
          case Some(obj: Json.Obj) => obj.fields.map(_._1).toSet
          case _                   => Set.empty
      case _ => Set.empty

  private def toolText(outcome: SessionGhOutcome): Option[(Boolean, String)] =
    for
      body    <- result(outcome)
      flag    <- field(body, "isError").collect { case Json.Bool(value) => value }
      content <- field(body, "content")
      text    <- content match
        case Json.Arr(items) =>
          items.toList match
            case item :: Nil => field(item, "text").collect { case Json.Str(value) => value }
            case _           => None
        case _ => None
    yield (flag, text)

  private def result(outcome: SessionGhOutcome): Option[Json] = outcome match
    case SessionGhOutcome.Reply(message) => field(message, "result")
    case SessionGhOutcome.Noted          => None
    case SessionGhOutcome.Refused(_)     => None

  private def field(json: Json, name: String): Option[Json] = json match
    case obj: Json.Obj => obj.fields.collectFirst { case (key, value) if key == name => value }
    case _             => None

  private def pushedEvent(event: Event): Boolean = event match
    case Event.Pushed(_, _) => true
    case _                  => false

  private def workspace(path: String) =
    ZIO.fromEither(Workspace.from(path)).orDieWith(_ => new IllegalArgumentException(path))
end SessionGhSpec
