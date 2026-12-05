package terret.mcp

import terret.Terret
import terret.config.TerretConfig
import terret.error.TerretError
import terret.event.Event
import terret.github.*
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
}
import terret.workspace.Workspace
import heddle.http.{Method, Status}
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, Ref, ZIO}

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
          current       <- http(port, Some(s"Bearer $token"), body, protocol = Some(SessionGhHttp.Protocol))
          started       <- http(port, Some(s"Bearer $token"), rpc("initialize").toJson, protocol = None)
          _             <- terret.start(opened.id, Prompt("hi"))
          _             <- untilEnded(terret, opened.id)
          settled       <- http(port, Some(s"Bearer $token"), body)
          _             <- port.revoke(must(id))
          gone          <- http(port, Some(s"Bearer $token"), body)
          absent        <- SessionGhCredential.mint
          missing       <- http(SessionGh.inactive, Some(s"Bearer ${absent.value}"), body)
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
          textOf(started).contains(SessionGhHttp.Protocol),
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
  )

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
        case SessionState.Settled(_)                  => ZIO.unit
        case SessionState.Open | SessionState.Running => ZIO.yieldNow *> untilEnded(terret, id)
    }

  private def bearer(credential: Option[SessionGhCredential]): String =
    credential.fold("")(_.value)

  private def http(
      github: terret.session.SessionGhPort,
      authorization: Option[String],
      body: String,
      method: Method = Method.POST,
      origin: Option[String] = None,
      protocol: Option[String] = Some(SessionGhHttp.Protocol),
      listenPort: Int = 8091,
  ) =
    SessionGhHttp.answer(github, listenPort, method, origin, protocol, authorization, body)

  private def challenge(response: heddle.http.Response): Option[String] =
    response.header("WWW-Authenticate")

  private def textOf(response: heddle.http.Response): String =
    response.body.text.getOrElse("")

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
