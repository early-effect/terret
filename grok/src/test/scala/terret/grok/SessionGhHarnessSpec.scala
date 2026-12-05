package terret.grok

import slayer.*
import terret.grok.AdapterFixture.{local, publicId}
import terret.harness.{HarnessFailure, HarnessSession, HydrationMode, ProtocolFault}
import terret.permission.{Ceiling, Permission, PermissionPolicy}
import terret.session.{
  SessionGhAdmission,
  SessionGhConnection,
  SessionGhCredential,
  SessionGhId,
  SessionGhOutcome,
  SessionGhPort,
  SessionId,
}
import terret.transcript.JournalBound
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, Promise, Ref, Scope, ZIO, durationInt}

object SessionGhHarnessSpec extends ZIOSpecDefault:
  private val read   = Ceiling(Set(Permission.ReadWorkspace, Permission.GitHubRead))
  private val stage  = HydrationMode.Stage(JournalBound.default)
  private val opened =
    Wire.ok(Json.Num(BigDecimal(2)), Json.Obj("sessionId" -> Json.Str("sess-1")))

  def spec = suite("session GitHub tools on the ACP pipe")(
    test("session/new and session/load declare one SDK server and the reverse call is answered") {
      for
        port   <- Port.make
        frames <- ZIO.scoped {
          script(port, Chunk(init(acp = false, sdk = true)), read, Reply.Sdk).flatMap { scripted =>
            ZIO.fromEither(scripted.opened).flatMap(_.hydrate(stage)) *> scripted.written.get
          }
        }
        after <- port.snapshot
        id = declaration(frames, "session/new")
      yield assertTrue(
        id.isDefined,
        declaration(frames, "session/load") == id,
        !frames.exists(namedInServers),
        after.calls.map(methodOf).contains("tools/list"),
        after.revoked.map(_.value) == id.toSet,
        after.bindings.isEmpty,
      )
    },
    test("an official acp capability is declared in mcpServers and dispatched as mcp/message") {
      for
        port   <- Port.make
        frames <- ZIO.scoped {
          script(port, Chunk(init(acp = true, sdk = false)), read, Reply.Official).flatMap { scripted =>
            ZIO.fromEither(scripted.opened).flatMap(_.hydrate(stage)) *> scripted.written.get
          }
        }
        after <- port.snapshot
      yield assertTrue(
        frames.exists(namedInServers),
        !frames.exists(sdkDeclared),
        after.calls.map(methodOf).contains("tools/list"),
        after.revoked.nonEmpty,
      )
    },
    test("streamable HTTP without a listener fails the open and revokes the binding") {
      for
        port     <- Port.make
        scripted <- ZIO.scoped(script(port, Chunk(init(acp = false, sdk = false)), read, Reply.Sdk))
        frames   <- scripted.written.get
        live     <- port.snapshot
      yield assertTrue(
        adapter(scripted.opened).exists(_.contains("terret.sessionGh.port is not set")),
        !frames.exists(isMethod("session/new")),
        live.bindings.isEmpty,
        live.revoked.nonEmpty,
      )
    },
    test("legacy SSE without streamable HTTP fails even when the listener is set") {
      for
        port     <- Port.make
        scripted <- ZIO.scoped(
          script(
            port,
            Chunk(init(acp = false, sdk = false, http = false, sse = true)),
            read,
            Reply.Sdk,
            endpoint = Some("http://127.0.0.1:8091/mcp"),
          )
        )
        frames <- scripted.written.get
        live   <- port.snapshot
      yield assertTrue(
        adapter(scripted.opened).exists(_.contains("legacy SSE")),
        !frames.exists(isMethod("session/new")),
        live.bindings.isEmpty,
        live.revoked.nonEmpty,
      )
    },
    test("the HTTP declaration sends one bearer on session/new and session/load and nowhere else") {
      val url = "http://127.0.0.1:8091/mcp"
      for
        port   <- Port.make
        frames <- ZIO.scoped {
          script(port, Chunk(init(acp = false, sdk = false)), read, Reply.Sdk, endpoint = Some(url)).flatMap {
            scripted =>
              ZIO.fromEither(scripted.opened).flatMap(_.hydrate(stage)) *> scripted.written.get
          }
        }
        fresh = bearerOf(frames, "session/new")
        again = bearerOf(frames, "session/load")
        token = fresh.map(_.stripPrefix("Bearer "))
      yield assertTrue(
        fresh.isDefined,
        fresh == again,
        token.exists(value => value.length == 32 && value.forall(hex)),
        frames.forall(clean(_, token)),
        frames.forall(noCommand),
      )
    },
    test("an always-approve load keeps yoloMode and the same server id") {
      for
        port   <- Port.make
        frames <- ZIO.scoped {
          script(
            port,
            Chunk(init(acp = false, sdk = true)),
            read,
            Reply.Sdk,
            approval = GrokApproval.Always,
          ).flatMap { scripted =>
            ZIO.fromEither(scripted.opened).flatMap(_.hydrate(stage)) *> scripted.written.get
          }
        }
      yield assertTrue(
        yolo(frames, "session/new"),
        yolo(frames, "session/load"),
        declaration(frames, "session/new") == declaration(frames, "session/load"),
        declaration(frames, "session/new").isDefined,
      )
    },
    test("a session that did not ask for GitHub tools opens against the same advertisement") {
      for
        port     <- Port.make
        scripted <- ZIO.scoped(script(port, Chunk(init(acp = false, sdk = false)), Ceiling.closed, Reply.Sdk))
        frames   <- scripted.written.get
        live     <- port.snapshot
      yield assertTrue(
        scripted.opened.isRight,
        frames.exists(isMethod("session/new")),
        !frames.exists(namedInServers),
        !frames.exists(sdkDeclared),
        live.bindings.isEmpty,
      )
    },
    test("a new pipe redeclares the same server id and adopts a new connection") {
      for
        port <- Port.make
        live <- ZIO.scoped {
          script(
            port,
            Chunk(init(acp = false, sdk = true), init(acp = false, sdk = true)),
            read,
            Reply.Sdk,
            failLoads = 1,
          ).flatMap { scripted =>
            for
              session <- ZIO.fromEither(scripted.opened)
              ended   <- session.hydrate(stage).either
              _       <- session.hydrate(stage)
              frames  <- scripted.written.get
              during  <- port.snapshot
            yield (during, frames, ended.isLeft)
          }
        }
        (during, frames, ended) = live
        fresh                   = declarations(frames, "session/load")
        id                      = declaration(frames, "session/new")
        after <- port.snapshot
      yield assertTrue(
        ended,
        id.isDefined,
        fresh.size == 2,
        fresh.forall(id.contains),
        during.adopted == 1,
        during.revoked.isEmpty,
        after.revoked.map(_.value) == id.toSet,
        after.bindings.isEmpty,
      )
    },
    test("a later agent with no same-pipe transport fails that generation and leaves the binding") {
      for
        port <- Port.make
        live <- ZIO.scoped {
          script(
            port,
            Chunk(init(acp = false, sdk = true), init(acp = false, sdk = false)),
            read,
            Reply.Sdk,
            failLoads = 1,
          ).flatMap { scripted =>
            for
              session <- ZIO.fromEither(scripted.opened)
              _       <- session.hydrate(stage).either
              failed  <- session.hydrate(stage).either
              during  <- port.snapshot
            yield (during, failed)
          }
        }
        (during, failed) = live
        after <- port.snapshot
      yield assertTrue(
        during.adopted == 0,
        during.revoked.isEmpty,
        during.bindings.nonEmpty,
        adapter(failed).exists(_.contains("terret.sessionGh.port is not set")),
        after.revoked.nonEmpty,
        after.bindings.isEmpty,
      )
    },
  ) @@ TestAspect.sequential @@ TestAspect.timeout(20.seconds)

  private enum Reply:
    case Sdk, Official

  private final case class Script(
      opened: Either[HarnessFailure, HarnessSession],
      written: Ref[Chunk[Json]],
      closed: Promise[Nothing, Unit],
  )

  private def script(
      port: Port,
      inits: Chunk[Json],
      ceiling: Ceiling,
      reply: Reply,
      failLoads: Int = 0,
      approval: GrokApproval = GrokApproval.Ask,
      endpoint: Option[String] = None,
  ) =
    (for
      pipe      <- ZIO.service[RpcPipe]
      acp       <- ZIO.service[AcpOpen]
      pending   <- Ref.make(Chunk.empty[Json])
      remaining <- Ref.make(inits)
      written   <- Ref.make(Chunk.empty[Json])
      closed    <- Promise.make[Nothing, Unit]
      loads     <- Ref.make(failLoads)
      _         <- stub[AcpOpen](
        _.open(
          any[Workspace],
          any[PermissionPolicy],
          any[Ceiling],
          any[McpPolicy],
          any[NetworkPolicy],
          any[Option[terret.model.ModelKey]],
          any[Option[GrokHome.Prepared]],
        )
      )((_, _, _, _, _, _, _) => ZIO.acquireRelease(ZIO.succeed(pipe))(_ => pipe.close))
      _       <- stub[RpcPipe](_.read)(pull(pending))
      _       <- stub[RpcPipe](_.write(any[Json]))(json => record(json, pending, remaining, written, reply, loads))
      _       <- stub[RpcPipe](_.close)(closed.succeed(()).unit)
      harness <- GrokHarness.make(
        GrokConfig.stdio.withApproval(approval),
        idle,
        acp,
        sandbox = ShellSandbox.missing,
        homes = GrokHomeSpec.stub,
        github = port,
        sessionGhUrl = endpoint,
      )
      root   <- workspace
      result <- harness.open(publicId, local(root, ceiling, PermissionPolicy.Clamp(ceiling))).either
    yield Script(result, written, closed)).provideSome[Scope](stubbed[RpcPipe], stubbed[AcpOpen])

  private def record(
      json: Json,
      pending: Ref[Chunk[Json]],
      remaining: Ref[Chunk[Json]],
      written: Ref[Chunk[Json]],
      reply: Reply,
      loads: Ref[Int],
  ) =
    written.update(_ :+ json) *> (Wire.parse(json) match
      case Right(Wire.Call(_, "initialize", _)) =>
        remaining.modify { queue =>
          queue.headOption match
            case Some(frame) => (pending.update(_ :+ frame), queue.drop(1))
            case None        => (ZIO.unit, queue)
        }.flatten
      case Right(Wire.Call(_, "session/new", _)) =>
        val follow = declaration(Chunk(json), "session/new") match
          case Some(id) =>
            val call = reply match
              case Reply.Sdk      => sdkCall(id)
              case Reply.Official => mcpMessage(id)
            Chunk(call, opened)
          case None => Chunk(opened)
        pending.update(_ ++ follow)
      case Right(Wire.Call(id, "session/load", _)) =>
        loads.modify(left => (left > 0, if left > 0 then left - 1 else left)).flatMap { skip =>
          ZIO.unless(skip)(pending.update(_ :+ Wire.ok(id, Json.Obj()))).unit
        }
      case _ => ZIO.unit)

  private def pull(pending: Ref[Chunk[Json]]) =
    pending.modify { waiting =>
      waiting.headOption match
        case Some(frame) => (ZIO.succeed(Some(frame)), waiting.drop(1))
        case None        => (ZIO.succeed(None), waiting)
    }.flatten

  private def init(acp: Boolean, sdk: Boolean, http: Boolean = true, sse: Boolean = true): Json =
    Wire.ok(
      Json.Num(BigDecimal(1)),
      Json.Obj(
        "protocolVersion"   -> Json.Num(BigDecimal(1)),
        "agentCapabilities" -> Json.Obj(
          "mcpCapabilities" -> Json.Obj(
            "http" -> Json.Bool(http),
            "sse"  -> Json.Bool(sse),
            "acp"  -> Json.Bool(acp),
          )
        ),
        "_meta" -> Json.Obj(AcpMcp.SdkFlag -> Json.Bool(sdk)),
      ),
    )

  private def sdkCall(id: String): Json =
    Wire.request(
      Json.Str("sdk-1"),
      AcpMcp.SdkCall,
      Json.Obj("serverId" -> Json.Str(id), "message" -> listed),
    )

  private def mcpMessage(id: String): Json =
    Wire.request(
      Json.Str("mcp-1"),
      AcpMcp.OfficialCall,
      Json.Obj(
        "serverId"  -> Json.Str(id),
        "requestId" -> Json.Str("req-1"),
        "method"    -> Json.Str("tools/list"),
      ),
    )

  private val listed =
    Json.Obj("jsonrpc" -> Json.Str("2.0"), "id" -> Json.Num(9), "method" -> Json.Str("tools/list"))

  private val idle: Spawner = new:
    def spawn(command: String, args: Chunk[String], cwd: Workspace, home: java.nio.file.Path) =
      ZIO.fail(SpawnError.Launch(LaunchError.StartFailed))

  private def declarations(frames: Chunk[Json], method: String): Chunk[String] =
    frames.flatMap { json =>
      val found = Wire.parse(json).toOption.flatMap {
        case Wire.Call(_, name, params) if name == method => serverOf(params)
        case _                                            => None
      }
      Chunk.fromIterable(found.toList)
    }

  private def yolo(frames: Chunk[Json], method: String): Boolean =
    frames.exists { json =>
      Wire.parse(json).toOption.exists {
        case Wire.Call(_, name, params) if name == method =>
          field(params, "_meta").flatMap(field(_, "yoloMode")).contains(Json.Bool(true))
        case _ => false
      }
    }

  private def declaration(frames: Chunk[Json], method: String): Option[String] =
    frames.collectFirst {
      Function.unlift { json =>
        Wire.parse(json).toOption.flatMap {
          case Wire.Call(_, name, params) if name == method => serverOf(params)
          case _                                            => None
        }
      }
    }

  private def serverOf(params: Json): Option[String] =
    val root = field(params, "_meta").flatMap(field(_, AcpMcp.SdkServers))
    val http = field(params, "mcpServers")
    firstId(root).orElse(firstId(http))

  private def firstId(json: Option[Json]): Option[String] = json match
    case Some(Json.Arr(items)) =>
      items.collectFirst {
        Function.unlift { item =>
          field(item, "name")
            .collect { case Json.Str(name) if name == SessionGhPort.serverName => item }
            .flatMap(field(_, "serverId"))
            .collect { case Json.Str(value) => value }
        }
      }
    case _ => None

  private def namedInServers(json: Json): Boolean =
    Wire.parse(json).toOption.exists {
      case Wire.Call(_, _, params) =>
        field(params, "mcpServers") match
          case Some(Json.Arr(items)) =>
            items.exists(item => field(item, "name").contains(Json.Str(SessionGhPort.serverName)))
          case _ => false
      case _ => false
    }

  private def sdkDeclared(json: Json): Boolean =
    Wire.parse(json).toOption.exists {
      case Wire.Call(_, _, params) => firstId(field(params, "_meta").flatMap(field(_, AcpMcp.SdkServers))).isDefined
      case _                       => false
    }

  private def isMethod(method: String)(json: Json): Boolean =
    Wire.parse(json).toOption.exists {
      case Wire.Call(_, name, _) => name == method
      case _                     => false
    }

  private def methodOf(json: Json): String =
    field(json, "method").collect { case Json.Str(name) => name }.getOrElse("")

  private def adapter[A](opened: Either[HarnessFailure, A]): Option[String] = opened match
    case Left(HarnessFailure.Protocol(ProtocolFault.Adapter(message))) => Some(message)
    case _                                                             => None

  private def field(json: Json, name: String): Option[Json] = json match
    case obj: Json.Obj => obj.fields.collectFirst { case (key, value) if key == name => value }
    case _             => None

  private def workspace =
    ZIO.fromEither(Workspace.from("/work")).orDieWith(_ => new IllegalArgumentException("workspace"))

  private def hex(char: Char): Boolean =
    (char >= '0' && char <= '9') || (char >= 'a' && char <= 'f')

  private def bearerOf(frames: Chunk[Json], method: String): Option[String] =
    frames.collectFirst {
      Function.unlift { json =>
        Wire.parse(json).toOption.flatMap {
          case Wire.Call(_, name, params) if name == method => headerOf(params)
          case _                                            => None
        }
      }
    }

  private def headerOf(params: Json): Option[String] =
    field(params, "mcpServers") match
      case Some(Json.Arr(items)) =>
        items.collectFirst {
          Function.unlift { item =>
            Option.when(field(item, "name").contains(Json.Str(SessionGhPort.serverName)))(valueOf(item)).flatten
          }
        }
      case _ => None

  private def valueOf(item: Json): Option[String] =
    field(item, "headers") match
      case Some(Json.Arr(Chunk(only))) => field(only, "value").collect { case Json.Str(value) => value }
      case _                           => None

  private def clean(json: Json, token: Option[String]): Boolean =
    token.forall(value => !json.toJson.replace(value, "").contains(value))

  private def noCommand(json: Json): Boolean =
    Wire.parse(json).toOption.forall {
      case Wire.Call(_, _, params) =>
        field(params, "mcpServers") match
          case Some(Json.Arr(items)) =>
            items.forall(item => field(item, "command").isEmpty && field(item, "env").isEmpty)
          case _ => true
      case _ => true
    }

  private final case class Bound(
      session: SessionId,
      connection: SessionGhConnection,
      credential: Option[SessionGhCredential] = None,
  )

  private final case class State(
      bindings: Map[SessionGhId, Bound],
      revoked: Set[SessionGhId],
      adopted: Int,
      calls: Chunk[Json],
  )

  private object State:
    val empty: State = State(Map.empty, Set.empty, 0, Chunk.empty)

  private final class Port(state: Ref[State]) extends SessionGhPort:
    def snapshot: ZIO[Any, Nothing, State] = state.get

    def bind(session: SessionId, allow: Set[Permission], connection: SessionGhConnection) =
      if !allow.contains(Permission.GitHubRead) && !allow.contains(Permission.GitHubWrite) then ZIO.none
      else
        SessionGhId.mint.flatMap { id =>
          state
            .update(current => current.copy(bindings = current.bindings.updated(id, Bound(session, connection))))
            .as(Some(id))
        }

    def issue(id: SessionGhId) =
      state.get.flatMap { current =>
        current.bindings.get(id) match
          case None        => ZIO.none
          case Some(bound) =>
            bound.credential match
              case Some(held) => ZIO.some(held)
              case None       =>
                SessionGhCredential.mint.flatMap { fresh =>
                  state.modify { latest =>
                    latest.bindings.get(id) match
                      case Some(again) if again.credential.isEmpty =>
                        val stored = again.copy(credential = Some(fresh))
                        (Some(fresh), latest.copy(bindings = latest.bindings.updated(id, stored)))
                      case Some(again) => (again.credential, latest)
                      case None        => (None, latest)
                  }
                }
      }

    def admit(credential: SessionGhCredential) =
      state.get.map { current =>
        current.bindings
          .collectFirst {
            case (id, bound) if bound.credential.contains(credential) =>
              SessionGhAdmission.Live(id, bound.connection, bound.session)
          }
          .getOrElse(SessionGhAdmission.Foreign)
      }

    def adopt(id: SessionGhId, connection: SessionGhConnection) =
      state.modify { current =>
        current.bindings.get(id) match
          case None        => (false, current)
          case Some(bound) =>
            val next = current.copy(
              bindings = current.bindings.updated(id, bound.copy(connection = connection)),
              adopted = current.adopted + 1,
            )
            (true, next)
      }

    def revoke(id: SessionGhId) =
      state.update { current =>
        current.copy(bindings = current.bindings.removed(id), revoked = current.revoked + id)
      }

    def handle(id: SessionGhId, connection: SessionGhConnection, message: Json) =
      val reply = Json.Obj(
        "jsonrpc" -> Json.Str("2.0"),
        "id"      -> Json.Num(9),
        "result"  -> Json.Obj("tools" -> Json.Arr()),
      )
      state.update(current => current.copy(calls = current.calls :+ message)).as(SessionGhOutcome.Reply(reply))
  end Port

  private object Port:
    def make: ZIO[Any, Nothing, Port] = Ref.make(State.empty).map(Port(_))
end SessionGhHarnessSpec
