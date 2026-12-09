package terret.mcp

import heddle.endpoint.Endpoint
import heddle.http.header.Headers
import heddle.mcp.{Mcp, ResourceAccessError, ServedResource, SessionOwner}
import heddle.mcp.apps.{AppOrigin, Grant, Network, Shed, UiDocument, UiPolicy, UiUri, Visibility}
import heddle.mcp.protocol.{Resource, ResourceContents}
import terret.Terret
import terret.card.{CardClosure, SessionStates, SessionStatus}
import terret.event.TurnOutcome
import terret.session.{Session, SessionClosure, SessionId, SessionState}
import zio.{Chunk, IO, UIO, ZIO}
import zio.json.*

import java.nio.charset.StandardCharsets
import scala.util.Using

/** Static app shell and the private state resource its read-only view follows. */
object SessionCard:
  val uri: UiUri = UiUri("ui://terret/session")
  val title      = "Session"

  private[mcp] val httpOwner  = SessionOwner("terret:http-owner")
  private[mcp] val stdioOwner = SessionOwner("terret:stdio-owner")
  private val denied          = ResourceAccessError.Forbidden("session cards require the Terret owner")

  private[mcp] final case class Identity(owner: SessionOwner, resolve: Headers => IO[ResourceAccessError, SessionOwner])

  private[mcp] def identity(key: Option[EventsKey], access: TerretMcp.RemovalAccess): Option[Identity] =
    access match
      case TerretMcp.RemovalAccess.TrustedStdio =>
        Some(Identity(stdioOwner, _ => ZIO.succeed(stdioOwner)))
      case TerretMcp.RemovalAccess.RequireKey =>
        key.map { configured =>
          Identity(
            httpOwner,
            headers =>
              ZIO
                .fromOption(Option.when(headers.get(EventsKey.Header).exists(configured.accepts))(httpOwner))
                .orElseFail(denied),
          )
        }

  private[mcp] def states(terret: Terret, identity: Option[Identity]): ServedResource[Any] =
    val resource = Resource(SessionStates.uri, "Terret session states", mimeType = Some(SessionStates.mimeType))
    val read     = terret.list.zipWith(terret.activityLines) { (sessions, lines) =>
      Chunk(ResourceContents.Text(resource.uri, resource.mimeType, snapshot(sessions, lines).toJson, None))
    }
    ServedResource(resource, read).authorize { (request, _) =>
      ZIO.fail(denied).unless(identity.exists(i => request.owner.contains(i.owner))).unit
    }

  private[mcp] def publish(terret: Terret, mcp: Mcp[?], identity: Option[Identity]): UIO[Unit] =
    ZIO.foreachDiscard(identity) { i =>
      terret.sessionChanges
        .zipLatest(terret.activityChanges)
        .map((sessions, lines) => snapshot(sessions, lines))
        .changes
        .runForeach(_ => mcp.resourceUpdated(i.owner, SessionStates.uri))
    }

  private def snapshot(sessions: Chunk[Session], lines: Map[SessionId, String]): SessionStates =
    SessionStates(sessions.map { session =>
      val reason = session.state match
        case SessionState.Settled(outcome)                                   => TurnOutcome.detail(outcome)
        case SessionState.Opening | SessionState.Open | SessionState.Running => None
      SessionStatus(
        session.id.value,
        SessionReading.phase(session.state),
        reason,
        session.closure.map {
          case SessionClosure.Shutdown => CardClosure.Shutdown
          case SessionClosure.Retired  => CardClosure.Retired
          case SessionClosure.Revoked  => CardClosure.Revoked
        },
        session.runningSince,
        Some(session.workspace.path.toString),
        lines.get(session.id),
      )
    })

  /** No network origins, no browser permissions, and a fresh origin per mount. */
  val policy: UiPolicy =
    UiPolicy(network = Network.isolated, permissions = Set.empty, origin = AppOrigin.Opaque)

  lazy val document: UiDocument = UiDocument(title, script)

  private def script: String =
    Option(getClass.getResourceAsStream("/terret/session-card.js"))
      .flatMap(source => Using(source)(stream => new String(stream.readAllBytes(), StandardCharsets.UTF_8)).toOption)
      .getOrElse("")

  /** `open` stays model-visible. Cancel is app-only: the host keeps it from the model, and the card can call it. */
  def shed[In, Err, Out, CIn, CErr, COut](
      launch: Endpoint[In, Err, Out],
      stop: Endpoint[CIn, CErr, COut],
  ): Shed[Grant[In, Err, Out], Tuple1["cancel"], Tuple1[Grant[CIn, CErr, COut]]] =
    Shed(uri, title, Grant(launch, Visibility.Model))((cancel = Grant.app(stop))).withPolicy(policy)
end SessionCard
