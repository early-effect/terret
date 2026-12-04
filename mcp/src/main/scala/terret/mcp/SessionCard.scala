package terret.mcp

import heddle.endpoint.Endpoint
import heddle.http.header.Headers
import heddle.mcp.{Mcp, ResourceAccessError, ServedResource, SessionOwner}
import heddle.mcp.apps.{AppOrigin, Grant, Network, Shed, UiDocument, UiPolicy, UiUri, Visibility}
import heddle.mcp.protocol.{Resource, ResourceContents}
import terret.Terret
import terret.card.{CardActivity, SessionPhase, SessionStates, SessionStatus}
import terret.event.TurnOutcome
import scala.NamedTuple.NamedTuple
import terret.milestone.Milestones
import terret.session.SessionState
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
    val read     = terret.sessionSnapshots.map { sessions =>
      val states = SessionStates(sessions.map(status))
      Chunk(ResourceContents.Text(resource.uri, resource.mimeType, states.toJson, None))
    }
    ServedResource(resource, read).authorize { (request, _) =>
      ZIO.fail(denied).unless(identity.exists(i => request.owner.contains(i.owner))).unit
    }

  private[mcp] def publish(terret: Terret, mcp: Mcp[?], identity: Option[Identity]): UIO[Unit] =
    ZIO.foreachDiscard(identity) { i =>
      terret.sessionSnapshotChanges.runForeach(_ => mcp.resourceUpdated(i.owner, SessionStates.uri))
    }

  private def status(snapshot: Terret.SessionSnapshot): SessionStatus =
    val session = snapshot.session
    val phase   = session.state match
      case SessionState.Open                         => SessionPhase.Open
      case SessionState.Running                      => SessionPhase.Running
      case SessionState.Ended(TurnOutcome.Completed) => SessionPhase.Completed
      case SessionState.Ended(TurnOutcome.Cancelled) => SessionPhase.Cancelled
      case SessionState.Ended(TurnOutcome.Failed(_)) => SessionPhase.Failed
    SessionStatus(
      session.id.value,
      phase,
      reason(session.state),
      activity(snapshot),
      Some(session.workspace.path.toString),
      home,
    )

  private[mcp] def reason(state: SessionState): Option[String] = state match
    case SessionState.Ended(TurnOutcome.Failed(failure)) => Some(Milestones.label(failure))
    case SessionState.Ended(TurnOutcome.Completed)       => Some("Turn finished")
    case SessionState.Ended(TurnOutcome.Cancelled)       => Some("Cancelled")
    case SessionState.Open | SessionState.Running        => None

  private[mcp] def activity(snapshot: Terret.SessionSnapshot): Option[CardActivity] =
    snapshot.activity.map(found => CardActivity(found.summary, found.startedAt.toEpochMilli))

  private[mcp] val home: Option[String] = Option(System.getProperty("user.home")).filter(_.nonEmpty)

  /** No network origins, no browser permissions, and a fresh origin per mount. */
  val policy: UiPolicy =
    UiPolicy(network = Network.isolated, permissions = Set.empty, origin = AppOrigin.Opaque)

  lazy val document: UiDocument = UiDocument(title, script)

  private def script: String =
    Option(getClass.getResourceAsStream("/terret/session-card.js"))
      .flatMap(source => Using(source)(stream => new String(stream.readAllBytes(), StandardCharsets.UTF_8)).toOption)
      .getOrElse("")

  /** `open` is the model's launch. The card may call the read-only `status` of the session it renders. */
  private type Tools       = "status" *: EmptyTuple
  private type Grants[Err] = Grant[SessionJob, Err, StatusView] *: EmptyTuple

  private def tools[Err](status: Endpoint[SessionJob, Err, StatusView]): NamedTuple[Tools, Grants[Err]] =
    (status = Grant(status, Visibility.ModelAndApp))

  def shed[In, Err, Out](
      launch: Endpoint[In, Err, Out],
      status: Endpoint[SessionJob, Err, StatusView],
  ): Shed[Grant[In, Err, Out], Tools, Grants[Err]] =
    Shed(uri, title, Grant(launch, Visibility.Model), tools(status), policy)
end SessionCard
