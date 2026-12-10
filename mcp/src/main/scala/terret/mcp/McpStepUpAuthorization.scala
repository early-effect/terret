package terret.mcp

import terret.session.SessionId
import terret.permission.Permission
import zio.{Clock, Duration, Ref, UIO, ZIO, ZLayer}

trait McpStepUpAuthorization:
  private[mcp] def enabled: Boolean
  private[mcp] def decide(request: StepUpRequest): UIO[McpStepUpAuthorization.Decision]
  private[mcp] def grant(session: SessionId, approvedAt: Long): UIO[Unit]

object McpStepUpAuthorization:
  private[mcp] enum Decision:
    case Allow, RequireStepUp, Deny

  def layer(
      policy: McpStepUpPolicy,
      roots: ApprovedReadRoots,
      classifierTimeout: Duration,
  ): ZLayer[StepUpClassifier, Nothing, McpStepUpAuthorization] =
    ZLayer.fromZIO {
      for
        classifier <- ZIO.service[StepUpClassifier]
        grants     <- Ref.make(Map.empty[SessionId, Long])
      yield Live(policy, roots, classifier, classifierTimeout, Some(grants))
    }

  private[mcp] def legacy(enabled: Boolean): McpStepUpAuthorization =
    Live(McpStepUpPolicy(enabled = enabled), ApprovedReadRoots.empty, StepUpClassifier.disabled, Duration.Zero, None)

  private final case class Live(
      policy: McpStepUpPolicy,
      roots: ApprovedReadRoots,
      classifier: StepUpClassifier,
      classifierTimeout: Duration,
      grants: Option[Ref[Map[SessionId, Long]]],
  ) extends McpStepUpAuthorization:
    import Decision.*
    import McpStepUpAction.*

    override def enabled: Boolean = policy.enabled

    override def decide(request: StepUpRequest): UIO[Decision] =
      val action = request.action
      if action == Models || action == UpsertAlias || action == DeleteAlias || action == RegisterAlias then
        ZIO.succeed(Allow)
      else if !policy.enabled then ZIO.succeed(Allow)
      else if action.alwaysFresh || policy.alwaysRequire.contains(action) then ZIO.succeed(RequireStepUp)
      else
        action match
          case Status | Export | Inspect => ZIO.succeed(Allow)
          case Run                       => hasGrant(request.session).map(if _ then Allow else RequireStepUp)
          case Open if request.permissions != Set(Permission.ReadWorkspace) => ZIO.succeed(RequireStepUp)
          case _                                                            =>
            scopedRead(request).flatMap { scoped =>
              if scoped || (action == Call && request.definition.nonEmpty) then classify(request, scoped)
              else ZIO.succeed(RequireStepUp)
            }

    private def classify(request: StepUpRequest, scoped: Boolean): UIO[Decision] =
      if classifier eq StepUpClassifier.disabled then ZIO.succeed(if scoped then Allow else RequireStepUp)
      else
        val input = StepUpClassifier.Input(request.action, readOnly = scoped, permissions = request.permissions)
        ZIO
          .suspendSucceed(classifier.classify(input))
          .disconnect
          .timeout(classifierTimeout)
          .flatMap {
            case Some(StepUpClassifier.Decision.Allow(_)) if scoped =>
              scopedRead(request).map(if _ then Allow else RequireStepUp)
            case Some(StepUpClassifier.Decision.Deny(_)) => ZIO.succeed(Deny)
            case _                                       => ZIO.succeed(RequireStepUp)
          }
          .catchAllCause(cause => if cause.isInterruptedOnly then ZIO.interrupt else ZIO.succeed(RequireStepUp))

    private def scopedRead(request: StepUpRequest): UIO[Boolean] =
      if !policy.autoAllowReads || !request.readOnly then ZIO.succeed(false)
      else
        request.workspace match
          case Some(path) if request.action.workspaceRead => roots.workspace(path)
          case Some(path) if request.action == Find       => roots.tools(path)
          case Some(path) if request.action == Call && request.call.exists(policy.readOnlyCalls.contains) =>
            roots.tools(path)
          case _ => ZIO.succeed(false)

    private val ttlNanos = policy.sessionGrantTtl.toNanos

    private def active(at: Long, now: Long): Boolean =
      val age = now - at
      age >= 0L && age < ttlNanos

    private def hasGrant(id: Option[SessionId]): UIO[Boolean] =
      (grants, id) match
        case (Some(store), Some(session)) if ttlNanos > 0 =>
          Clock.nanoTime.zipWith(store.get)((now, entries) => entries.get(session).exists(active(_, now)))
        case _ => ZIO.succeed(false)

    override def grant(session: SessionId, approvedAt: Long): UIO[Unit] =
      ZIO.foreachDiscard(grants.filter(_ => policy.enabled && ttlNanos > 0)) { store =>
        Clock.nanoTime.flatMap { now =>
          store.update { entries =>
            val valid = entries.filter((_, at) => active(at, now))
            if active(approvedAt, now) && !valid.get(session).exists(at => now - at < now - approvedAt) then
              valid.updated(session, approvedAt)
            else valid
          }
        }
      }
  end Live
end McpStepUpAuthorization
