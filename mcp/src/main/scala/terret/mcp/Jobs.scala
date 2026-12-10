package terret.mcp

import heddle.*
import heddle.http.Response
import heddle.mcp.{Mcp, McpBuildError, ToolShapes}
import heddle.mcp.apps.{AppBuildError, withApp}
import heddle.mcp.protocol.CallToolResult
import heddle.mcp.server.ToolCall
import heddle.route.{Route, Routes}
import terret.Terret
import terret.activity.{Activity, ActivityEvent, ActivityMemory, ActivityNote}
import terret.card.{DropModel, ModelCatalogView, ModelQuery, RegisterAlias, SaveModel}
import terret.catalog.{Alias, AliasCatalog, AliasForm, AuthProvider, CatalogFault, ProviderForm}
import terret.error.TerretError
import terret.find.{Enable, FindHint, FindResult, ToolRef}
import terret.github.{Gh, GhAccess, WorkspaceOrigin}
import terret.milestone.Milestones
import terret.permission.{Ceiling, Permission}
import terret.prompt.Prompt
import terret.session.{Session, SessionClosure, SessionId, SessionIdError}
import terret.event.Event
import terret.transcript.Entry
import terret.git.{WorktreeRemoval, WorktreeRequest}
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.stream.ZStream
import zio.{Chunk, IO, NonEmptyChunk, Scope, UIO, ZIO}

private[mcp] object Jobs:
  type Remember = SessionId => UIO[Unit]

  final case class Prepared[Out](
      request: StepUpRequest,
      run: ZIO[Milestones, JobFailure, Out],
      sessionGrant: Out => Option[SessionId] = (_: Out) => None,
  ):
    def execute(remember: Remember): ZIO[Milestones, JobFailure, Out] =
      run.tap(value => ZIO.foreachDiscard(sessionGrant(value))(remember))

  trait Job:
    def name: String
    def tool(approve: CardStepUp.Approve): Either[McpBuildError, ToolCall[Milestones & heddle.mcp.approval.StepUp.Env]]
    def route(approve: HttpStepUp.Approve): Routes[Milestones & heddle.mcp.approval.StepUp.Env, Response]

  final case class Dispatch(api: Api[Milestones], jobs: Chunk[Job] = Chunk.empty):
    def job[In, Out](endpoint: Endpoint[In, JobFailure, Out], mark: Boolean = true)(
        prepare: In => ZIO[Scope, JobFailure, Prepared[Out]]
    ): Dispatch =
      val bound = endpoint.implement(in => ZIO.scoped(prepare(in).flatMap(_.run)))
      val doc   = endpoint.doc
      val job   = new Job:
        val name = doc.toolName

        def tool(approve: CardStepUp.Approve) =
          ToolCall.bound(bound).map { normal =>
            val shape                                       = ToolShapes.error(doc)
            def failed(failure: JobFailure): CallToolResult =
              endpoint.errors.json(failure) match
                case Some(raw) => ToolCall.typedFailure(raw, shape)
                case None      => ToolCall.failed(endpoint.encodeErr(failure).status.text)

            CardStepUp.prepared(normal.tool, mark) { (args, headers, meta) =>
              OpArgs.request(doc, args, headers) match
                case Left(error)    => ZIO.succeed(ToolCall.failed(error.message))
                case Right(request) =>
                  ZIO.scoped {
                    bound
                      .input(request)
                      .foldZIO(
                        response => response.body.utf8.orElseSucceed(response.status.text).map(ToolCall.failed),
                        in =>
                          prepare(in).foldZIO(
                            failure => ZIO.succeed(failed(failure)),
                            ready =>
                              approve(ready.request, normal.tool.name, args, headers, meta).foldZIO(
                                ZIO.succeed(_),
                                remember =>
                                  ToolCall.runBound(
                                    new BoundOp(endpoint, (_: In) => ready.execute(remember), bound),
                                    args,
                                    headers,
                                    ToolShapes.output(doc),
                                    shape,
                                  ),
                              ),
                          ),
                      )
                  }
            }
          }

        def route(approve: HttpStepUp.Approve) =
          val early = McpStepUpAction.from(name).filterNot { action =>
            action == McpStepUpAction.Call || action == McpStepUpAction.Open || action == McpStepUpAction.Resume
          }
          Routes(
            Route.from(
              endpoint.method,
              endpoint.path,
              (_, request) =>
                ZIO.scoped {
                  for
                    canonical <- HttpStepUp.canonical(bound, request)
                    (args, checked) = canonical
                    _      <- ZIO.foreachDiscard(early)(action => approve(StepUpRequest(action), args, request.headers))
                    in     <- bound.input(checked)
                    ready  <- prepare(in).mapError(endpoint.encodeErr)
                    _      <- approve(ready.request, args, request.headers).when(early.isEmpty)
                    result <- ready.run.fold(endpoint.encodeErr, endpoint.encodeOut)
                  yield result
                },
            )
          )
      Dispatch(api.job(endpoint)(bound.run), jobs :+ job)
    end job
  end Dispatch

  def dispatch(
      terret: Terret,
      version: String,
      tools: ToolSurface,
      gh: Gh,
      access: GhAccess,
      aliases: AliasCatalog = AliasCatalog.empty,
  ): Dispatch =
    import McpStepUpAction as Action
    val reads = Api(TerretMcp.name, version, Some(TerretMcp.summary))
      .resource(list)(_ => listed(terret))
      .stream(follow)(followed(terret, _))
    GhJobs.attach(
      Dispatch(reads)
        .job(open)(prepareOpen(terret, _))
        .job(listSessions, mark = false)(_ =>
          ZIO.succeed(Prepared(StepUpRequest(Action.ListSessions, readOnly = true), listed(terret)))
        )
        .job(close)(job => forSession(terret, Action.Close, job.session)(session => closeSession(terret, session)))
        .job(run)(job =>
          forSession(terret, Action.Run, job.session)(session =>
            requireWork(session) *> terret.touch(session.id) *> runTurn(terret, session.id, job)
          )
        )
        .job(status, mark = false)(job =>
          forSession(terret, Action.Status, job.session) { session =>
            ZIO.succeed(StatusView(job.session, WireState.from(session.state)))
          }
        )
        .job(resume)(job => forSession(terret, Action.Resume, job.session)(session => replay(terret, session, job)))
        .job(exportLog, mark = false)(job => prepareExport(terret, job))
        .job(cancel, mark = false)(job =>
          forSession(terret, Action.Cancel, job.session)(session => stop(terret, session.id, job))
        )
        .job(find)(job => prepareFind(tools, job))
        .job(call)(prepareCall(tools, _))
        .job(inspect, mark = false)(_ =>
          ZIO.succeed(
            Prepared(
              StepUpRequest(Action.Inspect, readOnly = true),
              ZIO.succeed(Inspected.from(terret.capabilities)),
            )
          )
        )
        .job(modelsTool, mark = false)(_ => prepareModels(aliases))
        .job(upsertAlias, mark = false)(prepareSave(aliases, _))
        .job(deleteAlias, mark = false)(prepareDrop(aliases, _))
        .job(registerAlias, mark = false)(prepareRegister(aliases, _)),
      terret,
      gh,
      access,
    )

  private[mcp] def withSessionCard[R](mcp: Mcp[R]): Either[NonEmptyChunk[AppBuildError], Mcp[R]] =
    mcp.withApp(SessionCard.shed(open, cancel), SessionCard.document)

  private[mcp] def withModelsApp[R](mcp: Mcp[R]): Either[NonEmptyChunk[AppBuildError], Mcp[R]] =
    mcp.withApp(ModelsApp.shed(modelsTool, upsertAlias, deleteAlias), ModelsApp.document)

  private def prepareModels(aliases: AliasCatalog): ZIO[Any, JobFailure, Prepared[ModelCatalogView]] =
    ZIO.succeed(
      Prepared(StepUpRequest(McpStepUpAction.Models, readOnly = true), catalog(aliases.list.map(ModelListing.view)))
    )

  private def prepareSave(aliases: AliasCatalog, form: SaveModel): ZIO[Any, JobFailure, Prepared[ModelCatalogView]] =
    ZIO
      .fromEither(
        AliasForm.accept(form.alias, form.baseUrl, form.upstream, form.auth, form.authName, form.secret, form.worker)
      )
      .mapError(_ => JobFailure.CatalogRejected)
      .map { draft =>
        Prepared(
          StepUpRequest(McpStepUpAction.UpsertAlias),
          catalog(AliasForm.store(aliases, draft) *> aliases.list.map(ModelListing.view)),
        )
      }

  private def prepareRegister(
      aliases: AliasCatalog,
      form: RegisterAlias,
  ): ZIO[Any, JobFailure, Prepared[ModelCatalogView]] =
    val auth                                                      = form.auth.trim
    val command                                                   = form.command.trim
    val helper: Either[ProviderForm.Reject, Option[AuthProvider]] =
      if command.isEmpty then Right(None)
      else ProviderForm.accept(form.authName, command, form.args, form.tokenTtlSecs, form.timeoutSecs).map(Some(_))
    if auth == "secret" || (command.nonEmpty && auth != "provider") then ZIO.fail(JobFailure.CatalogRejected)
    else
      helper match
        case Left(_)        => ZIO.fail(JobFailure.CatalogRejected)
        case Right(written) =>
          AliasForm.accept(form.alias, form.baseUrl, form.upstream, auth, form.authName, "", form.worker) match
            case Left(_)      => ZIO.fail(JobFailure.CatalogRejected)
            case Right(draft) =>
              val recorded = written.fold(ZIO.unit)(aliases.upsertProvider)
              ZIO.succeed(
                Prepared(
                  StepUpRequest(McpStepUpAction.RegisterAlias),
                  catalog(recorded *> AliasForm.store(aliases, draft) *> aliases.list.map(ModelListing.view)),
                )
              )

  private def prepareDrop(aliases: AliasCatalog, form: DropModel): ZIO[Any, JobFailure, Prepared[ModelCatalogView]] =
    Alias.from(form.alias) match
      case Left(_)      => ZIO.fail(JobFailure.CatalogRejected)
      case Right(alias) =>
        ZIO.succeed(
          Prepared(
            StepUpRequest(McpStepUpAction.DeleteAlias),
            catalog(aliases.delete(alias) *> aliases.list.map(ModelListing.view)),
          )
        )

  private def catalog[A](effect: IO[CatalogFault, A]): IO[JobFailure, A] =
    effect.mapError {
      case CatalogFault.Unreadable => JobFailure.CatalogUnreadable
      case CatalogFault.Unwritable => JobFailure.CatalogUnwritable
      case CatalogFault.Malformed  => JobFailure.CatalogMalformed
      case CatalogFault.Rejected   => JobFailure.CatalogRejected
    }

  private[mcp] def fallible[In, Out](endpoint: Endpoint[In, Nothing, Out]): Endpoint[In, JobFailure, Out] =
    endpoint.outErrors[JobFailure](
      ErrorCase[JobFailure.WorkspaceDenied](Status.Forbidden),
      ErrorCase[JobFailure.WorkspaceInvalid](Status.BadRequest),
      ErrorCase[JobFailure.UnknownSession](Status.NotFound),
      ErrorCase[JobFailure.Busy](Status.Conflict),
      ErrorCase[JobFailure.EmptySession.type](Status.BadRequest),
      ErrorCase[JobFailure.BadCursor.type](Status.BadRequest),
      ErrorCase[JobFailure.BadLatest.type](Status.BadRequest),
      ErrorCase[JobFailure.Harness](Status.BadGateway),
      ErrorCase[JobFailure.UnknownModel](Status.BadRequest),
      ErrorCase[JobFailure.ModelsUnreadable](Status.BadGateway),
      ErrorCase[JobFailure.ModelsMalformed](Status.BadGateway),
      ErrorCase[JobFailure.EmptyQuery.type](Status.BadRequest),
      ErrorCase[JobFailure.BadLimit.type](Status.BadRequest),
      ErrorCase[JobFailure.NotCallable.type](Status.Forbidden),
      ErrorCase[JobFailure.NotGranted](Status.Forbidden),
      ErrorCase[JobFailure.UnknownServer](Status.NotFound),
      ErrorCase[JobFailure.BadArguments.type](Status.BadRequest),
      ErrorCase[JobFailure.BadTool.type](Status.BadRequest),
      ErrorCase[JobFailure.ToolUnavailable](Status.BadGateway),
      ErrorCase[JobFailure.GhDenied](Status.Forbidden),
      ErrorCase[JobFailure.GhRejected](Status.BadRequest),
      ErrorCase[JobFailure.GhFailed](Status.BadGateway),
      ErrorCase[JobFailure.GhUnavailable.type](Status.BadGateway),
      ErrorCase[JobFailure.GhTooLarge.type](Status.BadGateway),
      ErrorCase[JobFailure.WorktreeRefused](Status.BadRequest),
      ErrorCase[JobFailure.WorktreeFailed.type](Status.BadGateway),
      ErrorCase[JobFailure.WorktreePruneFailed.type](Status.BadGateway),
      ErrorCase[JobFailure.BadResume.type](Status.BadRequest),
      ErrorCase[JobFailure.Stopping.type](Status.ServiceUnavailable),
      ErrorCase[JobFailure.Closed](Status.Forbidden),
      ErrorCase[JobFailure.Retired](Status.Forbidden),
      ErrorCase[JobFailure.Revoked](Status.Forbidden),
      ErrorCase[JobFailure.SessionsUnreadable.type](Status.BadGateway),
      ErrorCase[JobFailure.SessionsUnwritable.type](Status.BadGateway),
      ErrorCase[JobFailure.SessionsMalformed.type](Status.BadGateway),
      ErrorCase[JobFailure.CatalogUnreadable.type](Status.BadGateway),
      ErrorCase[JobFailure.CatalogUnwritable.type](Status.BadGateway),
      ErrorCase[JobFailure.CatalogMalformed.type](Status.BadGateway),
      ErrorCase[JobFailure.CatalogRejected.type](Status.BadRequest),
    )

  private val openSummary =
    "Open a session on a workspace. The selected harness determines the available models. Omit model to use its default. " +
      "The result reports an explicit model when applied. " +
      "worktree is optional, with a branch and a base ref. Terret creates <repo>/<slug> under terret.worktreeRoot " +
      "and opens that worktree. main, master, and the default branch are refused. " +
      "To continue a stored session, set resume to its Terret session ID. The saved workspace and effective grants " +
      "apply, and continuation requires a compatible harness. " +
      "Hosts that support MCP Apps render a read-only session card from this result."

  private val open =
    fallible(Endpoint.post("sessions").in[OpenJob].out[Opened])
      .name("open")
      .summary(openSummary)
      .mcp("open")

  private val list =
    fallible(Endpoint.get("sessions").out[Chunk[ListedSession]])
      .name("list")
      .summary(
        "List the sessions this process holds. state is the turn. closure is set once the session is shut down, " +
          "revoked, or retired. origin is the workspace git origin when it can be read."
      )
      .hints(Hint.ReadOnly, Hint.Idempotent)

  private val listSessions =
    fallible(Endpoint.post("sessions" / "list").in[ListSessionsJob].out[Chunk[ListedSession]])
      .name("list_sessions")
      .summary(
        "List the sessions this process holds, with turn state, workspace, git origin, created time, " +
          "last-activity time, and closure. Status, export, and follow still read a closed session. " +
          "A running turn is not stale."
      )
      .hints(Hint.ReadOnly, Hint.Idempotent)
      .mcp("list_sessions")

  private val closeSummary =
    "End a session for good. Revoke its GitHub bearer and refuse later run, resume, and gh calls with Closed. " +
      "Status, export, and follow stay readable. Closing a session that is already closed succeeds."

  private val close =
    fallible(Endpoint.post("sessions" / "close").in[CloseJob].out[ClosedView])
      .name("close")
      .summary(closeSummary)
      .hints(Hint.Destructive, Hint.Idempotent)
      .mcp("close")

  private val runSummary =
    "Accept a prompt and start the turn. Returns when the turn is running, not when it finishes. " +
      "The turn keeps going if this call is cancelled. A settled session accepts another run. " +
      "Poll status until the turn is Settled, then export for the log. cancel stops the turn. " +
      "close ends the session with Closed. Idle retirement ends it with Retired."

  private val run =
    fallible(Endpoint.post("sessions" / "run").in[RunJob].out[RunAccepted])
      .name("run")
      .summary(runSummary)
      .mcp("run")

  private val status =
    fallible(Endpoint.post("sessions" / "status").in[SessionJob].out[StatusView])
      .name("status")
      .summary("Return the session state, including the outcome once the turn has settled.")
      .hints(Hint.ReadOnly, Hint.Idempotent)
      .mcp("status")

  private val resume =
    fallible(Endpoint.post("sessions" / "resume").in[SessionJob].out[Log])
      .name("resume")
      .summary("Replay the retained log. A compatible harness may restore saved history when the log is empty.")
      .mcp("resume")

  private val exportSummary =
    "Return the retained log. after is exclusive and is applied first. milestones keeps only milestone events. " +
      "latest keeps the newest N of that selection. cursor is the tail of the whole log, even when the selection is shorter. " +
      "state is the session state."

  private val exportLog =
    fallible(Endpoint.post("sessions" / "export").in[ExportJob].out[Log])
      .name("export")
      .summary(exportSummary)
      .hints(Hint.ReadOnly)
      .mcp("export")

  private val followSummary =
    "Stream the retained log from the start, or strictly after an index. The SSE id is that index. " +
      "Last-Event-ID and after are exclusive, and Last-Event-ID wins when both are set. " +
      "Dropping the stream does not stop the turn."

  private val follow =
    fallible(
      Endpoint
        .get("sessions" / string("session") / "events")
        .query[Option[Long]]("after")
        .header[Option[Long]]("Last-Event-ID")
    )
      .name("follow")
      .summary(followSummary)
      .stream[WireEvent]

  private val cancel =
    fallible(Endpoint.post("sessions" / "cancel").in[SessionJob].out[Stopped])
      .name("cancel")
      .summary("Cancel the open turn")
      .hints(Hint.Destructive, Hint.Idempotent)
      .mcp("cancel")

  private val inspectSummary =
    "Read the harness adapter's capabilities. The input is empty. There is no session. The call changes nothing."

  private val inspect =
    fallible(Endpoint.post("inspect").in[InspectJob].out[Inspected])
      .name("inspect")
      .summary(inspectSummary)
      .hints(Hint.ReadOnly, Hint.Idempotent)
      .mcp("inspect")

  private val modelsTool =
    fallible(Endpoint.post("models").in[ModelQuery].out[ModelCatalogView])
      .name("models")
      .summary(
        "List configured aliases and the picker names derived from each one. The secret a row names is not included. " +
          "Hosts that support MCP Apps render the models editor from this result."
      )
      .hints(Hint.ReadOnly, Hint.Idempotent)
      .mcp("models")

  private val upsertAlias =
    fallible(Endpoint.post("models" / "upsert").in[SaveModel].out[ModelCatalogView])
      .name("upsert_alias")
      .summary(
        "Save an alias. The model cannot call this. It does not ask for a passkey. " +
          "A secret is stored only when auth is secret and a secret is sent. The result does not include it."
      )
      .mcp("upsert_alias")

  private val deleteAlias =
    fallible(Endpoint.post("models" / "delete").in[DropModel].out[ModelCatalogView])
      .name("delete_alias")
      .summary(
        "Delete an alias. The credential it named stays. The model cannot call this, and it does not ask for a passkey."
      )
      .hints(Hint.Destructive, Hint.Idempotent)
      .mcp("delete_alias")

  private val registerAlias =
    fallible(Endpoint.post("models" / "register").in[RegisterAlias].out[ModelCatalogView])
      .name("register_alias")
      .summary(
        "Register an alias. When auth is provider and command is an absolute path, also record that token command. " +
          "This call stores no secret. auth is none, env, or provider. " +
          "An empty command reuses a provider that already exists and does not change it. " +
          "args are the command's argv. timeoutSecs defaults to 300 and is at most 600. " +
          "The result lists picker names and does not include a secret. It does not ask for a passkey."
      )
      .hints(Hint.Idempotent)
      .mcp("register_alias")

  private val findSummary =
    "Search the indexed MCP tools. Hits are only tools the grant allows and .mcp.json defines. " +
      "withheld names a few stronger matches that were refused, and how to enable them. " +
      "An empty terret.mcp grant returns no hits and hint NoGrants."

  private val find =
    fallible(Endpoint.post("find").in[FindJob].out[Found])
      .name("find")
      .summary(findSummary)
      .hints(Hint.ReadOnly)
      .mcp("find")

  private val callSummary =
    "Call one MCP tool. arguments is a JSON object as text. A tool with no server is NotCallable. " +
      "A missing grant is NotGranted. A granted server that .mcp.json does not define is UnknownServer."

  private val call =
    fallible(Endpoint.post("call").in[CallJob].out[Called])
      .name("call")
      .summary(callSummary)
      .mcp("call")

  private def prepareFind(tools: ToolSurface, job: FindJob): IO[JobFailure, Prepared[Found]] =
    tools
      .prepareFind(job.query, job.k)
      .mapBoth(
        JobFailure.fromFind,
        target =>
          Prepared(
            StepUpRequest(
              McpStepUpAction.Find,
              target.root.map(_.path),
              readOnly = target.readOnly,
              definition = target.definition,
            ),
            target.run.mapBoth(JobFailure.fromFind, shown),
          ),
      )

  private def prepareCall(tools: ToolSurface, job: CallJob): IO[JobFailure, Prepared[Called]] =
    for
      _      <- arguments(job.arguments)
      target <- tools.prepareCall(job.server, job.tool, job.arguments).mapError(JobFailure.fromCall)
    yield Prepared(
      StepUpRequest(
        McpStepUpAction.Call,
        workspace = target.root.map(_.path),
        readOnly = target.pinnedDefinition && target.definition.nonEmpty,
        call = Some(ReadOnlyCall(target.server, target.tool)),
        definition = target.definition,
      ),
      target.run.mapBoth(JobFailure.fromCall, Called(_)),
    )

  private def arguments(raw: String): IO[JobFailure, Unit] =
    raw.fromJson[Json] match
      case Right(_: Json.Obj) => ZIO.unit
      case _                  => ZIO.fail(JobFailure.BadArguments)

  private def shown(result: FindResult): Found =
    Found(
      result.hits.collect { case ToolRef(Some(server), tool, description) =>
        FoundTool(server.value, tool.value, description)
      },
      result.withheld.map(row => WithheldTool(row.server.value, row.tool.value, shownEnable(row.enable))),
      result.hint.map { case FindHint.NoGrants => WireHint.NoGrants },
    )

  private def shownEnable(enable: Enable): WireEnable =
    enable match
      case Enable.AddGrant(entry)      => WireEnable.AddGrant(entry)
      case Enable.DefineServer(server) => WireEnable.DefineServer(server.value)

  private def listed(terret: Terret): UIO[Chunk[ListedSession]] =
    terret.list.flatMap { sessions =>
      ZIO.foreach(sessions) { session =>
        WorkspaceOrigin.slug(session.workspace.path).map { origin =>
          ListedSession(
            session.id.value,
            WireState.from(session.state),
            session.workspace.path.toString,
            origin,
            session.createdAt.toString,
            session.activeAt.toString,
            session.closure.map(WireClosure.from),
          )
        }
      }
    }

  private def prepareOpen(terret: Terret, job: OpenJob): IO[JobFailure, Prepared[Opened]] =
    job.resume match
      case Some(raw) =>
        for
          id      <- ZIO.fromEither(SessionId.from(raw.trim)).orElseFail(JobFailure.BadResume)
          session <- terret.inspect(id).mapError(resumeFailure)
          _       <- requireWork(session)
        yield openPrepared(
          StepUpRequest(
            McpStepUpAction.Open,
            workspace = Some(session.workspace.path),
            session = Some(id),
            permissions = session.effective.allow,
          ),
          terret.resumeAuthorized(id, session).mapError(resumeFailure),
        )
      case None =>
        workspaceOf(job.workspace).map { workspace =>
          val allow   = job.allow.toSet
          val request = StepUpRequest(
            McpStepUpAction.Open,
            workspace = Some(workspace.path),
            readOnly = allow == Set(Permission.ReadWorkspace) && job.worktree.isEmpty,
            permissions = allow,
          )
          val run = terret.open(workspace, Ceiling(allow), job.model, worktree = job.worktree.map(asked))
          openPrepared(request, run.mapError(JobFailure.from))
        }

  private def resumeFailure(error: TerretError): JobFailure =
    error match
      case TerretError.UnknownSession(_) => JobFailure.BadResume
      case other                         => JobFailure.from(other)

  private def openPrepared(
      request: StepUpRequest,
      run: IO[JobFailure, Session],
  ): Prepared[Opened] =
    Prepared(
      request,
      run.map { session =>
        Opened(
          session.id.value,
          named(session.effective.allow),
          named(session.dropped),
          WireState.from(session.state),
          session.model.map(_.value),
          Some(session.workspace.path.toString),
        )
      },
      opened => SessionId.from(opened.session).toOption,
    )

  def forSession[Out](terret: Terret, action: McpStepUpAction, raw: String, readOnly: Boolean = false)(
      run: Session => ZIO[Milestones, JobFailure, Out]
  ): ZIO[Scope, JobFailure, Prepared[Out]] =
    for
      id      <- sessionOf(raw)
      session <- terret.inspect(id).mapError(JobFailure.from)
    yield Prepared(
      StepUpRequest(action, Some(session.workspace.path), Some(id), readOnly, permissions = session.effective.allow),
      ZIO.scoped {
        terret.lease(id).mapError(JobFailure.from).flatMap { current =>
          if current.sameAdmission(session) then run(current)
          else ZIO.fail(JobFailure.UnknownSession(id.value))
        }
      },
      (_: Out) => Option.when(action == McpStepUpAction.Run)(id),
    )

  private def asked(request: OpenWorktree): WorktreeRequest =
    WorktreeRequest(request.branch, request.base)

  val removeWorktreeSummary: String =
    "Remove an idle linked checkout under terret.worktreeRoot. Use the original repository and the exact " +
      "workspace returned by open. Git files and changes in that checkout are deleted, force is required for a " +
      "dirty checkout, and the branch is retained. Sessions on the removed checkout are retired."

  def removeWorktree(terret: Terret, job: RemoveWorktreeJob): IO[JobFailure, RemovedWorktree] =
    val policy = if job.force.contains(true) then WorktreeRemoval.Force else WorktreeRemoval.CleanOnly
    for
      repository <- workspaceOf(job.repository)
      workspace  <- workspaceOf(job.workspace)
      removed    <- terret.removeWorktree(repository, workspace, policy).mapError(JobFailure.from)
    yield RemovedWorktree(removed.toString)

  private def runTurn(terret: Terret, id: SessionId, job: RunJob): IO[JobFailure, RunAccepted] =
    terret
      .start(id, Prompt(job.prompt))
      .mapBoth(JobFailure.from, session => RunAccepted(job.session, WireState.from(session.state)))

  private def replay(terret: Terret, expected: Session, job: SessionJob): IO[JobFailure, Log] =
    val id = expected.id
    for
      _       <- requireWork(expected)
      _       <- terret.touch(id)
      _       <- terret.resumeAuthorized(id, expected).mapError(JobFailure.from)
      _       <- terret.resume(id).runDrain.mapError(JobFailure.from)
      session <- terret.status(id).mapError(JobFailure.from)
      page    <- terret.page(id, None).mapError(JobFailure.from)
    yield Log(
      job.session,
      page.events.map(entry => WireEvent.from(entry.event)),
      page.cursor,
      WireState.from(session.state),
    )

  private def prepareExport(terret: Terret, job: ExportJob): ZIO[Scope, JobFailure, Prepared[Log]] =
    bounded(job.after) *> positive(job.latest) *>
      forSession(terret, McpStepUpAction.Export, job.session)(session => exported(terret, session.id, job))

  private def exported(terret: Terret, id: SessionId, job: ExportJob): ZIO[Milestones, JobFailure, Log] =
    for
      // Settled is published after the terminal entry. Read state first so a Settled cursor includes that entry.
      session <- terret.status(id).mapError(JobFailure.from)
      page    <- terret.page(id, job.after).mapError(JobFailure.from)
      kept    <- select(page.events, job.milestones.contains(true), job.latest)
    yield Log(
      job.session,
      kept.map(entry => WireEvent.from(entry.event)),
      page.cursor,
      WireState.from(session.state),
    )

  private def followed(
      terret: Terret,
      in: (String, Option[Long], Option[Long]),
  ): IO[JobFailure, ZStream[Any, JobFailure, Observed[WireEvent]]] =
    val (raw, after, last) = in
    val cursor             = last.orElse(after)
    for
      _  <- bounded(cursor)
      id <- sessionOf(raw)
      _  <- terret.status(id).mapError(JobFailure.from)
    yield terret
      .follow(id, cursor)
      .mapError(JobFailure.from)
      .mapAccum(ActivityMemory.empty) { (memory, entry) =>
        val (next, notes) = Activity.step(memory, entry.event)
        val placed        = Activity.place(entry.index, entry.turn, entry.at, notes)
        val frames        = liveFrames(entry, notes, placed).map(wire => Observed(SseField.of(entry.index), wire))
        (next, frames)
      }
      .flatMap(ZStream.fromChunk)

  private def bounded(after: Option[Long]): IO[JobFailure, Unit] =
    after match
      case Some(n) if n < 0 => ZIO.fail(JobFailure.BadCursor)
      case _                => ZIO.unit

  private def positive(latest: Option[Int]): IO[JobFailure, Unit] =
    latest match
      case Some(n) if n < 1 => ZIO.fail(JobFailure.BadLatest)
      case _                => ZIO.unit

  private def select(
      entries: Chunk[Entry],
      milestones: Boolean,
      latest: Option[Int],
  ): ZIO[Milestones, Nothing, Chunk[Entry]] =
    if !milestones then ZIO.succeed(Milestones.latest(entries, latest))
    else
      ZIO.serviceWithZIO[Milestones] { service =>
        def matches(entry: Entry): UIO[Boolean] = service.classify(entry.event).map(_.nonEmpty)

        latest match
          case None        => ZStream.fromChunk(entries).filterZIO(matches).runCollect
          case Some(limit) =>
            val entryAt = entries.lift
            ZStream
              .unfold(entries.length - 1)(index => entryAt(index).map(entry => (entry, index - 1)))
              .filterZIO(matches)
              .take(limit.toLong)
              .runCollect
              .map(_.reverse)
      }

  private def liveFrames(
      entry: Entry,
      notes: Chunk[ActivityNote],
      placed: Chunk[ActivityEvent],
  ): Chunk[WireEvent] =
    val log = entry.event match
      case updated: Event.ToolUpdated =>
        Activity.wireUpdate(updated, notes).fold(Chunk.empty[WireEvent])(event => Chunk(WireEvent.from(event)))
      case other => Chunk(WireEvent.from(other))
    log ++ placed.map(WireEvent.activity)

  private def stop(terret: Terret, id: SessionId, job: SessionJob): IO[JobFailure, Stopped] =
    terret.cancel(id).mapError(JobFailure.from).as(Stopped(job.session))

  private def closeSession(terret: Terret, session: Session): IO[JobFailure, ClosedView] =
    terret.close(session.id).mapError(JobFailure.from).map { (closed, closure) =>
      ClosedView(closed.id.value, WireClosure.from(closure))
    }

  /** New work is admitted for an open, running, or settled turn. Only a real closure refuses it. */
  private[mcp] def requireWork(session: Session): IO[JobFailure, Unit] =
    session.closure match
      case None                          => ZIO.unit
      case Some(SessionClosure.Revoked)  => ZIO.fail(JobFailure.Revoked(session.id.value))
      case Some(SessionClosure.Shutdown) => ZIO.fail(JobFailure.Closed(session.id.value))
      case Some(SessionClosure.Retired)  => ZIO.fail(JobFailure.Retired(session.id.value))

  private[mcp] def sessionOf(raw: String): IO[JobFailure, SessionId] =
    ZIO.fromEither(SessionId.from(raw)).mapError { case SessionIdError.Empty =>
      JobFailure.EmptySession
    }

  private def workspaceOf(raw: String): IO[JobFailure, Workspace] =
    ZIO.fromEither(Workspace.from(raw)).mapError(error => JobFailure.WorkspaceInvalid(WorkspaceProblem.from(error)))

  private def named(allow: Set[Permission]): Chunk[Permission] =
    Chunk.fromIterable(Permission.values).filter(allow.contains)
end Jobs
