package terret.app.watch

import heddle.http.{Body, Form, MediaType, Method, Request, Response, Status}
import heddle.route.{Handler, PathDsl, Routes}
import heddle.sse.Sse
import terret.Terret
import terret.app.{AuthLog, AuthReason}
import terret.catalog.{Alias, AliasCatalog, AliasForm, AliasRecords, Resolution}
import terret.mcp.{McpApprovalQueue, ModelListing}
import terret.model.ModelCatalog
import terret.session.SessionId
import terret.workspace.Workspace
import zio.durationInt
import zio.stream.ZStream
import zio.{Chunk, ZIO}

/** Watch routes. Reads are GET. `run`, `cancel`, `resume`, `open`, and the queue edits are POST. */
object WatchRoutes:
  def routes(
      terret: Terret,
      streams: WatchStreams,
      steer: Steer,
      csrf: CsrfTokens,
      enrollment: ZIO[Any, Nothing, EnrollmentState] = ZIO.succeed(EnrollmentState.Disabled),
      approvals: Option[McpApprovalQueue] = None,
      aliases: AliasCatalog = AliasCatalog.empty,
      catalog: ModelCatalog = ModelCatalog.empty,
      aws: ModelDiscovery.AwsRun = ModelDiscovery.AwsRun.live,
      bedrockConfig: ZIO[Any, Nothing, String] = ModelDiscovery.AwsRun.configText,
      loads: ModelLoads = ModelLoads.ignore,
      workspaces: Chunk[Workspace] = Chunk.empty,
  ): Routes[AuthLog & WatchViewer, Nothing] =
    import PathDsl.*
    import heddle.route.string
    assets ++ Routes(
      Method.GET / "watch" -> Handler.fromFunctionZIO(request =>
        identified {
          enrollment.flatMap(state =>
            page(
              terret,
              steer,
              csrf,
              state,
              approvals,
              aliases,
              catalog,
              None,
              request,
              aws,
              bedrockConfig,
              loads,
              workspaces,
            )
          )
        }
      ),
      Method.POST / "watch" / "open" -> Handler.fromFunctionZIO(request =>
        identified { open(steer, csrf, request, aliases) }
      ),
      Method.POST / "watch" / "models" -> Handler.fromFunctionZIO(request =>
        identified { saveAlias(aliases, csrf, request) }
      ),
      Method.POST / "watch" / "models" / "login" -> Handler.fromFunctionZIO(request =>
        identified { login(aliases, csrf, request, aws, bedrockConfig, loads) }
      ),
      Method.POST / "watch" / "models" / "delete" -> Handler.fromFunctionZIO(request =>
        identified { deleteAlias(aliases, csrf, request) }
      ),
      Method.GET / "watch" / "models" / "catalog" -> Handler.fromFunctionZIO(request =>
        identified { modelBody(request, loads.catalog) }
      ),
      Method.GET / "watch" / "models" / "access" -> Handler.fromFunctionZIO(request =>
        identified { modelBody(request, loads.access) }
      ),
      (Method.GET / "watch" / string("id")).handle((id, request) =>
        identified {
          enrollment.flatMap(state =>
            page(
              terret,
              steer,
              csrf,
              state,
              approvals,
              aliases,
              catalog,
              Some(id),
              request,
              aws,
              bedrockConfig,
              loads,
              workspaces,
            )
          )
        }
      ),
      (Method.GET / "watch" / string("id") / "events").handle((id, request) =>
        identified { events(terret, streams, id, request) }
      ),
      (Method.POST / "watch" / string("id") / "run").handle((id, request) =>
        identified { run(steer, csrf, id, request) }
      ),
      (Method.POST / "watch" / string("id") / "cancel").handle((id, request) =>
        identified { cancel(steer, csrf, id, request) }
      ),
      (Method.POST / "watch" / string("id") / "delete").handle((id, request) =>
        identified { deleteSession(steer, csrf, id, request) }
      ),
      (Method.POST / "watch" / string("id") / "resume").handle((id, request) =>
        identified { resume(steer, csrf, id, request) }
      ),
      (Method.POST / "watch" / string("id") / "queue" / string("item")).handle((id, item, request) =>
        identified { save(steer, csrf, id, item, request) }
      ),
      (Method.POST / "watch" / string("id") / "queue" / string("item") / "drop").handle((id, item, request) =>
        identified { drop(steer, csrf, id, item, request) }
      ),
    )

  private[app] def assets: Routes[Any, Nothing] =
    import PathDsl.*
    Routes(
      Method.GET / "watch.js"  -> Handler.succeed(script),
      Method.GET / "watch.css" -> Handler.succeed(style),
    )

  private[watch] def identified[R](
      run: WatchViewer ?=> ZIO[R, Nothing, Response]
  ): ZIO[R & WatchViewer, Nothing, Response] =
    ZIO.serviceWithZIO[WatchViewer](who => run(using who))

  private def page(
      terret: Terret,
      steer: Steer,
      csrf: CsrfTokens,
      enrollment: EnrollmentState,
      approvals: Option[McpApprovalQueue],
      aliases: AliasCatalog,
      catalog: ModelCatalog,
      id: Option[String],
      request: Request,
      aws: ModelDiscovery.AwsRun,
      bedrockConfig: ZIO[Any, Nothing, String],
      loads: ModelLoads,
      workspaces: Chunk[Workspace],
  )(using WatchViewer): ZIO[AuthLog, Nothing, Response] =
    WatchQuery.parse(request.query) match
      case Left(_)      => ZIO.succeed(WatchSecurity.seal(WatchSecurity.badQuery, hsts = true))
      case Right(query) =>
        id match
          case None =>
            render(
              terret,
              csrf,
              enrollment,
              approvals,
              aliases,
              catalog,
              None,
              Chunk.empty,
              None,
              query,
              Chunk.empty,
              aws,
              bedrockConfig,
              loads,
              workspaces,
            )
          case Some(raw) =>
            SessionId.from(raw) match
              case Left(_)        => deny(request)
              case Right(session) =>
                terret
                  .status(session)
                  .foldZIO(
                    _ => deny(request),
                    _ =>
                      terret
                        .page(session, None)
                        .foldZIO(
                          _ => deny(request),
                          found =>
                            val rows   = WatchFeed.shape(found.events, query)
                            val stream = Some(WatchQuery.events(raw, query, found.cursor))
                            steer.queue(session).flatMap { queue =>
                              render(
                                terret,
                                csrf,
                                enrollment,
                                approvals,
                                aliases,
                                catalog,
                                Some(raw),
                                rows,
                                stream,
                                query,
                                queue,
                                aws,
                                bedrockConfig,
                                loads,
                                workspaces,
                              )
                            },
                        ),
                  )

  private def render(
      terret: Terret,
      csrf: CsrfTokens,
      enrollment: EnrollmentState,
      approvals: Option[McpApprovalQueue],
      aliases: AliasCatalog,
      catalog: ModelCatalog,
      selected: Option[String],
      feedRows: Chunk[WatchRow],
      stream: Option[String],
      query: WatchQuery,
      queue: Chunk[Queued],
      aws: ModelDiscovery.AwsRun,
      bedrockConfig: ZIO[Any, Nothing, String],
      loads: ModelLoads,
      workspaces: Chunk[Workspace],
  )(using who: WatchViewer): ZIO[Any, Nothing, Response] =
    for
      nonce   <- Nonce.next
      token   <- csrf.issue(summon[WatchViewer].id)
      rows    <- WatchPage.listed(terret)
      pending <- ZIO.foreach(approvals.filter(_ => who.signedIn))(_.snapshot)
      listed  <- aliases.list.either
      models = listed.fold(_ => Chunk.empty, found => ModelListing.view(found).aliases)
      note   = listed.fold(_ => Some("catalog unreadable"), _ => None)
      choices <-
        if query.view == WatchView.Sessions then ModelDiscovery.sessionModels(catalog)
        else ZIO.succeed(Chunk.empty)
      places <-
        if query.view == WatchView.Sessions then WorkspaceChoices.list(workspaces)
        else ZIO.succeed(Chunk.empty)
      editor <-
        if query.view != WatchView.Models then ZIO.succeed(ModelForm.empty)
        else if query.source != ModelSource.Bedrock || !loads.live then
          ModelDiscovery.form(aliases, query, aws, bedrockConfig)
        else
          ModelDiscovery.shell(aliases, query, bedrockConfig).tap { shell =>
            val key = for
              profile <- BedrockGrant.token(shell.profile).toOption
              region  <- BedrockGrant.token(shell.region).toOption
            yield ModelLoads.Key(profile, region)
            ZIO.foreachDiscard(key.filter(_ => shell.loading)) { chosen =>
              loads.offer(chosen)(ModelDiscovery.stage(aliases, query, aws, bedrockConfig))
            }
          }
      body <- WatchPage.render(
        rows,
        selected,
        feedRows,
        query,
        stream,
        token,
        queue,
        enrollment,
        showLogout = who match
          case WatchViewer.Session(_)                           => true
          case WatchViewer.Access(_) | WatchViewer.Bootstrap(_) => false,
        approvals = pending,
        models = models,
        catalogNote = note,
        sessionModels = choices,
        form = editor,
        workspaces = places,
      )
    yield WatchSecurity.seal(WatchSecurity.html(WatchPage.document(body, nonce, query), nonce), hsts = true)

  private def saveAlias(aliases: AliasCatalog, csrf: CsrfTokens, request: Request)(using
      WatchViewer
  ): ZIO[AuthLog, Nothing, Response] =
    mutate(csrf, request) { form =>
      val named = text(form, "alias")
      val model = text(form, "upstream")
      AliasForm.accept(
        if named.nonEmpty then named else ModelLists.slug(model),
        postedBase(form),
        text(form, "upstream"),
        text(form, "auth"),
        text(form, "authName"),
        text(form, "secret"),
        text(form, "worker"),
      ) match
        case Left(_)      => ZIO.succeed(seal(WatchSecurity.notice("alias was not saved", Status.BadRequest)))
        case Right(draft) =>
          AliasRecords
            .store(aliases, draft)
            .foldZIO(
              _ => ZIO.succeed(seal(WatchSecurity.notice("alias was not saved", Status.BadRequest))),
              _ => ZIO.succeed(modelsBack(form)),
            )
    }

  private def login(
      aliases: AliasCatalog,
      csrf: CsrfTokens,
      request: Request,
      aws: ModelDiscovery.AwsRun,
      bedrockConfig: ZIO[Any, Nothing, String],
      loads: ModelLoads,
  )(using WatchViewer): ZIO[AuthLog, Nothing, Response] =
    mutate(csrf, request) { form =>
      aliases.providers.orElseSucceed(Chunk.empty).flatMap { held =>
        ModelDiscovery.signIn(text(form, "profile"), text(form, "region"), held, aliases, aws, bedrockConfig).flatMap {
          case Left(_)  => ZIO.succeed(seal(WatchSecurity.notice(BedrockGrant.LoginFailed, Status.BadGateway)))
          case Right(_) => loads.forget(text(form, "profile")).as(modelsBack(form))
        }
      }
    }

  private def deleteAlias(aliases: AliasCatalog, csrf: CsrfTokens, request: Request)(using
      WatchViewer
  ): ZIO[AuthLog, Nothing, Response] =
    mutate(csrf, request) { form =>
      Alias.from(text(form, "alias")) match
        case Left(_)      => ZIO.succeed(seal(WatchSecurity.notice("alias was not deleted", Status.BadRequest)))
        case Right(alias) =>
          aliases
            .delete(alias)
            .foldZIO(
              _ => ZIO.succeed(seal(WatchSecurity.notice("alias was not deleted", Status.BadRequest))),
              _ => ZIO.succeed(modelsBack(form)),
            )
    }

  private def modelBody(
      request: Request,
      read: ModelLoads.Key => ZIO[Any, Nothing, Option[ModelForm]],
  ): ZIO[Any, Nothing, Response] =
    val found = for
      profile <- request.query.get("profile").flatMap(raw => BedrockGrant.token(raw).toOption)
      region  <- request.query.get("region").flatMap(raw => BedrockGrant.token(raw).toOption)
    yield ModelLoads.Key(profile, region)
    found match
      case None =>
        ZIO.succeed(WatchSecurity.seal(WatchSecurity.badQuery, hsts = true))
      case Some(key) =>
        read(key).map {
          case None =>
            WatchSecurity.seal(
              Response(Status.Ok)
                .withBody(
                  Body.text(
                    """{"models":[],"regions":[],"role":"","session":"SignedOut","note":"","unavailable":"the model list is not ready","checking":false}""",
                    MediaType.Json,
                  )
                )
                .withHeader("Cache-Control", "no-store"),
              hsts = true,
            )
          case Some(form) =>
            WatchSecurity.seal(
              Response(Status.Ok)
                .withBody(Body.text(ModelLoads.body(form), MediaType.Json))
                .withHeader("Cache-Control", "no-store"),
              hsts = true,
            )
        }

  private def postedBase(form: Form): String =
    if text(form, "source") == ModelSource.Bedrock.wire then
      BedrockGrant.saveBase(text(form, "upstream"), text(form, "region")).getOrElse("")
    else text(form, "baseUrl")

  private def text(form: Form, name: String): String =
    form.get(name).getOrElse("")

  private def open(steer: Steer, csrf: CsrfTokens, request: Request, aliases: AliasCatalog)(using
      WatchViewer
  ): ZIO[AuthLog, Nothing, Response] =
    mutate(csrf, request) { form =>
      WatchForm.open(form) match
        case Left(error) => ZIO.succeed(seal(failed(error)))
        case Right(spec) =>
          steer
            .open(spec, summon[WatchViewer].id)
            .foldZIO(
              error => modelRefusal(aliases, request, error),
              session => ZIO.succeed(back(Some(session.id.value), WatchForm.keys(form))),
            )
    }

  private def run(steer: Steer, csrf: CsrfTokens, raw: String, request: Request)(using
      WatchViewer
  ): ZIO[AuthLog, Nothing, Response] =
    mutate(csrf, request) { form =>
      known(raw, request) { id =>
        WatchForm.prompt(form) match
          case Left(error) => ZIO.succeed(seal(failed(error)))
          case Right(text) =>
            val who = summon[WatchViewer].id
            val act =
              if form.get("mode").contains("stop") then steer.stopAndSend(id, text, who)
              else steer.send(id, text, who)
            act.foldZIO(
              error => refused(request, error),
              _ => ZIO.succeed(back(Some(raw), WatchForm.keys(form))),
            )
      }
    }

  private def cancel(steer: Steer, csrf: CsrfTokens, raw: String, request: Request)(using
      WatchViewer
  ): ZIO[AuthLog, Nothing, Response] =
    mutate(csrf, request) { form =>
      known(raw, request) { id =>
        steer
          .cancel(id, summon[WatchViewer].id)
          .foldZIO(
            error => refused(request, error),
            _ => ZIO.succeed(back(Some(raw), WatchForm.keys(form))),
          )
      }
    }

  private def deleteSession(steer: Steer, csrf: CsrfTokens, raw: String, request: Request)(using
      WatchViewer
  ): ZIO[AuthLog, Nothing, Response] =
    mutate(csrf, request) { form =>
      known(raw, request) { id =>
        steer
          .discard(id, summon[WatchViewer].id)
          .foldZIO(
            error => refused(request, error),
            _ => ZIO.succeed(back(None, WatchForm.keys(form))),
          )
      }
    }

  private def resume(steer: Steer, csrf: CsrfTokens, raw: String, request: Request)(using
      WatchViewer
  ): ZIO[AuthLog, Nothing, Response] =
    mutate(csrf, request) { form =>
      known(raw, request) { id =>
        steer
          .resume(id, summon[WatchViewer].id)
          .foldZIO(
            error => refused(request, error),
            _ => ZIO.succeed(back(Some(raw), WatchForm.keys(form))),
          )
      }
    }

  private def save(
      steer: Steer,
      csrf: CsrfTokens,
      raw: String,
      item: String,
      request: Request,
  )(using WatchViewer): ZIO[AuthLog, Nothing, Response] =
    mutate(csrf, request) { form =>
      known(raw, request) { id =>
        WatchForm.prompt(form) match
          case Left(error) => ZIO.succeed(seal(failed(error)))
          case Right(text) =>
            steer
              .edit(id, item, text, summon[WatchViewer].id)
              .foldZIO(
                error => refused(request, error),
                _ => ZIO.succeed(back(Some(raw), WatchForm.keys(form))),
              )
      }
    }

  private def drop(
      steer: Steer,
      csrf: CsrfTokens,
      raw: String,
      item: String,
      request: Request,
  )(using WatchViewer): ZIO[AuthLog, Nothing, Response] =
    mutate(csrf, request) { form =>
      known(raw, request) { id =>
        steer
          .drop(id, item, summon[WatchViewer].id)
          .foldZIO(
            error => refused(request, error),
            _ => ZIO.succeed(back(Some(raw), WatchForm.keys(form))),
          )
      }
    }

  /** Cross-site and content type first, then the synchronizer token. A missing token is the same denial as a bad
    * session.
    */
  private[watch] def mutate[R](csrf: CsrfTokens, request: Request)(
      use: Form => ZIO[R, Nothing, Response]
  )(using WatchViewer): ZIO[R & AuthLog, Nothing, Response] =
    WatchSecurity.screen(request) match
      case Some(refused) => ZIO.succeed(seal(refused))
      case None          =>
        request.body.asForm.foldZIO(
          _ => ZIO.succeed(seal(WatchSecurity.badQuery)),
          form =>
            csrf.accept(summon[WatchViewer].id, tokenOf(request, form)).flatMap {
              case false => deny(request)
              case true  => use(form)
            },
        )

  private def known(raw: String, request: Request)(
      use: SessionId => ZIO[AuthLog, Nothing, Response]
  )(using WatchViewer): ZIO[AuthLog, Nothing, Response] =
    SessionId.from(raw) match
      case Left(_)        => deny(request)
      case Right(session) => use(session)

  private def refused(request: Request, error: SteerError)(using WatchViewer): ZIO[AuthLog, Nothing, Response] =
    error match
      case SteerError.Unknown(_) => deny(request)
      case other                 => ZIO.succeed(seal(failed(other)))

  private def modelRefusal(aliases: AliasCatalog, request: Request, error: SteerError)(using
      WatchViewer
  ): ZIO[AuthLog, Nothing, Response] =
    error match
      case SteerError.Model(name, _) =>
        aliases.resolve(name).orElseSucceed(Resolution.Unknown).map { resolution =>
          seal(WatchSecurity.notice(modelWords(name, resolution), Status.BadRequest))
        }
      case other => refused(request, other)

  private def modelWords(name: String, resolution: Resolution): String =
    resolution match
      case Resolution.Found(_, _) =>
        s"$name is a saved alias. A session model is a harness model key. Leave the field empty for the harness default."
      case Resolution.Unknown | Resolution.IllFormed =>
        s"$name is not a model key this harness opens"

  private def failed(error: SteerError): Response =
    error match
      case SteerError.Unknown(_)     => WatchSecurity.denied
      case SteerError.Busy(_)        => WatchSecurity.notice("busy", Status.Conflict)
      case SteerError.EmptyPrompt    => WatchSecurity.notice("empty prompt", Status.BadRequest)
      case SteerError.Oversize       => WatchSecurity.notice("bad prompt", Status.BadRequest)
      case SteerError.UnknownItem(_) => WatchSecurity.notice("unknown item", Status.BadRequest)
      case SteerError.Workspace(_)   => WatchSecurity.notice("bad workspace", Status.BadRequest)
      case SteerError.BadAllow(_)    => WatchSecurity.notice("bad allow", Status.BadRequest)
      case SteerError.Mcp(_)         => WatchSecurity.notice("bad mcp", Status.BadRequest)
      case SteerError.Model(name, _) =>
        WatchSecurity.notice(modelWords(name, Resolution.Unknown), Status.BadRequest)
      case SteerError.Models      => WatchSecurity.notice("bad model", Status.BadGateway)
      case SteerError.Sessions(_) => WatchSecurity.notice("session storage unavailable", Status.ServiceUnavailable)
      case SteerError.Closed      => WatchSecurity.notice("service closing", Status.ServiceUnavailable)
      case SteerError.Harness(_)  => WatchSecurity.notice("bad request", Status.BadRequest)

  private def back(id: Option[String], keys: Keys): Response =
    seal(Response.redirect(WatchQuery.path(id, WatchQuery.default.copy(keys = keys)), Status.SeeOther))

  private def modelsBack(form: Form): Response =
    val source  = ModelSource.values.find(_.wire == text(form, "source")).getOrElse(ModelSource.Xai)
    val region  = Option(text(form, "region")).filter(BedrockGrant.realRegion)
    val profile = Option(text(form, "profile")).filter(value => BedrockGrant.token(value).isRight)
    val host    = Option(text(form, "host")).filter(_.nonEmpty)
    seal(
      Response.redirect(
        WatchQuery.path(
          None,
          WatchQuery.default.copy(
            keys = WatchForm.keys(form),
            view = WatchView.Models,
            source = source,
            region = region,
            profile = profile,
            host = host,
          ),
        ),
        Status.SeeOther,
      )
    )

  private def seal(response: Response): Response =
    WatchSecurity.seal(response, hsts = true)

  private[watch] def tokenOf(request: Request, form: Form): Option[String] =
    request.header("X-CSRF-Token").filter(_.nonEmpty).orElse(form.get("csrf").filter(_.nonEmpty))

  private def events(
      terret: Terret,
      streams: WatchStreams,
      raw: String,
      request: Request,
  )(using WatchViewer): ZIO[AuthLog, Nothing, Response] =
    (WatchQuery.parse(request.query), cursor(request)) match
      case (Left(_), _) | (_, Left(_))  => ZIO.succeed(seal(WatchSecurity.badQuery))
      case (Right(query), Right(after)) =>
        SessionId.from(raw) match
          case Left(_)        => deny(request)
          case Right(session) =>
            terret
              .status(session)
              .foldZIO(
                _ => deny(request),
                _ =>
                  val who = summon[WatchViewer].id
                  streams
                    .acquire(who)
                    .foldZIO(
                      _ => ZIO.succeed(seal(WatchSecurity.busy)),
                      _ => ZIO.succeed(stream(terret, streams, session, raw, query, after, who)),
                    ),
              )

  private def stream(
      terret: Terret,
      streams: WatchStreams,
      session: SessionId,
      raw: String,
      query: WatchQuery,
      after: Option[Long],
      viewerName: String,
  )(using who: WatchViewer): Response =
    val url  = WatchQuery.events(raw, query, after)
    val data = terret
      .follow(session, after)
      .mapZIO { entry =>
        terret.page(session, None).map { found =>
          val rows = WatchFeed.shape(found.events, query)
          (entry.index, rows)
        }
      }
      .catchAll(_ => ZStream.empty)
      .mapZIO { (index, rows) =>
        WatchPage.feedHtml(rows, Some(raw), query, Some(url)).map { html =>
          WatchPatch.elements(html, index)
        }
      }
    val beats  = Sse.heartbeatEvery(15.seconds)
    val opened = ZStream.succeed(WatchPatch.signals("live"))
    val live   = opened ++ data.mergeHaltLeft(beats)
    val events = (who match
      case WatchViewer.Session(session)                     => live.interruptWhen(session.ended)
      case WatchViewer.Access(_) | WatchViewer.Bootstrap(_) => live
    ).ensuring(streams.release(viewerName))
    seal(Response.fromServerSentEvents(events))

  /** `Last-Event-ID` wins over `after`. Both are exclusive. A negative or non-numeric cursor is a bad query. */
  private def cursor(request: Request): Either[WatchQueryError, Option[Long]] =
    val header = request.header("Last-Event-ID").map(_.trim).filter(_.nonEmpty)
    val query  = request.query.get("after").map(_.trim).filter(_.nonEmpty)
    header.orElse(query) match
      case None      => Right(None)
      case Some(raw) =>
        if raw.length > 32 then Left(WatchQueryError.Oversized("after"))
        else
          raw.toLongOption match
            case Some(value) if value >= 0 => Right(Some(value))
            case _                         => Left(WatchQueryError.Bad("after"))

  private def deny(request: Request)(using WatchViewer): ZIO[AuthLog, Nothing, Response] =
    ZIO
      .serviceWithZIO[AuthLog](
        _.record(AuthReason.UnknownSession, request.path.render, Some(summon[WatchViewer].id))
      )
      .as(seal(WatchSecurity.denied))

  private val script: Response =
    WatchScript.response

  private val style: Response =
    Response(Status.Ok).withBody(Body.text(WatchAssets.css, MediaType.CssUtf8))
end WatchRoutes
