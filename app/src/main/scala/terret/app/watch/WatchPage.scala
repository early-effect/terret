package terret.app.watch

import ascent.*
import ascent.dsl.*
import ascent.html.Html
import terret.Terret
import terret.card.{ListedModel, SessionFace}
import terret.catalog.{Route, ShownAuth}
import terret.event.TurnOutcome
import terret.mcp.McpApprovalQueue.Pending
import terret.mcp.{SessionReading, ToolCatalog, ToolPage}
import terret.permission.Permission
import terret.session.{Session, SessionState}
import zio.{Chunk, UIO, ZIO}

import java.time.Instant

/** One session in the picker, with the time of its newest journal entry. */
final case class Listed(session: Session, at: Instant)

/** The watch document. View controls are GET links. The composer, the queue, and new-session submit POST forms. */
object WatchPage:
  def listed(terret: Terret): UIO[Chunk[Listed]] =
    terret.list
      .flatMap { sessions =>
        ZIO.foreach(sessions) { session =>
          terret
            .page(session.id, None)
            .map(page => Listed(session, page.events.lastOption.fold(Instant.EPOCH)(_.at)))
            .orElseSucceed(Listed(session, Instant.EPOCH))
        }
      }
      .map(sort)

  def sort(rows: Chunk[Listed]): Chunk[Listed] =
    rows.sortBy(row => (rank(row.session), -row.at.getEpochSecond, row.session.id.value))

  def visible(rows: Chunk[Listed], query: WatchQuery): Chunk[Listed] =
    rows.filter { row =>
      val ended = SessionFace.label(SessionReading.face(row.session)).ended
      if ended then query.inactive == Inactive.Show && !query.gone.contains(row.session.id.value)
      else true
    }

  def endedIds(rows: Chunk[Listed]): Set[String] =
    rows.flatMap { row =>
      if SessionFace.label(SessionReading.face(row.session)).ended then Chunk(row.session.id.value)
      else Chunk.empty
    }.toSet

  def document(body: String, nonce: String, query: WatchQuery): String =
    val css   = WatchQuery.searchCss(query).getOrElse("") + ModelsStyle.sheet
    val style = if css.isEmpty then "" else s"""<style nonce="$nonce">$css</style>"""
    s"""<!DOCTYPE html><html lang="en" data-keys="${query.keys.wire}"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1"><meta name="color-scheme" content="light dark"><meta name="theme-color" media="(prefers-color-scheme: light)" content="#f6f3ec"><meta name="theme-color" media="(prefers-color-scheme: dark)" content="#12110f"><title>terret watch</title><link rel="stylesheet" href="/watch.css">$style</head><body>$body<script src="/watch.js" defer></script></body></html>"""

  def render(
      rows: Chunk[Listed],
      selected: Option[String],
      feedRows: Chunk[WatchRow],
      query: WatchQuery,
      stream: Option[String],
      csrf: String,
      queue: Chunk[Queued],
      enrollment: EnrollmentState = EnrollmentState.Disabled,
      showLogout: Boolean = false,
      approvals: Option[Chunk[Pending]] = None,
      models: Chunk[ListedModel] = Chunk.empty,
      catalogNote: Option[String] = None,
      sessionModels: Chunk[String] = Chunk.empty,
      form: ModelForm = ModelForm.empty,
      workspaces: Chunk[WorkspaceChoice] = Chunk.empty,
  ): UIO[String] =
    val catalog =
      if query.view == WatchView.Tools then ToolCatalog.pages else ZIO.succeed(Chunk.empty[ToolPage])
    catalog.flatMap { tools =>
      Html.render(
        page(
          rows,
          selected,
          feedRows,
          query,
          stream,
          csrf,
          queue,
          enrollment,
          showLogout,
          approvals,
          models,
          catalogNote,
          sessionModels,
          form,
          workspaces,
          tools,
        )
      )
    }

  private[watch] def approvalsHtml(rows: Chunk[Pending], csrf: String): UIO[String] =
    Html.render(approvalList(rows, csrf))

  def feedHtml(
      feedRows: Chunk[WatchRow],
      selected: Option[String],
      query: WatchQuery,
      stream: Option[String],
  ): UIO[String] =
    Html.render(feed(feedRows, selected, query, stream))

  private def page(
      rows: Chunk[Listed],
      selected: Option[String],
      feedRows: Chunk[WatchRow],
      query: WatchQuery,
      stream: Option[String],
      csrf: String,
      queue: Chunk[Queued],
      enrollment: EnrollmentState,
      showLogout: Boolean,
      approvals: Option[Chunk[Pending]],
      models: Chunk[ListedModel],
      catalogNote: Option[String],
      sessionModels: Chunk[String],
      form: ModelForm,
      workspaces: Chunk[WorkspaceChoice],
      catalog: Chunk[ToolPage],
  ): UI[Any] =
    val shown    = visible(rows, query)
    val ended    = endedIds(rows)
    val tools    = feedRows.flatMap(_.tool).distinct
    val statuses = feedRows.flatMap(_.status).distinct
    val body     = query.view match
      case WatchView.Sessions =>
        fragment(
          phone(shown, selected, query, tools, statuses, ended),
          desk(shown, selected, query, csrf, tools, statuses, ended),
          composer(shown, selected, query, csrf, queue, sessionModels, workspaces),
          feed(feedRows, selected, query, stream),
        )
      case WatchView.Models  => modelsSection(models, catalogNote, query, csrf, form)
      case WatchView.Account => account(enrollment, csrf, showLogout)
      case WatchView.Tools   => toolsSection(query, catalog)
    E.div(A.id("page"), modeSwitch(selected, query), banner(approvals, csrf), body)

  private def phone(
      rows: Chunk[Listed],
      selected: Option[String],
      query: WatchQuery,
      tools: Chunk[String],
      statuses: Chunk[String],
      ended: Set[String],
  ): UI[Any] =
    E.div(
      data("data-chrome", "phone"),
      brand,
      emptySessions(rows),
      picker(rows, selected, query),
      toolbar(selected, query, tools, statuses, ended, compact = true),
    )

  private def desk(
      rows: Chunk[Listed],
      selected: Option[String],
      query: WatchQuery,
      csrf: String,
      tools: Chunk[String],
      statuses: Chunk[String],
      ended: Set[String],
  ): UI[Any] =
    E.div(
      data("data-chrome", "desk"),
      E.nav(
        data("data-chrome-part", "sidebar"),
        brand,
        emptySessions(rows),
        sessionLinks(rows, selected, query, csrf),
      ),
      E.div(
        data("data-chrome-part", "main"),
        toolbar(selected, query, tools, statuses, ended, compact = false),
      ),
    )

  private def picker(rows: Chunk[Listed], selected: Option[String], query: WatchQuery): UI[Any] =
    E.select(
      data("data-chrome-part", "picker"),
      group(rows.map { row =>
        val id = row.session.id.value
        option(WatchQuery.path(Some(id), query), selected.contains(id), label(row))
      }),
    )

  private def sessionLinks(rows: Chunk[Listed], selected: Option[String], query: WatchQuery, csrf: String): UI[Any] =
    group(rows.map { row =>
      val id      = row.session.id.value
      val session = row.session
      val model   = session.model.fold("default")(_.value)
      val face    = SessionReading.face(session)
      val words   = SessionFace.label(face)
      val reason  = session.state match
        case SessionState.Settled(outcome) if !words.ended => TurnOutcome.detail(outcome)
        case _                                             => None
      E.div(
        data("data-session-card", id),
        E.a(
          A.href(WatchQuery.path(Some(id), query)),
          data("data-session", id),
          data("data-selected", if selected.contains(id) then "true" else "false"),
          data("data-state", words.key),
          E.span(data("data-session-state", words.key), words.pill),
          E.span(data("data-session-id", id), id),
          E.span(data("data-session-meta", "path"), session.workspace.path.toString),
          words.note.fold(UI.Empty)(note => E.span(data("data-session-note", id), note)),
          reason.fold(UI.Empty)(why => E.span(data("data-session-reason", id), why)),
        ),
        sessionFacts(id, session, model),
        deleteControl(id, query, csrf, finished(session)),
      )
    })

  private def controls(selected: Option[String], query: WatchQuery, ended: Set[String], compact: Boolean): UI[Any] =
    val layouts = E.span(
      data("data-segment", "layout"),
      group(
        Chunk(Layout.Tree, Layout.Timeline, Layout.Panel, Layout.Tools).map { layout =>
          link(
            selected,
            query.copy(layout = layout),
            layout.wire,
            "data-layout-choice" -> layout.wire,
            "data-on"            -> flag(query.layout == layout),
          )
        }
      ),
    )
    val sizes = E.span(
      data("data-segment", "output"),
      group(
        Chunk(OutputSize.Lines, OutputSize.Kb64, OutputSize.Full).map { size =>
          link(
            selected,
            query.copy(output = size),
            size.wire,
            "data-output-choice" -> size.wire,
            "data-on"            -> flag(query.output == size),
          )
        }
      ),
    )
    val thinking = link(
      selected,
      WatchQuery.toggleKind(query, WatchKind.Thought),
      if query.kinds.contains(WatchKind.Thought) then "thinking on" else "thinking",
      "data-chip" -> "thought",
      "data-on"   -> flag(query.kinds.contains(WatchKind.Thought)),
    )
    val inactive =
      val next = if query.inactive == Inactive.Show then Inactive.Hide else Inactive.Show
      link(
        selected,
        query.copy(inactive = next),
        s"inactive ${next.wire}",
        "data-chip" -> "inactive",
        "data-on"   -> flag(query.inactive == Inactive.Show),
      )
    val clear = link(
      selected,
      WatchQuery.withGone(query, ended),
      "clear inactive",
      "data-control" -> "clear-inactive",
    )
    val keys = E.span(
      data("data-keys", "switch"),
      link(
        selected,
        query.copy(keys = Keys.Vim),
        "vim",
        "data-keys-choice" -> "vim",
        "data-on"          -> flag(query.keys == Keys.Vim),
      ),
      link(
        selected,
        query.copy(keys = Keys.Plain),
        "plain",
        "data-keys-choice" -> "plain",
        "data-on"          -> flag(query.keys == Keys.Plain),
      ),
    )
    val search = E.input(
      data("data-search", "q"),
      A.value(query.q.getOrElse("")),
      A.`type`("search"),
      Aria.ariaLabel("Search the feed"),
      A.placeholder("Search"),
    )
    val view =
      if compact then group(Seq(layouts, thinking, inactive, clear, keys))
      else group(Seq(layouts, sizes, thinking, inactive, clear, keys))
    fragment(E.div(data("data-controls", "view"), view), search)

  /** Chips follow the jump control so an open filter wraps under the whole control row. */
  private def toolbar(
      selected: Option[String],
      query: WatchQuery,
      tools: Chunk[String],
      statuses: Chunk[String],
      ended: Set[String],
      compact: Boolean,
  ): UI[Any] =
    E.div(
      data("data-chrome-part", "toolbar"),
      controls(selected, query, ended, compact),
      E.details(data("data-filter", "events"), E.summary("Filter")),
      jump,
      E.div(data("data-chrome-part", "chips"), chips(selected, query, tools, statuses)),
    )

  private def chips(
      selected: Option[String],
      query: WatchQuery,
      tools: Chunk[String],
      statuses: Chunk[String],
  ): UI[Any] =
    val kinds = Chunk.from(WatchKind.values).filter(_ != WatchKind.Turn).map { kind =>
      link(
        selected,
        WatchQuery.toggleKind(query, kind),
        kindLabel(kind),
        "data-chip" -> kind.wire,
        "data-on"   -> flag(query.kinds.contains(kind)),
      )
    }
    val toolChips = tools.map { name =>
      link(
        selected,
        query.copy(tool = Some(name)),
        toolLabel(name),
        "data-chip" -> "tool",
        "data-on"   -> flag(query.tool.contains(name)),
      )
    }
    val known       = tools.toSet
    val statusChips = statuses.filterNot(known.contains).map { name =>
      link(
        selected,
        query.copy(status = Some(name)),
        statusLabel(name),
        "data-chip" -> "status",
        "data-on"   -> flag(query.status.contains(name)),
      )
    }
    val groups = Chunk(
      Option.when(kinds.nonEmpty)(chipGroup("kind", "Kind", kinds)),
      Option.when(toolChips.nonEmpty)(chipGroup("tool", "Tool", toolChips)),
      Option.when(statusChips.nonEmpty)(chipGroup("status", "Status", statusChips)),
    ).flatten
    group(groups)

  private def feed(
      rows: Chunk[WatchRow],
      selected: Option[String],
      query: WatchQuery,
      stream: Option[String],
  ): UI[Any] =
    val placed =
      if query.layout == Layout.Tools then toolView(rows, selected)
      else if rows.isEmpty && query.layout != Layout.Panel then
        E.p(
          data("data-empty", "feed"),
          if selected.isEmpty then "No session selected." else "Nothing in this view.",
        )
      else
        query.layout match
          case Layout.Tree     => tree(rows, selected, query)
          case Layout.Timeline => group(rows.map(one(_, selected, query, UI.Empty)))
          case Layout.Panel    => panel(rows, selected, query)
          case Layout.Tools    => toolView(rows, selected)
    val marks =
      List(
        data("data-feed", query.layout.wire),
        data("data-layout", query.layout.wire),
        data("data-output", query.output.wire),
        data("data-keys", query.keys.wire),
        data("data-follow", "live"),
        data("data-scroller", "feed"),
      ) ++ stream.toList.map(value => data("data-stream", value))
    E.div(A.id("feed"), marks, placed)

  private def tree(rows: Chunk[WatchRow], selected: Option[String], query: WatchQuery): UI[Any] =
    val ids   = rows.map(_.id).toSet
    val roots = rows.filter(row => row.parent.forall(parent => !ids.contains(parent))).sortBy(_.index)
    group(roots.map(node(rows, _, selected, query)))

  private def node(rows: Chunk[WatchRow], row: WatchRow, selected: Option[String], query: WatchQuery): UI[Any] =
    val kids = rows.filter(_.parent.contains(row.id)).map(node(rows, _, selected, query))
    one(row, selected, query, group(kids))

  private def panel(rows: Chunk[WatchRow], selected: Option[String], query: WatchQuery): UI[Any] =
    val current = query.row.flatMap(id => rows.find(_.id == id)).orElse(rows.headOption)
    fragment(
      group(rows.map { row =>
        link(selected, query.copy(row = Some(row.id)), kindLabel(row.kind), "data-row-link" -> row.id)
      }),
      E.section(
        data("data-panel", "detail"),
        current match
          case None      => text("Select an event")
          case Some(row) =>
            fragment(text(kindLabel(row.kind)), E.div(data("data-detail", row.id), row.text)),
      ),
    )

  private def one(row: WatchRow, selected: Option[String], query: WatchQuery, kids: UI[Any]): UI[Any] =
    E.article(
      data("data-row", row.id),
      data("data-kind", row.kind.wire),
      data("data-parent", row.parent.getOrElse("")),
      data("data-text", row.text),
      data("data-open", if query.open.contains(row.id) then "true" else "false"),
      data("data-tool", row.tool.getOrElse("")),
      data("data-status", row.status.getOrElse("")),
      E.header(kindLabel(row.kind)),
      E.a(
        A.href(WatchQuery.path(selected, WatchQuery.toggleOpen(query, row.id))),
        data("data-detail-toggle", row.id),
        "details",
      ),
      E.div(data("data-detail", row.id), row.text),
      kids,
    )

  private val jump: UI[Any] =
    E.button(A.`type`("button"), data("data-jump", "latest"), data("data-pending", "0"), "latest")

  private def composer(
      rows: Chunk[Listed],
      selected: Option[String],
      query: WatchQuery,
      csrf: String,
      queue: Chunk[Queued],
      sessionModels: Chunk[String],
      workspaces: Chunk[WorkspaceChoice],
  ): UI[Any] =
    E.div(
      data("data-composer", "live"),
      selected.fold(UI.Empty) { id =>
        val done = rows.find(_.session.id.value == id).exists(row => finished(row.session))
        E.div(
          data("data-steer", "turn"),
          E.div(
            data("data-actions", "turn"),
            form(s"/watch/$id/cancel", query, csrf)(
              E.button(A.`type`("submit"), data("data-control", "cancel"), "Stop")
            ),
            form(s"/watch/$id/resume", query, csrf)(
              E.button(A.`type`("submit"), data("data-control", "resume"), "Resume")
            ),
            deleteControl(id, query, csrf, done),
          ),
          form(s"/watch/$id/run", query, csrf)(
            E.label(
              data("data-field-label", "prompt"),
              "Prompt",
              E.textarea(A.name("prompt"), data("data-prompt", "send")),
            ),
            E.div(
              data("data-actions", "send"),
              E.button(A.`type`("submit"), A.name("mode"), A.value("send"), "Send"),
              E.button(
                A.`type`("submit"),
                A.name("mode"),
                A.value("stop"),
                data("data-control", "stop-send"),
                "Stop and send",
              ),
            ),
          ),
          queueOf(id, query, csrf, queue),
        )
      },
      openForm(selected, query, csrf, sessionModels, workspaces),
    )

  private def banner(approvals: Option[Chunk[Pending]], csrf: String): UI[Any] =
    approvals.fold(UI.Empty) { pending =>
      E.section(
        data("data-approval-banner", ""),
        data("data-approval-stream", "/watch/mcp/approvals/events"),
        Aria.ariaLabel("MCP approvals"),
        approvalList(pending, csrf),
        E.p(data("data-watch-mcp-error", ""), Aria.role("alert")),
      )
    }

  private def account(enrollment: EnrollmentState, csrf: String, showLogout: Boolean): UI[Any] =
    E.section(
      data("data-account", ""),
      Aria.ariaLabel("Account"),
      E.h2("Account"),
      passkeys(enrollment, csrf),
      if showLogout then
        E.form(
          A.method("post"),
          A.action("/watch/logout"),
          data("data-watch-auth-form", ""),
          E.input(A.`type`("hidden"), A.name("csrf"), A.value(csrf)),
          E.button(A.`type`("submit"), "Sign out"),
        )
      else UI.Empty,
    )

  private def modeSwitch(selected: Option[String], query: WatchQuery): UI[Any] =
    val links = modeLinks(selected, query)
    E.nav(
      data("data-mode", "switch"),
      E.div(data("data-mode-links", ""), links),
      E.details(data("data-mode-menu", ""), E.summary("Menu"), E.div(data("data-mode-links", "menu"), links)),
    )

  private def modeLinks(selected: Option[String], query: WatchQuery): UI[Any] =
    group(
      Chunk(
        (WatchView.Sessions, "Sessions"),
        (WatchView.Tools, "Tools"),
        (WatchView.Models, "Models"),
        (WatchView.Account, "Account"),
      ).map { (view, label) =>
        link(
          selected,
          query.copy(view = view),
          label,
          "data-mode-choice" -> view.wire,
          "data-on"          -> flag(query.view == view),
        )
      }
    )

  private def approvalList(rows: Chunk[Pending], csrf: String): UI[Any] =
    val heading = if rows.isEmpty then Chunk.empty else Chunk(E.h2("Pending MCP approvals"))
    val cards   = rows.map { row =>
      val approve = McpDecision.Approve.path(row.id)
      val deny    = McpDecision.Deny.path(row.id)
      E.article(
        data("data-mcp-approval", row.id),
        E.strong(row.tool),
        E.p(row.target),
        E.p(row.arguments),
        E.small(
          "Requested ",
          E.time(A.dateTime(row.createdAt.toString), row.createdAt.toString),
          " · Expires ",
          E.time(A.dateTime(row.expiresAt.toString), row.expiresAt.toString),
        ),
        E.form(
          A.method("post"),
          A.action(approve),
          data("data-watch-mcp-form", ""),
          E.input(A.`type`("hidden"), A.name("csrf"), A.value(csrf)),
          E.button(A.`type`("submit"), "Approve (Touch ID)"),
          E.button(A.`type`("submit"), A.formAction(deny), "Deny"),
        ),
      )
    }
    E.div(A.id("mcp-approvals"), Aria.ariaLive("polite"), group(heading ++ cards))

  private[watch] def passkeys(state: EnrollmentState, csrf: String): UI[Any] =
    val message = state match
      case EnrollmentState.Disabled => "Passkey enrollment is disabled until an allowed origin is configured."
      case EnrollmentState.Empty    => "No passkeys enrolled."
      case EnrollmentState.Enrolled => "Passkeys are enrolled. Approve additional enrollment with an existing passkey."
    val control = state match
      case EnrollmentState.Disabled                         => UI.Empty
      case EnrollmentState.Empty | EnrollmentState.Enrolled =>
        E.button(A.`type`("button"), data("data-enroll-passkey", ""), A.disabled(true), "Enroll passkey")
    E.section(
      Aria.ariaLabel("Passkeys"),
      data("data-watch-passkeys", ""),
      data("data-csrf", csrf),
      control,
      E.span(data("data-passkey-state", ""), message),
      E.span(data("data-passkey-feedback", ""), Aria.role("status")),
    )

  private def toolsSection(query: WatchQuery, pages: Chunk[ToolPage]): UI[Any] =
    val chosen  = query.code.flatMap(name => pages.find(_.name == name))
    val missing = query.code.filter(name => pages.forall(_.name != name))
    E.section(
      A.id("tools"),
      E.h2("Tools"),
      E.p(
        data("data-tools", "lead"),
        "Every tool Terret exposes. A session does not have to have called one for it to be listed.",
      ),
      E.div(
        data("data-tool-catalog", ""),
        group(pages.map(row => toolRow(query, row))),
      ),
      toolCode(chosen, missing),
    )

  private def toolRow(query: WatchQuery, page: ToolPage): UI[Any] =
    E.div(
      data("data-tool-row", page.name),
      link(
        None,
        query.copy(view = WatchView.Tools, code = Some(page.name)),
        page.name,
        "data-tool" -> page.name,
        "data-on"   -> flag(query.code.contains(page.name)),
      ),
      E.p(page.summary),
    )

  private def toolCode(chosen: Option[ToolPage], missing: Option[String]): UI[Any] =
    chosen match
      case Some(page) =>
        E.div(
          data("data-tool-pane", page.name),
          E.h3("Code"),
          E.pre(data("data-tool-code", page.name), page.code),
          E.h3("Implementation"),
          E.pre(data("data-tool-program", page.name), page.program),
        )
      case None =>
        missing match
          case Some(name) => E.p(data("data-tool-code", "missing"), s"$name is not a tool in this catalog.")
          case None       => E.p(data("data-tool-code", "empty"), "Choose a tool to see its code.")

  private def modelsSection(
      rows: Chunk[ListedModel],
      note: Option[String],
      query: WatchQuery,
      csrf: String,
      editor: ModelForm,
  ): UI[Any] =
    val source = query.source match
      case ModelSource.Bedrock =>
        E.div(
          data("data-bedrock", "pickers"),
          combo(
            "profile",
            "Profile",
            editor.profiles,
            Some(editor.profile).filter(_.nonEmpty),
            commit = Some("profile"),
          ),
          roleLine(editor.role),
          combo("region", "Region", editor.regions, Some(editor.region), commit = Some("region")),
          signIn(query, csrf, editor),
        )
      case ModelSource.Other => combo("host", "Host", editor.hosts, query.host, commit = Some("host"))
      case ModelSource.Xai   => UI.Empty
    val accessNote = editor.access.fold(UI.Empty) { words =>
      if editor.loading then
        E.p(
          data("data-models", "access"),
          data("data-catalog", s"/watch/models/catalog?profile=${editor.profile}&region=${editor.region}"),
          data("data-access", s"/watch/models/access?profile=${editor.profile}&region=${editor.region}"),
          words,
        )
      else E.p(data("data-models", "access"), words)
    }
    val editorForm = editor.save match
      case None =>
        E.div(accessNote, combo("upstream", "Model", editor.models, None, commit = None))
      case Some(save) =>
        E.div(
          ModelsStyle.Form,
          form("/watch/models", query, csrf)(
            E.input(A.`type`("hidden"), A.name("baseUrl"), A.value(save.base)),
            E.input(A.`type`("hidden"), A.name("auth"), A.value(save.auth)),
            E.input(A.`type`("hidden"), A.name("authName"), A.value(save.authName)),
            E.input(A.`type`("hidden"), A.name("source"), A.value(query.source.wire)),
            E.input(A.`type`("hidden"), A.name("region"), A.value(editor.region)),
            E.input(A.`type`("hidden"), A.name("profile"), A.value(editor.profile)),
            accessNote,
            combo("upstream", "Model", editor.models, None, commit = None),
            E.button(A.`type`("submit"), data("data-control", "save-alias"), "Save alias"),
          ),
        )
    E.section(
      A.id("models"),
      data("data-models", "catalog"),
      ModelsStyle.Section,
      Aria.ariaLabel("Models"),
      E.h2("Models"),
      sourceLinks(query),
      note.fold(UI.Empty)(words => E.p(data("data-models", "note"), words)),
      E.p(data("data-models", "unavailable"), editor.unavailable.getOrElse("")),
      source,
      group(rows.map(modelRow(query, csrf, editor, _))),
      editorForm,
    )

  private def roleLine(role: String): UI[Any] =
    E.p(data("data-role", role), role)

  private def signIn(query: WatchQuery, csrf: String, editor: ModelForm): UI[Any] =
    val label = editor.session match
      case AwsSession.SignedIn  => "Refresh session"
      case AwsSession.SignedOut => "Sign in"
    form("/watch/models/login", query, csrf)(
      E.input(A.`type`("hidden"), A.name("profile"), A.value(editor.profile)),
      E.input(A.`type`("hidden"), A.name("region"), A.value(editor.region)),
      E.input(A.`type`("hidden"), A.name("source"), A.value(ModelSource.Bedrock.wire)),
      E.button(A.`type`("submit"), data("data-control", "sso"), data("data-sso", editor.session.productPrefix), label),
    )

  private def modelRow(query: WatchQuery, csrf: String, editor: ModelForm, row: ListedModel): UI[Any] =
    val names = Route.names(row.alias)
    E.div(
      data("data-alias", row.alias.value),
      ModelsStyle.Row,
      E.span(ModelsStyle.Names, group(names.map(name => E.span(name)))),
      E.span(data("data-auth", ShownAuth.kind(row.auth)), ShownAuth.words(row.auth)),
      form("/watch/models/delete", query, csrf)(
        E.input(A.`type`("hidden"), A.name("source"), A.value(query.source.wire)),
        E.input(A.`type`("hidden"), A.name("region"), A.value(editor.region)),
        E.input(A.`type`("hidden"), A.name("profile"), A.value(editor.profile)),
        E.input(A.`type`("hidden"), A.name("alias"), A.value(row.alias.value)),
        E.button(A.`type`("submit"), data("data-control", "delete-alias"), "Delete"),
      ),
    )

  /** Closed once a session is selected, so the feed keeps the room. The fields stay in the document. */
  private def openForm(
      selected: Option[String],
      query: WatchQuery,
      csrf: String,
      sessionModels: Chunk[String],
      workspaces: Chunk[WorkspaceChoice],
  ): UI[Any] =
    val summary = E.summary("Open a session")
    val fields  = form("/watch/open", query, csrf)(
      combo(
        "workspace",
        "Workspace",
        workspaces.map(_.path),
        None,
        commit = None,
        labelOf = path => workspaces.find(_.path == path).fold(path)(_.label),
      ),
      combo("model", "Model", sessionModels, None, commit = None),
      allowBoxes,
      E.details(
        data("data-steer", "advanced"),
        E.summary("Advanced"),
        field("mcp", "MCP", "text"),
      ),
      E.button(A.`type`("submit"), data("data-control", "new-session"), "New session"),
    )
    if selected.isEmpty then E.details(data("data-steer", "open"), A.open(true), summary, fields)
    else E.details(data("data-steer", "open"), summary, fields)

  private def sourceLinks(query: WatchQuery): UI[Any] =
    E.div(
      data("data-source", "switch"),
      group(
        Chunk((ModelSource.Xai, "xAI"), (ModelSource.Bedrock, "Bedrock"), (ModelSource.Other, "Other server")).map {
          (source, label) =>
            link(
              None,
              query.copy(view = WatchView.Models, source = source),
              label,
              "data-source-choice" -> source.wire,
              "data-on"            -> flag(query.source == source),
            )
        }
      ),
    )

  private def allowBoxes: UI[Any] =
    E.div(
      data("data-allow", ""),
      E.span("Allow"),
      group(Chunk.from(Permission.values).map { permission =>
        val box =
          if permission == Permission.ReadWorkspace then
            E.input(
              A.`type`("checkbox"),
              A.name("allow"),
              A.value(permission.productPrefix),
              A.checked(true),
            )
          else E.input(A.`type`("checkbox"), A.name("allow"), A.value(permission.productPrefix))
        E.label(box, permissionLabel(permission))
      }),
    )

  private def combo(
      name: String,
      caption: String,
      suggestions: Chunk[String],
      value: Option[String],
      commit: Option[String],
      placeholder: String = "",
      labelOf: String => String = identity,
  ): UI[Any] =
    E.label(
      data("data-field-label", name),
      caption,
      E.div(
        data("data-combo", name),
        data("data-combo-commit", commit.getOrElse("")),
        E.input(
          A.`type`("text"),
          A.name(name),
          data("data-combo-input", name),
          A.autocomplete("off"),
          A.placeholder(placeholder),
          A.value(value.getOrElse("")),
        ),
        E.div(
          data("data-combo-list", name),
          Attr.StaticAttr("hidden", AttrValue.Str("")),
          group(suggestions.map { item =>
            E.button(A.`type`("button"), data("data-combo-option", item), labelOf(item))
          }),
        ),
      ),
    )

  private def toolView(rows: Chunk[WatchRow], selected: Option[String]): UI[Any] =
    val calls = rows.filter(_.kind == WatchKind.ToolStarted)
    if calls.isEmpty then
      E.p(
        data("data-empty", "tools"),
        if selected.isEmpty then "No session selected." else "No tools in this view.",
      )
    else group(calls.map(toolCard(rows, _)))

  private def toolCard(rows: Chunk[WatchRow], row: WatchRow): UI[Any] =
    val status = rows
      .collectFirst {
        case done if done.kind == WatchKind.ToolFinished && done.call.nonEmpty && done.call == row.call =>
          done.status.getOrElse("finished")
      }
      .getOrElse(row.status.getOrElse("started"))
    val id   = row.call.getOrElse(row.id)
    val body =
      if row.code then E.div(data("data-tool-code", id), row.body) else E.div(data("data-tool-input", id), row.body)
    E.article(
      data("data-tool-card", id),
      E.header(row.tool.getOrElse("tool")),
      E.span(data("data-tool-status", status), status),
      body,
    )

  private def queueOf(id: String, query: WatchQuery, csrf: String, queue: Chunk[Queued]): UI[Any] =
    E.div(
      data("data-queue", "prompts"),
      group(queue.map { item =>
        E.div(
          data("data-queue-item", item.id),
          form(s"/watch/$id/queue/${item.id}", query, csrf)(
            E.textarea(A.name("prompt"), item.text),
            E.button(A.`type`("submit"), data("data-control", "queue-save"), "Save"),
          ),
          form(s"/watch/$id/queue/${item.id}/drop", query, csrf)(
            E.button(A.`type`("submit"), data("data-control", "queue-drop"), "Drop")
          ),
        )
      }),
    )

  private def finished(session: Session): Boolean =
    SessionReading.face(session) match
      case SessionFace.Settled(_) | SessionFace.Ended(_)                => true
      case SessionFace.Opening | SessionFace.Open | SessionFace.Running => false

  private def deleteControl(id: String, query: WatchQuery, csrf: String, shown: Boolean): UI[Any] =
    when(shown)(
      form(s"/watch/$id/delete", query, csrf)(
        E.button(A.`type`("submit"), data("data-control", "delete-session"), "Delete")
      )
    )

  private def form(action: String, query: WatchQuery, csrf: String)(kids: UI[Any]*): UI[Any] =
    E.form(
      A.method("post"),
      A.action(action),
      E.input(A.`type`("hidden"), A.name("csrf"), A.value(csrf)),
      E.input(A.`type`("hidden"), A.name("keys"), A.value(query.keys.wire)),
      group(kids),
    )

  private def link(selected: Option[String], query: WatchQuery, label: String, attrs: (String, String)*): UI[Any] =
    E.a(A.href(WatchQuery.path(selected, query)), attrs.map((name, value) => data(name, value)), text(label))

  private def field(name: String, label: String, kind: String): UI[Any] =
    E.label(data("data-field-label", name), label, E.input(A.`type`(kind), A.name(name), data("data-field", name)))

  private def emptySessions(rows: Chunk[Listed]): UI[Any] =
    when(rows.isEmpty)(E.p(data("data-empty", "sessions"), "No sessions yet."))

  private val brand: UI[Any] =
    E.p(data("data-brand", "mark"), "terret", E.span(data("data-brand", "sub"), "watch"))

  private def flag(on: Boolean): String = if on then "true" else "false"

  private def sessionFacts(id: String, session: Session, model: String): UI[Any] =
    val allow   = phrase(session.effective.allow.toList.map(permissionLabel))
    val dropped = session.dropped.toList.map(permissionLabel)
    E.details(
      data("data-session-facts", id),
      E.summary("Access"),
      E.span(data("data-session-meta", "allow"), s"Allow $allow"),
      E.span(data("data-session-meta", "model"), s"Model $model"),
      if dropped.isEmpty then UI.Empty
      else E.span(data("data-session-meta", "dropped"), s"Dropped ${phrase(dropped)}"),
    )

  private def phrase(names: List[String]): String =
    if names.isEmpty then "none" else names.sorted.mkString(", ")

  private def permissionLabel(permission: Permission): String =
    permission match
      case Permission.ReadWorkspace  => "read workspace"
      case Permission.WriteWorkspace => "write workspace"
      case Permission.RunCommands    => "run commands"
      case Permission.Network        => "network"
      case Permission.SpawnSubagents => "spawn subagents"
      case Permission.GitHubRead     => "github read"
      case Permission.GitHubWrite    => "github write"

  private def kindLabel(kind: WatchKind): String =
    kind match
      case WatchKind.ToolStarted  => "Tool started"
      case WatchKind.ToolFinished => "Tool finished"
      case WatchKind.Output       => "Output"
      case WatchKind.TestLine     => "Test"
      case WatchKind.Plan         => "Plan"
      case WatchKind.Message      => "Message"
      case WatchKind.Refused      => "Refused"
      case WatchKind.Thought      => "Thought"
      case WatchKind.Turn         => "Turn"

  /** Audit events are stored as tool names. A real tool name stays as the harness spelled it. */
  private def toolLabel(name: String): String =
    name match
      case "SessionOpened"  => "Session opened"
      case "SteerSent"      => "Steer sent"
      case "SteerQueued"    => "Steer queued"
      case "TurnCancelled"  => "Turn cancelled"
      case "SessionResumed" => "Session resumed"
      case other            => other

  private def statusLabel(name: String): String =
    val phrase = toolLabel(name)
    if phrase != name then phrase
    else if name.nonEmpty && name.forall(_.isLower) then name.capitalize
    else name

  private def chipGroup(name: String, title: String, items: Chunk[UI[Any]]): UI[Any] =
    E.div(
      data("data-chip-group", name),
      E.span(data("data-chip-label", name), title),
      E.div(data("data-chip-row", name), group(items)),
    )

  private def label(row: Listed): String =
    val session = row.session
    val words   = SessionFace.label(SessionReading.face(session))
    s"${words.pill} ${session.id.value} ${session.workspace.path}"

  private def rank(session: Session): Int =
    SessionReading.face(session) match
      case SessionFace.Opening    => 0
      case SessionFace.Running    => 1
      case SessionFace.Open       => 2
      case SessionFace.Settled(_) => 3
      case SessionFace.Ended(_)   => 4

  private def option(value: String, chosen: Boolean, label: String): UI[Any] =
    if chosen then E.option(A.value(value), A.selected(true), label)
    else E.option(A.value(value), label)

  /** `data-*` has no catalog key. A static attribute is the typed form. */
  private def data(name: String, value: String): Attr[Any] =
    Attr.StaticAttr(name, AttrValue.Str(value))

  /** A `Seq` of children is not an [[Arg]] until it is one fragment. */
  private def group(kids: Seq[UI[Any]]): UI[Any] =
    kids.foldRight(UI.Empty: UI[Any])((kid, rest) => fragment(kid, rest))
end WatchPage
