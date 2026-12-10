package terret.app.watch

import ascent.*
import ascent.dsl.*
import ascent.html.Html
import terret.Terret
import terret.card.{ListedModel, SessionFace}
import terret.event.TurnOutcome
import terret.mcp.McpApprovalQueue.Pending
import terret.mcp.SessionReading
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
  ): UIO[String] =
    Html.render(
      page(rows, selected, feedRows, query, stream, csrf, queue, enrollment, showLogout, approvals, models, catalogNote)
    )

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
  ): UI[Any] =
    val shown    = visible(rows, query)
    val ended    = endedIds(rows)
    val tools    = feedRows.flatMap(_.tool).distinct
    val statuses = feedRows.flatMap(_.status).distinct
    el("div", "id" -> "page")(
      phone(shown, selected, query, tools, statuses, ended),
      desk(shown, selected, query, tools, statuses, ended),
      modelsSection(models, catalogNote, query, csrf),
      composer(selected, query, csrf, queue, enrollment, showLogout, approvals),
      feed(feedRows, selected, query, stream),
    )

  private def phone(
      rows: Chunk[Listed],
      selected: Option[String],
      query: WatchQuery,
      tools: Chunk[String],
      statuses: Chunk[String],
      ended: Set[String],
  ): UI[Any] =
    el("div", "data-chrome" -> "phone")(
      brand,
      emptySessions(rows),
      picker(rows, selected, query),
      toolbar(selected, query, tools, statuses, ended, compact = true),
    )

  private def desk(
      rows: Chunk[Listed],
      selected: Option[String],
      query: WatchQuery,
      tools: Chunk[String],
      statuses: Chunk[String],
      ended: Set[String],
  ): UI[Any] =
    el("div", "data-chrome" -> "desk")(
      el("nav", "data-chrome-part" -> "sidebar")(
        brand,
        emptySessions(rows),
        sessionLinks(rows, selected, query),
      ),
      el("div", "data-chrome-part" -> "main")(
        toolbar(selected, query, tools, statuses, ended, compact = false)
      ),
    )

  private def picker(rows: Chunk[Listed], selected: Option[String], query: WatchQuery): UI[Any] =
    el("select", "data-chrome-part" -> "picker")(
      rows.map { row =>
        val id = row.session.id.value
        option(WatchQuery.path(Some(id), query), id == selected.getOrElse(""), label(row))
      }*
    )

  private def sessionLinks(rows: Chunk[Listed], selected: Option[String], query: WatchQuery): UI[Any] =
    frag(rows.map { row =>
      val id      = row.session.id.value
      val session = row.session
      val model   = session.model.fold("default")(_.value)
      val face    = SessionReading.face(session)
      val words   = SessionFace.label(face)
      val reason  = session.state match
        case SessionState.Settled(outcome) if !words.ended => TurnOutcome.detail(outcome)
        case _                                             => None
      el("div", "data-session-card" -> id)(
        el(
          "a",
          "href"          -> WatchQuery.path(Some(id), query),
          "data-session"  -> id,
          "data-selected" -> (if selected.contains(id) then "true" else "false"),
          "data-state"    -> words.key,
        )(
          el("span", "data-session-state" -> words.key)(t(words.pill)),
          el("span", "data-session-id" -> id)(t(id)),
          el("span", "data-session-meta" -> "path")(t(session.workspace.path.toString)),
          words.note.fold(frag())(note => el("span", "data-session-note" -> id)(t(note))),
          reason.fold(frag())(text => el("span", "data-session-reason" -> id)(t(text))),
        ),
        sessionFacts(id, session, model),
      )
    }*)

  private def controls(selected: Option[String], query: WatchQuery, ended: Set[String], compact: Boolean): UI[Any] =
    val layouts = el("span", "data-segment" -> "layout")(
      Chunk(Layout.Tree, Layout.Timeline, Layout.Panel).map { layout =>
        link(
          selected,
          query.copy(layout = layout),
          layout.wire,
          "data-layout-choice" -> layout.wire,
          "data-on"            -> flag(query.layout == layout),
        )
      }*
    )
    val sizes = el("span", "data-segment" -> "output")(
      Chunk(OutputSize.Lines, OutputSize.Kb64, OutputSize.Full).map { size =>
        link(
          selected,
          query.copy(output = size),
          size.wire,
          "data-output-choice" -> size.wire,
          "data-on"            -> flag(query.output == size),
        )
      }*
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
    val keys = el("span", "data-keys" -> "switch")(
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
    val search = el(
      "input",
      "data-search" -> "q",
      "value"       -> query.q.getOrElse(""),
      "type"        -> "search",
      "aria-label"  -> "Search the feed",
      "placeholder" -> "Search",
    )()
    val view =
      if compact then frag(thinking, inactive, clear, keys)
      else frag(layouts, sizes, thinking, inactive, clear, keys)
    frag(el("div", "data-controls" -> "view")(view), search)

  /** Chips follow the jump control so an open filter wraps under the whole control row. */
  private def toolbar(
      selected: Option[String],
      query: WatchQuery,
      tools: Chunk[String],
      statuses: Chunk[String],
      ended: Set[String],
      compact: Boolean,
  ): UI[Any] =
    el("div", "data-chrome-part" -> "toolbar")(
      controls(selected, query, ended, compact),
      el("details", "data-filter" -> "events")(el("summary")(t("Filter"))),
      jump,
      el("div", "data-chrome-part" -> "chips")(chips(selected, query, tools, statuses)),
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
    frag(groups*)

  private def feed(
      rows: Chunk[WatchRow],
      selected: Option[String],
      query: WatchQuery,
      stream: Option[String],
  ): UI[Any] =
    val attrs = List(
      "id"            -> "feed",
      "data-feed"     -> query.layout.wire,
      "data-layout"   -> query.layout.wire,
      "data-output"   -> query.output.wire,
      "data-keys"     -> query.keys.wire,
      "data-follow"   -> "live",
      "data-scroller" -> "feed",
    ) ++ stream.map(value => "data-stream" -> value)
    val placed =
      if rows.isEmpty && query.layout != Layout.Panel then
        el("p", "data-empty" -> "feed")(
          t(if selected.isEmpty then "No session selected." else "Nothing in this view.")
        )
      else
        query.layout match
          case Layout.Tree     => tree(rows, selected, query)
          case Layout.Timeline => frag(rows.map(one(_, selected, query, frag()))*)
          case Layout.Panel    => panel(rows, selected, query)
    el("div", attrs*)(placed)

  private def tree(rows: Chunk[WatchRow], selected: Option[String], query: WatchQuery): UI[Any] =
    val ids   = rows.map(_.id).toSet
    val roots = rows.filter(row => row.parent.forall(parent => !ids.contains(parent))).sortBy(_.index)
    frag(roots.map(node(rows, _, selected, query))*)

  private def node(rows: Chunk[WatchRow], row: WatchRow, selected: Option[String], query: WatchQuery): UI[Any] =
    val kids = rows.filter(_.parent.contains(row.id)).map(node(rows, _, selected, query))
    one(row, selected, query, frag(kids*))

  private def panel(rows: Chunk[WatchRow], selected: Option[String], query: WatchQuery): UI[Any] =
    val current = query.row.flatMap(id => rows.find(_.id == id)).orElse(rows.headOption)
    frag(
      frag(rows.map { row =>
        link(selected, query.copy(row = Some(row.id)), kindLabel(row.kind), "data-row-link" -> row.id)
      }*),
      el("section", "data-panel" -> "detail")(
        current match
          case None      => t("Select an event")
          case Some(row) => frag(t(kindLabel(row.kind)), el("div", "data-detail" -> row.id)(t(row.text)))
      ),
    )

  private def one(row: WatchRow, selected: Option[String], query: WatchQuery, kids: UI[Any]): UI[Any] =
    el(
      "article",
      "data-row"    -> row.id,
      "data-kind"   -> row.kind.wire,
      "data-parent" -> row.parent.getOrElse(""),
      "data-text"   -> row.text,
      "data-open"   -> (if query.open.contains(row.id) then "true" else "false"),
      "data-tool"   -> row.tool.getOrElse(""),
      "data-status" -> row.status.getOrElse(""),
    )(
      el("header")(t(kindLabel(row.kind))),
      el(
        "a",
        "href"               -> WatchQuery.path(selected, WatchQuery.toggleOpen(query, row.id)),
        "data-detail-toggle" -> row.id,
      )(t("details")),
      el("div", "data-detail" -> row.id)(t(row.text)),
      kids,
    )

  private val jump: UI[Any] =
    el("button", "type" -> "button", "data-jump" -> "latest", "data-pending" -> "0")(t("latest"))

  private def composer(
      selected: Option[String],
      query: WatchQuery,
      csrf: String,
      queue: Chunk[Queued],
      enrollment: EnrollmentState,
      showLogout: Boolean,
      approvals: Option[Chunk[Pending]],
  ): UI[Any] =
    el("div", "data-composer" -> "live")(
      approvals.fold(frag()) { pending =>
        el("section", "data-approval-stream" -> "/watch/mcp/approvals/events", "aria-label" -> "MCP approvals")(
          approvalList(pending, csrf),
          el("p", "data-watch-mcp-error" -> "", "role" -> "alert")(),
        )
      },
      passkeys(enrollment, csrf),
      if showLogout then
        el("form", "method" -> "post", "action" -> "/watch/logout", "data-watch-auth-form" -> "")(
          el("input", "type" -> "hidden", "name" -> "csrf", "value" -> csrf)(),
          el("button", "type" -> "submit")(t("Sign out")),
        )
      else frag(),
      selected.fold(frag()) { id =>
        el("div", "data-steer" -> "turn")(
          el("div", "data-actions" -> "turn")(
            form(s"/watch/$id/cancel", query, csrf)(
              el("button", "type" -> "submit", "data-control" -> "cancel")(t("Stop"))
            ),
            form(s"/watch/$id/resume", query, csrf)(
              el("button", "type" -> "submit", "data-control" -> "resume")(t("Resume"))
            ),
          ),
          form(s"/watch/$id/run", query, csrf)(
            el("label", "data-field-label" -> "prompt")(
              t("Prompt"),
              el("textarea", "name" -> "prompt", "data-prompt" -> "send")(),
            ),
            el("div", "data-actions" -> "send")(
              el("button", "type" -> "submit", "name" -> "mode", "value" -> "send")(t("Send")),
              el("button", "type" -> "submit", "name" -> "mode", "value" -> "stop", "data-control" -> "stop-send")(
                t("Stop and send")
              ),
            ),
          ),
          queueOf(id, query, csrf, queue),
        )
      },
      openForm(selected, query, csrf),
    )

  private def approvalList(rows: Chunk[Pending], csrf: String): UI[Any] =
    val heading = if rows.isEmpty then Chunk.empty else Chunk(el("h2")(t("Pending MCP approvals")))
    val cards   = rows.map { row =>
      val approve = McpDecision.Approve.path(row.id)
      val deny    = McpDecision.Deny.path(row.id)
      el("article", "data-mcp-approval" -> row.id)(
        el("strong")(t(row.tool)),
        el("p")(t(row.target)),
        el("p")(t(row.arguments)),
        el("small")(
          t("Requested "),
          el("time", "datetime" -> row.createdAt.toString)(t(row.createdAt.toString)),
          t(" · Expires "),
          el("time", "datetime" -> row.expiresAt.toString)(t(row.expiresAt.toString)),
        ),
        el("form", "method" -> "post", "action" -> approve, "data-watch-mcp-form" -> "")(
          el("input", "type" -> "hidden", "name" -> "csrf", "value" -> csrf)(),
          el("button", "type" -> "submit")(t("Approve (Touch ID)")),
          el("button", "type" -> "submit", "formaction" -> deny)(t("Deny")),
        ),
      )
    }
    el("div", "id" -> "mcp-approvals", "aria-live" -> "polite")((heading ++ cards)*)

  private[watch] def passkeys(state: EnrollmentState, csrf: String): UI[Any] =
    val message = state match
      case EnrollmentState.Disabled => "Passkey enrollment is disabled until an allowed origin is configured."
      case EnrollmentState.Empty    => "No passkeys enrolled."
      case EnrollmentState.Enrolled => "Passkeys are enrolled. Approve additional enrollment with an existing passkey."
    val control = state match
      case EnrollmentState.Disabled                         => frag()
      case EnrollmentState.Empty | EnrollmentState.Enrolled =>
        el("button", "type" -> "button", "data-enroll-passkey" -> "", "disabled" -> "disabled")(t("Enroll passkey"))
    el("section", "aria-label" -> "Passkeys", "data-watch-passkeys" -> "", "data-csrf" -> csrf)(
      control,
      el("span", "data-passkey-state" -> "")(t(message)),
      el("span", "data-passkey-feedback" -> "", "role" -> "status")(),
    )

  private def modelsSection(
      rows: Chunk[ListedModel],
      note: Option[String],
      query: WatchQuery,
      csrf: String,
  ): UI[Any] =
    el(
      "section",
      "id"          -> "models",
      "data-models" -> "catalog",
      "class"       -> ModelsStyle.Section.className,
      "aria-label"  -> "Models",
    )(
      el("h2")(t("Models")),
      note match
        case Some(text) => el("p", "data-models" -> "note")(t(text))
        case None       => frag(),
      frag(rows.map(modelRow(query, csrf, _))*),
      el("div", "class" -> ModelsStyle.Form.className)(
        form("/watch/models", query, csrf)(
          field("alias", "Alias", "text"),
          field("baseUrl", "Base URL", "url"),
          field("upstream", "Upstream", "text"),
          authField,
          field("authName", "Auth name", "text"),
          field("secret", "Secret", "password"),
          field("worker", "Worker", "text"),
          el("button", "type" -> "submit", "data-control" -> "save-alias")(t("Save alias")),
        )
      ),
    )

  private def modelRow(query: WatchQuery, csrf: String, row: ListedModel): UI[Any] =
    val saved = if row.keySaved then "key saved" else row.auth
    el("div", "data-alias" -> row.alias, "class" -> ModelsStyle.Row.className)(
      el("span", "class" -> ModelsStyle.Names.className)(t(row.names.mkString(" "))),
      el("span", "data-auth" -> row.auth)(t(saved)),
      form("/watch/models/delete", query, csrf)(
        el("input", "type" -> "hidden", "name" -> "alias", "value" -> row.alias)(),
        el("button", "type" -> "submit", "data-control" -> "delete-alias")(t("Delete")),
      ),
    )

  private def authField: UI[Any] =
    el("label", "data-field-label" -> "auth")(
      t("Auth"),
      el("select", "name" -> "auth", "data-field" -> "auth")(
        option("none", true, "none"),
        option("secret", false, "secret"),
        option("env", false, "env"),
        option("provider", false, "provider"),
      ),
    )

  /** Closed once a session is selected, so the feed keeps the room. The fields stay in the document. */
  private def openForm(selected: Option[String], query: WatchQuery, csrf: String): UI[Any] =
    val attrs =
      if selected.isEmpty then List("data-steer" -> "open", "open" -> "open")
      else List("data-steer"                     -> "open")
    el("details", attrs*)(
      el("summary")(t("Open a session")),
      form("/watch/open", query, csrf)(
        field("workspace", "Workspace", "text"),
        field("model", "Model", "text"),
        field("allow", "Allow", "text"),
        field("mcp", "MCP", "text"),
        el("button", "type" -> "submit", "data-control" -> "new-session")(t("New session")),
      ),
    )

  private def queueOf(id: String, query: WatchQuery, csrf: String, queue: Chunk[Queued]): UI[Any] =
    el("div", "data-queue" -> "prompts")(
      queue.map { item =>
        el("div", "data-queue-item" -> item.id)(
          form(s"/watch/$id/queue/${item.id}", query, csrf)(
            el("textarea", "name" -> "prompt")(t(item.text)),
            el("button", "type" -> "submit", "data-control" -> "queue-save")(t("Save")),
          ),
          form(s"/watch/$id/queue/${item.id}/drop", query, csrf)(
            el("button", "type" -> "submit", "data-control" -> "queue-drop")(t("Drop"))
          ),
        )
      }*
    )

  private def form(action: String, query: WatchQuery, csrf: String)(kids: UI[Any]*): UI[Any] =
    el("form", "method" -> "post", "action" -> action)(
      el("input", "type" -> "hidden", "name" -> "csrf", "value" -> csrf)(),
      el("input", "type" -> "hidden", "name" -> "keys", "value" -> query.keys.wire)(),
      frag(kids*),
    )

  private def link(selected: Option[String], query: WatchQuery, label: String, attrs: (String, String)*): UI[Any] =
    el("a", (Vector("href" -> WatchQuery.path(selected, query)) ++ attrs)*)(t(label))

  private def field(name: String, label: String, kind: String): UI[Any] =
    el("label", "data-field-label" -> name)(
      t(label),
      el("input", "type" -> kind, "name" -> name, "data-field" -> name)(),
    )

  private def emptySessions(rows: Chunk[Listed]): UI[Any] =
    if rows.isEmpty then el("p", "data-empty" -> "sessions")(t("No sessions yet."))
    else frag()

  private val brand: UI[Any] =
    el("p", "data-brand" -> "mark")(
      t("terret"),
      el("span", "data-brand" -> "sub")(t("watch")),
    )

  private def flag(on: Boolean): String = if on then "true" else "false"

  private def sessionFacts(id: String, session: Session, model: String): UI[Any] =
    val allow   = phrase(session.effective.allow.toList.map(permissionLabel))
    val dropped = session.dropped.toList.map(permissionLabel)
    el("details", "data-session-facts" -> id)(
      el("summary")(t("Access")),
      el("span", "data-session-meta" -> "allow")(t(s"Allow $allow")),
      el("span", "data-session-meta" -> "model")(t(s"Model $model")),
      if dropped.isEmpty then frag()
      else el("span", "data-session-meta" -> "dropped")(t(s"Dropped ${phrase(dropped)}")),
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
    el("div", "data-chip-group" -> name)(
      el("span", "data-chip-label" -> name)(t(title)),
      el("div", "data-chip-row" -> name)(frag(items*)),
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

  private def option(value: String, selected: Boolean, label: String): UI[Any] =
    val attrs =
      if selected then List("value" -> value, "selected" -> "selected")
      else List("value"             -> value)
    el("option", attrs*)(t(label))

  /** Every tag the page uses, built with the element DSL. `data-*` names stay static attributes. */
  private def el(tag: String, attrs: (String, String)*)(kids: UI[Any]*): UI[Any] =
    val marks = attrs.toSeq.map((name, value) => Attr.StaticAttr(name, AttrValue.Str(value)))
    val body  = kids.foldRight(UI.Empty: UI[Any])((kid, rest) => fragment(kid, rest))
    tag match
      case "a"        => E.a(marks, body)
      case "article"  => E.article(marks, body)
      case "button"   => E.button(marks, body)
      case "details"  => E.details(marks, body)
      case "div"      => E.div(marks, body)
      case "form"     => E.form(marks, body)
      case "h1"       => E.h1(marks, body)
      case "h2"       => E.h2(marks, body)
      case "header"   => E.header(marks, body)
      case "input"    => E.input(marks)
      case "label"    => E.label(marks, body)
      case "nav"      => E.nav(marks, body)
      case "option"   => E.option(marks, body)
      case "p"        => E.p(marks, body)
      case "section"  => E.section(marks, body)
      case "select"   => E.select(marks, body)
      case "small"    => E.small(marks, body)
      case "span"     => E.span(marks, body)
      case "strong"   => E.strong(marks, body)
      case "summary"  => E.summary(marks, body)
      case "textarea" => E.textarea(marks, body)
      case "time"     => E.time(marks, body)
      case _          => E.div(marks, body)

  private def t(value: String): UI[Any] = text(value)

  private def frag(kids: UI[Any]*): UI[Any] =
    kids.foldRight(UI.Empty: UI[Any])((kid, rest) => fragment(kid, rest))
end WatchPage
