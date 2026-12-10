package terret.card

import ascent.*
import ascent.dom.document
import ascent.dsl.*
import ascent.mcpapp.{AppInfo, McpApp}
import heddle.Endpoint
import heddle.mcp.apps.ui.*
import heddle.mcp.apps.{Grant, Shed, UiUri, Visibility}
import heddle.mcp.client.McpError
import terret.catalog.{AliasForm, Provider, Route, SaveAuth, ShownAuth}
import zio.*

/** Edits the alias catalog. Save and delete are app-only, so the model cannot write a key. */
object ModelsView extends ZIOAppDefault:
  val Title = "Models"
  case object MissingRoot

  private val models =
    Endpoint.post("models").in[ModelQuery].out[ModelCatalogView].name("models").mcp("models")

  private val upsert =
    Endpoint.post("upsert").in[SaveModel].out[ModelCatalogView].name("upsert_alias").mcp("upsert_alias")

  private val drop =
    Endpoint.post("delete").in[DropModel].out[ModelCatalogView].name("delete_alias").mcp("delete_alias")

  val shed =
    Shed(UiUri("ui://terret/models"), Title, Grant(models, Visibility.Model))(
      (upsert_alias = Grant.app(upsert), delete_alias = Grant.app(drop))
    )

  def run =
    ZIO.scoped:
      ZIO
        .attempt(document.getElementById("app"))
        .flatMap:
          case Some(root) => mount(PostMessageBridge.toParent, root)
          case None       => ZIO.fail(MissingRoot)
      *> ZIO.never

  private val app = McpApp(shed).view { (run, bridge) =>
    scoped {
      for
        held     <- sq(Option.empty[ModelCatalogView])
        note     <- sq(Option.empty[String])
        alias    <- sq("")
        base     <- sq("")
        upstream <- sq("")
        auth     <- sq("none")
        authName <- sq("")
        secret   <- sq("")
        worker   <- sq("")
      yield
        val aliases = Squawk.zipWith(run, held) { (current, saved) =>
          val view = saved.orElse {
            current match
              case Run.Returned(_, out) => Some(out)
              case _                    => None
          }
          view.fold(Seq.empty)(_.aliases.toSeq)
        }
        val state = Squawk.zipWith(run, held) { (current, saved) =>
          if saved.isDefined then "ready"
          else
            current match
              case Run.Returned(_, _)                   => "ready"
              case Run.Failed(_, _) | Run.Unreadable(_) => "broken"
              case Run.Cancelled(_)                     => "broken"
              case Run.Pending(_) | Run.Called(_)       => "waiting"
        }
        val status = Squawk.zipWith(run, Squawk.zipWith(held, note)((saved, written) => (saved, written))) {
          (current, pair) =>
            val (saved, written) = pair
            written.getOrElse {
              if saved.isDefined then "Models"
              else
                current match
                  case Run.Returned(_, _)                   => "Models"
                  case Run.Failed(_, _) | Run.Unreadable(_) => "could not list models"
                  case Run.Cancelled(_)                     => "cancelled"
                  case Run.Pending(_) | Run.Called(_)       => "Loading models"
            }
        }
        def remember(result: Either[Any, ModelCatalogView], failed: String): UIO[Unit] =
          result match
            case Right(out) => held.set(Some(out)) *> note.set(None)
            case Left(_)    => note.set(Some(failed))
        E.article(
          Face.Card,
          A.id("models"),
          StateAttr.dataState(state).toAttr,
          E.p(A.id("model-status"), status),
          forEach(aliases)(row => row.alias.value) { row =>
            E.div(
              Face.Row,
              data("data-alias", row.alias.value),
              E.span(Face.Names, Route.names(row.alias).mkString(" ")),
              E.span(data("data-auth", ShownAuth.kind(row.auth)), ShownAuth.words(row.auth)),
              E.button(
                A.`type`("button"),
                data("data-control", "delete-alias"),
                "Delete",
                Ev.onClick(_ =>
                  bridge.call(_.delete_alias)(DropModel(row.alias)).either.flatMap(remember(_, "could not delete"))
                ),
              ),
            )
          },
          E.form(
            Face.Form,
            labeled("alias", "text", "Alias", alias),
            labeled("baseUrl", "url", "Base URL", base),
            labeled("upstream", "text", "Upstream", upstream),
            E.label(
              E.span("Auth"),
              E.select(
                A.name("auth"),
                data("data-field", "auth"),
                A.value(auth),
                Events.onChange(e => auth.set(e.targetValue.getOrElse("none"))),
                E.option(A.value("none"), "none"),
                E.option(A.value("secret"), "secret"),
                E.option(A.value("env"), "env"),
                E.option(A.value("provider"), "provider"),
              ),
            ),
            labeled("authName", "text", "Auth name", authName),
            labeled("secret", "password", "Secret", secret),
            labeled("worker", "text", "Worker", worker),
            E.button(
              A.`type`("button"),
              data("data-control", "save-alias"),
              "Save alias",
              Ev.onClick(_ =>
                for
                  a    <- alias.get
                  b    <- base.get
                  up   <- upstream.get
                  kind <- auth.get
                  name <- authName.get
                  key  <- secret.get
                  work <- worker.get
                  _    <- AliasForm.accept(a, b, up, kind, name, key, work) match
                    case Left(_)      => remember(Left(()), "could not save")
                    case Right(draft) =>
                      val form = SaveModel(
                        draft.alias,
                        Provider.OpenAi(draft.base),
                        draft.upstream,
                        SaveAuth.from(draft.auth, draft.secret),
                        draft.worker,
                      )
                      bridge.call(_.upsert_alias)(form).either.flatMap(remember(_, "could not save"))
                yield ()
              ),
            ),
          ),
        )
    }
  }

  def mount(port: ViewPort, root: ascent.dom.Element): ZIO[Scope, McpError, Unit] =
    app.mount(port, root, AppInfo("terret-models", "0")).unit

  private def labeled(name: String, kind: String, caption: String, value: Source[String]): UI[Any] =
    E.label(
      E.span(caption),
      E.input(
        A.`type`(kind),
        A.name(name),
        data("data-field", name),
        A.autocomplete("off"),
        A.value(value),
        Events.onInput(e => value.set(e.targetValue.getOrElse(""))),
      ),
    )

  private def data(name: String, value: String): Attr[Any] =
    Attr.StaticAttr(name, AttrValue.Str(value))

  private object Face:
    object Card
        extends CssClass(
          S.display.grid,
          S.gap.px(12),
          S.padding.px(16),
          S.color("var(--color-text-primary, inherit)"),
          S.backgroundColor("var(--color-background-primary, transparent)"),
          S.fontFamily("var(--font-sans, sans-serif)"),
        )
    object Form  extends CssClass(S.display.grid, S.gap.px(8))
    object Row   extends CssClass(S.display.flex, S.gap.px(8), S.flexWrap.wrap)
    object Names extends CssClass(S.fontFamily("var(--font-mono, ui-monospace, monospace)"))
end ModelsView
