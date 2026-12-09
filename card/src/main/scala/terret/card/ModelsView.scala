package terret.card

import ascent.css.StyleSink
import ascent.dom.*
import ascent.{CssClass, S}
import heddle.Endpoint
import heddle.mcp.apps.ui.*
import heddle.mcp.apps.{Grant, Shed, UiUri, Visibility}
import heddle.mcp.client.McpError
import heddle.mcp.protocol.Implementation
import scala.scalajs.js
import zio.*
import zio.stream.ZStream

/** Edits the alias catalog. Save and delete are app-only, so the model cannot write a key. */
object ModelsView:
  val Title = "Models"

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

  def mount(port: ViewPort, root: Element): ZIO[Scope, McpError, Unit] =
    var notify: Edit => Unit = _ => ()
    val onEdit               = (edit: Edit) => notify(edit)
    for
      _      <- ZIO.foreachDiscard(Face.all)(_.installInto(sheet))
      bridge <- AppBridge.connect(
        shed,
        port,
        AppBridge.Settings(Implementation("terret-models", "0"), requestTimeout = 5.seconds),
      )
      _ <- ZStream
        .asyncScoped[Any, Nothing, Edit] { emit =>
          ZIO.acquireRelease(
            ZIO.succeed { notify = (edit: Edit) => emit(ZIO.succeed(Chunk(edit))) }
          )(_ => ZIO.succeed { notify = _ => () })
        }
        .mapZIO { edit =>
          val call = edit match
            case Edit.Save(form)    => bridge.call(_.upsert_alias)(form)
            case Edit.Delete(alias) => bridge.call(_.delete_alias)(DropModel(alias))
          call.either.flatMap {
            case Right(out) => ZIO.succeed(paint(root, Shown.Ready(out, None), onEdit))
            case Left(_)    =>
              val text = edit match
                case Edit.Save(_)   => "could not save"
                case Edit.Delete(_) => "could not delete"
              ZIO.succeed(status(root, text))
          }
        }
        .runDrain
        .forkScoped
      _ <- bridge.run.foreach(run => ZIO.succeed(paint(root, shown(run), onEdit))).forkScoped
    yield ()

  private def shown(run: Run[ModelQuery, Nothing, ModelCatalogView]): Shown =
    run match
      case Run.Returned(_, out)           => Shown.Ready(out, None)
      case Run.Failed(_, _)               => Shown.Broken("could not list models")
      case Run.Unreadable(_)              => Shown.Broken("could not list models")
      case Run.Cancelled(_)               => Shown.Broken("cancelled")
      case Run.Pending(_) | Run.Called(_) => Shown.Waiting

  private def paint(root: Element, state: Shown, onEdit: Edit => Unit): Unit =
    root.querySelector("#models").foreach { node =>
      node.parentNode.foreach { parent =>
        val _ = parent.removeChild(node)
      }
    }
    val card = document.createElement(HtmlTag.article)
    card.setAttribute("id", "models")
    wear(card, Face.Card)
    state match
      case Shown.Waiting =>
        card.setAttribute("data-state", "waiting")
        line(card, "model-status", "Loading models")
      case Shown.Broken(note) =>
        card.setAttribute("data-state", "broken")
        line(card, "model-status", note)
      case Shown.Ready(view, note) =>
        card.setAttribute("data-state", "ready")
        line(card, "model-status", note.getOrElse("Models"))
        view.aliases.foreach(row => aliasRow(card, row, onEdit))
        editor(card, onEdit)
    val _ = root.appendChild(card)

  private def status(root: Element, text: String): Unit =
    root.querySelector("#model-status") match
      case Some(node) => node.textContent = Some(text)
      case None       => ()

  private def aliasRow(card: Element, row: ListedModel, onEdit: Edit => Unit): Unit =
    val line = document.createElement(HtmlTag.div)
    wear(line, Face.Row)
    line.setAttribute("data-alias", row.alias)
    val names = document.createElement(HtmlTag.span)
    wear(names, Face.Names)
    names.textContent = Some(row.names.mkString(" "))
    val auth = document.createElement(HtmlTag.span)
    auth.setAttribute("data-auth", row.auth)
    auth.textContent = Some(if row.keySaved then "key saved" else row.auth)
    val button = document.createElement(HtmlTag.button)
    button.setAttribute("type", "button")
    button.setAttribute("data-control", "delete-alias")
    button.textContent = Some("Delete")
    val listener: js.Function1[Event, Unit] = _ => onEdit(Edit.Delete(row.alias))
    button.addEventListener("click", listener)
    val _ = line.appendChild(names)
    val _ = line.appendChild(auth)
    val _ = line.appendChild(button)
    val _ = card.appendChild(line)

  private def editor(card: Element, onEdit: Edit => Unit): Unit =
    val form = document.createElement(HtmlTag.form)
    wear(form, Face.Form)
    input(form, "alias", "text", "Alias")
    input(form, "baseUrl", "url", "Base URL")
    input(form, "upstream", "text", "Upstream")
    authSelect(form)
    input(form, "authName", "text", "Auth name")
    input(form, "secret", "password", "Secret")
    input(form, "worker", "text", "Worker")
    val button = document.createElement(HtmlTag.button)
    button.setAttribute("type", "button")
    button.setAttribute("data-control", "save-alias")
    button.textContent = Some("Save alias")
    val listener: js.Function1[Event, Unit] = _ => onEdit(Edit.Save(read(form)))
    button.addEventListener("click", listener)
    val _ = form.appendChild(button)
    val _ = card.appendChild(form)

  private def read(form: Element): SaveModel =
    SaveModel(
      field(form, "alias"),
      field(form, "baseUrl"),
      field(form, "upstream"),
      field(form, "auth"),
      field(form, "authName"),
      field(form, "secret"),
      field(form, "worker"),
    )

  private def field(root: Element, name: String): String =
    root.querySelector(s"""[data-field="$name"]""") match
      case Some(input: HTMLInputElement)   => input.value
      case Some(select: HTMLSelectElement) => select.value
      case _                               => ""

  private def input(parent: Element, name: String, kind: String, label: String): Unit =
    val row     = document.createElement(HtmlTag.label)
    val caption = document.createElement(HtmlTag.span)
    caption.textContent = Some(label)
    val control = document.createElement(HtmlTag.input)
    control.setAttribute("type", kind)
    control.setAttribute("name", name)
    control.setAttribute("data-field", name)
    control.setAttribute("autocomplete", "off")
    val _ = row.appendChild(caption)
    val _ = row.appendChild(control)
    val _ = parent.appendChild(row)

  private def authSelect(parent: Element): Unit =
    val row     = document.createElement(HtmlTag.label)
    val caption = document.createElement(HtmlTag.span)
    caption.textContent = Some("Auth")
    val select = document.createElement(HtmlTag.select)
    select.setAttribute("name", "auth")
    select.setAttribute("data-field", "auth")
    Chunk("none", "secret", "env", "provider").foreach { name =>
      val choice = document.createElement(HtmlTag.option)
      choice.setAttribute("value", name)
      choice.textContent = Some(name)
      val _ = select.appendChild(choice)
    }
    val _ = row.appendChild(caption)
    val _ = row.appendChild(select)
    val _ = parent.appendChild(row)

  private def line(parent: Element, id: String, text: String): Unit =
    val node = document.createElement(HtmlTag.p)
    node.setAttribute("id", id)
    node.textContent = Some(text)
    val _ = parent.appendChild(node)

  private def wear(node: Element, cls: CssClass): Unit =
    node.classList.add(cls.className)

  private val sheet: StyleSink = new StyleSink:
    def append(key: String, css: String): UIO[Unit] =
      ZIO.succeed {
        val found = document.head.flatMap(_.querySelector(s"""style[data-ascent-class="$key"]"""))
        found match
          case Some(style) => style.textContent = Some(css)
          case None        =>
            document.head.foreach { head =>
              val style = document.createElement(HtmlTag.style)
              style.setAttribute("data-ascent-class", key)
              style.textContent = Some(css)
              val _ = head.appendChild(style)
            }
      }

  private enum Edit:
    case Save(form: SaveModel)
    case Delete(alias: String)

  private enum Shown:
    case Waiting
    case Ready(view: ModelCatalogView, note: Option[String])
    case Broken(note: String)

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
    val all: Chunk[CssClass] = Chunk(Card, Form, Row, Names)
end ModelsView
