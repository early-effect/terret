package terret.card

import ascent.dom.*
import heddle.mcp.apps.ui.PostMessageBridge
import zio.*

/** One linked script serves both views. The document title selects which one mounts. The linker also runs this main
  * under Node, where there is no document.
  */
object CardApp extends ZIOAppDefault:
  def run =
    ZIO
      .attempt((document.getElementById("app"), document.title))
      .foldZIO(
        _ => ZIO.unit,
        {
          case (Some(root), ModelsView.Title) =>
            ZIO.scoped(ModelsView.mount(PostMessageBridge.toParent, root) *> ZIO.never)
          case (Some(root), _) =>
            ZIO.scoped(SessionView.mount(PostMessageBridge.toParent, root) *> ZIO.never)
          case (None, _) => ZIO.unit
        },
      )
