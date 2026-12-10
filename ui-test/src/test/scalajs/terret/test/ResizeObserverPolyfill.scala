package terret.test

import scala.annotation.unused
import scala.scalajs.js
import scala.scalajs.js.annotation.{JSExport, JSExportTopLevel}

/** jsdom has no `ResizeObserver`. Ascent's MCP mount always constructs the DOM one, so this test root supplies a
  * constructor that never reports a size.
  */
@JSExportTopLevel("ResizeObserver")
final class ResizeObserverPolyfill(@unused callback: js.Function):
  @JSExport
  def observe(target: js.Any): Unit = ()

  @JSExport
  def unobserve(target: js.Any): Unit = ()

  @JSExport
  def disconnect(): Unit = ()
end ResizeObserverPolyfill
