package terret.test

import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal
import zio.{IO, UIO, ZIO}
import zio.test.TestAspect

/** Shared only by the build's Scala.js test roots. Browser link products never include Node or jsdom. */
object NodeDom:
  enum Error:
    case Load(kind: String)

  private val names = List(
    "window",
    "document",
    "DOMParser",
    "Node",
    "Element",
    "HTMLElement",
    "HTMLInputElement",
    "HTMLTextAreaElement",
    "HTMLSelectElement",
    "HTMLFormElement",
    "HTMLButtonElement",
    "SubmitEvent",
    "PageTransitionEvent",
    "FormData",
    "File",
    "Event",
    "KeyboardEvent",
    "MouseEvent",
    "ShadowRoot",
  )

  private final case class Opened(window: js.Dynamic, saved: List[(String, js.Dynamic)]):
    def close: UIO[Unit] = ZIO.succeed {
      window.close()
      saved.foreach { (name, descriptor) =>
        if js.isUndefined(descriptor) then
          val _ = js.Dynamic.global.Reflect.deleteProperty(js.Dynamic.global.globalThis, name)
        else
          val _ = js.Dynamic.global.Object.defineProperty(js.Dynamic.global.globalThis, name, descriptor)
      }
    }

  val aspect = TestAspect.aroundAllWith(open)(_.close)

  private def open: IO[Error, Opened] =
    ZIO.uninterruptible {
      for
        window <- ZIO
          .attempt {
            val module = Require("jsdom")
            js.Dynamic
              .newInstance(module.JSDOM)(
                "<!doctype html><html><body></body></html>",
                js.Dynamic.literal(url = "http://localhost/", pretendToBeVisual = true),
              )
              .window
          }
          .mapError(error => Error.Load(error.getClass.getName))
        saved <- ZIO
          .attempt {
            names.map(name =>
              name -> js.Dynamic.global.Object.getOwnPropertyDescriptor(js.Dynamic.global.globalThis, name)
            )
          }
          .mapError(error => Error.Load(error.getClass.getName))
          .onError(_ => ZIO.succeed(window.close()).unit)
        opened = Opened(window, saved)
        _ <- ZIO
          .attempt {
            names.foreach { name =>
              val value = if name == "window" then window else window.selectDynamic(name)
              val _     = js.Dynamic.global.Object.defineProperty(
                js.Dynamic.global.globalThis,
                name,
                js.Dynamic.literal(value = value, configurable = true, writable = true),
              )
            }
          }
          .mapError(error => Error.Load(error.getClass.getName))
          .onError(_ => opened.close)
      yield opened
    }

  @js.native
  @JSGlobal("require")
  private object Require extends js.Object:
    def apply(name: String): js.Dynamic = js.native
end NodeDom
