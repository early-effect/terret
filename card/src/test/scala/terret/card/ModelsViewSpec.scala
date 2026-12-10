package terret.card

import ascent.dom.*
import heddle.mcp.apps.ui.*
import heddle.mcp.protocol.{CallToolResult, Implementation, Message, Methods, RpcError}
import terret.catalog.{Alias, BaseUrl, Provider, ShownAuth, UpstreamModel, Worker}
import terret.test.NodeDom
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

object ModelsViewSpec extends ZIOSpecDefault:
  private val catalog = ModelCatalogView(
    Chunk(
      ListedModel(
        alias = Alias("fast"),
        provider = Provider.OpenAi(BaseUrl("https://api.example")),
        upstream = UpstreamModel("grok"),
        auth = ShownAuth.NoAuth,
        worker = Worker.Unset,
      )
    )
  )

  def spec =
    val tests = cases
    tests @@ TestAspect.sequential @@ NodeDom.aspect @@ TestAspect.timeout(30.seconds)

  private def cases = suite("models view")(
    test("a ready catalog paints the alias and the save control") {
      framed { (root, peer) =>
        for
          _    <- ModelsView.mount(peer.view, root)
          _    <- launch(peer.host)
          _    <- painted(root, "fast")
          text <- ZIO.succeed(root.textContent)
          html <- ZIO.succeed(root.innerHTML match
            case value: String => value
            case _             => "")
        yield assertTrue(
          text.exists(_.contains("fast")),
          text.exists(_.contains("Save alias")),
          html.contains("data-control=\"save-alias\""),
        )
      }
    },
    test("a failed save paints the status text") {
      framed { (root, peer) =>
        for
          _      <- ModelsView.mount(peer.view, root)
          _      <- launch(peer.host)
          _      <- painted(root, "Save alias")
          _      <- ZIO.succeed(pressSave(root))
          _      <- painted(root, "could not save")
          status <- ZIO.succeed(root.querySelector("#model-status").flatMap(_.textContent))
        yield assertTrue(status.contains("could not save"))
      }
    },
  )

  private final case class Peer(view: ViewPort, host: ViewPort)

  private def framed[E](use: (Element, Peer) => ZIO[Scope, E, TestResult]): ZIO[Any, E, TestResult] =
    ZIO.scoped {
      for
        root <- parent
        ends <- ViewPort.pair
        (view, host) = ends
        peer         = Peer(view, host)
        _      <- answer(peer).forkScoped
        result <- use(root, peer)
      yield result
    }

  private def launch(host: ViewPort) =
    for
      structured <- obj(catalog)
      _          <- host.send(HostNotification.ToolInput(Json.Obj()).message)
      _          <- host.send(HostNotification.ToolResult(CallToolResult(Chunk.empty, Some(structured))).message)
    yield ()

  private def answer(peer: Peer) =
    peer.host.receive.foreach {
      case Message.Request(id, method, _) =>
        method match
          case "ui/initialize" =>
            initBody.flatMap(body => peer.host.send(Message.Result(id, body)))
          case Methods.CallTool =>
            peer.host.send(Message.Error(Some(id), RpcError.methodNotFound(method)))
          case _ =>
            peer.host.send(Message.Error(Some(id), RpcError.methodNotFound(method)))
      case _ => ZIO.unit
    }

  private def painted(root: Element, expected: String): UIO[Unit] =
    (ZIO.yieldNow *> ZIO.succeed(root.textContent)).repeatUntil(_.exists(_.contains(expected))).unit

  private def pressSave(root: Element): Unit =
    root.querySelector("[data-control='save-alias']").foreach {
      case button: HTMLButtonElement => button.click()
      case _                         => ()
    }

  private def parent: ZIO[Scope, Nothing, Element] =
    ZIO.acquireRelease(ZIO.succeed {
      val div = document.createElement(HtmlTag.div)
      document.documentElement.foreach { node =>
        val _ = node.appendChild(div)
      }
      div
    })(div =>
      ZIO.succeed(div.parentNode.foreach { node =>
        val _ = node.removeChild(div)
      })
    )

  private def obj[A: JsonEncoder](value: A): IO[JsonError, Json.Obj] =
    ZIO.fromEither(value.toJsonAST).mapError(JsonError.Message(_)).flatMap {
      case body: Json.Obj => ZIO.succeed(body)
      case _              => ZIO.fail(JsonError.Message("expected a JSON object"))
    }

  private def initBody: IO[JsonError, Json.Obj] =
    obj(
      InitializeResult(
        UiProtocol.Version,
        Implementation("host", "1"),
        HostCapabilities(experimental = None),
        HostContext.empty,
      )
    )
end ModelsViewSpec
