package terret.card

import ascent.dom.*
import heddle.mcp.apps.ui.{HostContext, HostStyles, HostVar, Theme}
import terret.test.NodeDom
import zio.*
import zio.test.*

object CardViewSpec extends ZIOSpecDefault:
  private val model = CardModel(
    session = "terret-0123456789abcdef",
    phase = SessionPhase.Running,
    model = "grok-4.7",
    workspace = "/Users/russ/projects/early-effect/terret",
    effective = zio.Chunk(CardPermission.ReadWorkspace, CardPermission.RunCommands),
    dropped = zio.Chunk(CardPermission.Network),
    liveness = Liveness.Live,
  )

  def spec =
    val tests = suite("card view")(
      test("renders every field, a status pill, grant chips, and a copy control") {
        for
          root <- parent
          card <- ZIO.succeed(document.createElement(HtmlTag.div))
          _    <- ZIO.succeed(root.appendChild(card))
          _    <- ZIO.succeed(CardView.render(card, Some(model), None, _ => ()))
        yield assertTrue(
          text(root, "session-state").contains("Running"),
          text(root, "liveness").contains("Live"),
          text(root, "workspace").contains(model.workspace),
          text(root, "model").contains("grok-4.7"),
          text(root, "effective").exists(t => t.contains("Read workspace") && t.contains("Run commands")),
          text(root, "dropped").contains("Network"),
          text(root, "session-id").exists(_ != model.session),
          root.querySelector("#session-id").flatMap(_.getAttribute("title")).contains(model.session),
          root.querySelector("#copy-session").isDefined,
        )
      },
      test("falls back to a clear label for a missing model") {
        for
          root <- parent
          card <- ZIO.succeed(document.createElement(HtmlTag.div))
          _    <- ZIO.succeed(root.appendChild(card))
          _    <- ZIO.succeed(CardView.render(card, Some(model.copy(model = CardDefaults.model)), None, _ => ()))
        yield assertTrue(text(root, "model").contains("default"))
      },
      test("host theme variables land on the card and dark theme is applied") {
        for
          root <- parent
          card <- ZIO.succeed(document.createElement(HtmlTag.div))
          _    <- ZIO.succeed(root.appendChild(card))
          _    <- ZIO.succeed {
            CardView.applyTheme(
              card,
              HostContext(
                theme = Some(Theme.Dark),
                styles = Some(
                  HostStyles(
                    Map(
                      HostVar.ColorBackgroundPrimary -> "#000000",
                      HostVar.ColorTextPrimary       -> "#ffffff",
                      HostVar.FontSans               -> "system-ui",
                    )
                  )
                ),
              ),
            )
          }
        yield assertTrue(
          card.getAttribute("data-theme").contains("dark"),
          card.style.getPropertyValue("--color-background-primary") == "#000000",
          card.style.getPropertyValue("--color-text-primary") == "#ffffff",
          card.style.getPropertyValue("--font-sans") == "system-ui",
        )
      },
    )
    tests @@ TestAspect.sequential @@ NodeDom.aspect @@ TestAspect.timeout(30.seconds)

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

  private def text(root: Element, id: String): Option[String] =
    root.querySelector(s"#$id").flatMap(_.textContent)
end CardViewSpec
