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
    home = Some("/Users/russ"),
    effective = zio.Chunk(CardPermission.ReadWorkspace, CardPermission.RunCommands),
    dropped = zio.Chunk(CardPermission.Network),
    liveness = Liveness.Live,
    reason = None,
    progress = Some(CardActivity(Some("running ./histos test"), java.lang.System.currentTimeMillis() - 252000L)),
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
          text(root, "workspace").contains("~/projects/early-effect/terret"),
          root.querySelector("#workspace").flatMap(_.getAttribute("title")).contains(model.workspace),
          text(root, "model").contains("grok-4.7"),
          text(root, "effective").exists(t => t.contains("Read workspace") && t.contains("Run commands")),
          text(root, "dropped").contains("Network"),
          text(root, "session-id").exists(_ != model.session),
          root.querySelector("#session-id").flatMap(_.getAttribute("title")).contains(model.session),
          root.querySelector("#copy-session").isDefined,
          text(root, "now").exists(_.contains("running ./histos test")),
          text(root, "elapsed").exists(t => t.matches("[0-9]+m [0-9]{2}s") || t.matches("[0-9]+s")),
        )
      },
      test("a failed card shows the reason under the pill with a tooltip") {
        val failed = model.copy(
          phase = SessionPhase.Failed,
          reason = Some("permission denied by the workspace policy"),
          progress = None,
        )
        for
          root <- parent
          card <- ZIO.succeed(document.createElement(HtmlTag.div))
          _    <- ZIO.succeed(root.appendChild(card))
          _    <- ZIO.succeed(CardView.render(card, Some(failed), None, _ => ()))
        yield assertTrue(
          text(root, "session-state").contains("Failed"),
          text(root, "session-outcome").contains("permission denied by the workspace policy"),
          root.querySelector("#session-outcome").flatMap(_.getAttribute("title")) == failed.reason,
          text(root, "liveness").contains("Ended"),
          !text(root, "liveness").exists(_.contains("Live")),
        )
      },
      test("completed and cancelled cards show their outcome line and an ended marker") {
        val completed = model.copy(phase = SessionPhase.Completed, reason = Some("Turn finished"), progress = None)
        val cancelled = model.copy(phase = SessionPhase.Cancelled, reason = Some("Cancelled"), progress = None)
        for
          root   <- parent
          first  <- ZIO.succeed(document.createElement(HtmlTag.div))
          _      <- ZIO.succeed(root.appendChild(first))
          _      <- ZIO.succeed(CardView.render(first, Some(completed), None, _ => ()))
          second <- ZIO.succeed(document.createElement(HtmlTag.div))
          _      <- ZIO.succeed(root.appendChild(second))
          _      <- ZIO.succeed(CardView.render(second, Some(cancelled), None, _ => ()))
        yield assertTrue(
          text(first, "session-outcome").contains("The turn finished successfully."),
          text(first, "liveness").contains("Ended"),
          text(second, "session-outcome").contains("The turn was cancelled."),
          text(second, "liveness").contains("Ended"),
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
