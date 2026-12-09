package terret.mcp

import heddle.endpoint.Endpoint
import heddle.mcp.apps.{Grant, Shed, UiDocument, UiUri, Visibility}

import java.nio.charset.StandardCharsets
import scala.util.Using

/** The alias editor. `models` is model-visible. Save and delete are app-only. */
object ModelsApp:
  val uri: UiUri = UiUri("ui://terret/models")
  val title      = "Models"

  lazy val document: UiDocument = UiDocument(title, script)

  def shed[In, Err, Out, SIn, SErr, SOut, DIn, DErr, DOut](
      launch: Endpoint[In, Err, Out],
      save: Endpoint[SIn, SErr, SOut],
      drop: Endpoint[DIn, DErr, DOut],
  ): Shed[Grant[In, Err, Out], ("upsert_alias", "delete_alias"), (Grant[SIn, SErr, SOut], Grant[DIn, DErr, DOut])] =
    Shed(uri, title, Grant(launch, Visibility.Model))(
      (upsert_alias = Grant.app(save), delete_alias = Grant.app(drop))
    ).withPolicy(SessionCard.policy)

  private def script: String =
    Option(getClass.getResourceAsStream("/terret/session-card.js"))
      .flatMap(source => Using(source)(stream => new String(stream.readAllBytes(), StandardCharsets.UTF_8)).toOption)
      .getOrElse("")
end ModelsApp
