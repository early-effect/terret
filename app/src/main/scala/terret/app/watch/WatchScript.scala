package terret.app.watch

import heddle.http.{Body, MediaType, Response, Status}

import java.nio.charset.StandardCharsets

/** `/watch.js` serves the Scala.js client staged by the app's build. */
object WatchScript:
  val Missing = "watch script is missing"

  def response: Response =
    source match
      case Some(script) =>
        Response(Status.Ok).withBody(Body.text(script, MediaType.JavascriptUtf8))
      case None =>
        Response(Status.NotFound).withBody(Body.text(Missing, MediaType.TextUtf8))

  private def source: Option[String] =
    Option(getClass.getResourceAsStream("/terret/watch-client.js")).map(read)

  private def read(in: java.io.InputStream): String =
    val bytes =
      try in.readAllBytes()
      finally
        try in.close()
        catch case _: java.io.IOException => ()
    new String(bytes, StandardCharsets.UTF_8)
end WatchScript
