package terret.app.watch

import heddle.http.{Body, MediaType, Response, Status}

import java.nio.charset.StandardCharsets

/** `/watch.js`. The bytes are the link of `terret.app.watch.Client`, classpath resource `terret/watch.js`.
  *
  * That file is build output and is not source. Nothing here writes it. Until a link copies it, the route is 404 and
  * the body is [[Missing]], which is not a script.
  */
object WatchScript:
  val Missing = "watch script is missing"

  def response: Response =
    source match
      case Some(script) =>
        Response(Status.Ok).withBody(Body.text(script, MediaType.JavascriptUtf8))
      case None =>
        Response(Status.NotFound).withBody(Body.text(Missing, MediaType.TextUtf8))

  private def source: Option[String] =
    Option(getClass.getResourceAsStream("/terret/watch.js")).map(read)

  private def read(in: java.io.InputStream): String =
    val bytes =
      try in.readAllBytes()
      finally
        try in.close()
        catch case _: java.io.IOException => ()
    new String(bytes, StandardCharsets.UTF_8)
end WatchScript
