package terret.app.watch

import zio.json.*
import zio.json.ast.Json

/** The text a tool view shows for one call. A program is the command or code the tool would run. */
object ToolBody:
  final case class Shown(text: String, code: Boolean)

  private val programs = Set("execute", "bash", "terminal")

  def of(name: String, input: Json): Shown =
    val kind    = string(input, "kind").getOrElse("")
    val program = string(input, "command").orElse(string(input, "cmd")).orElse(string(input, "code"))
    if codeName(name) || codeName(kind) || program.isDefined then Shown(program.getOrElse(render(input)), code = true)
    else Shown(render(input), code = false)

  private def codeName(raw: String): Boolean =
    programs.contains(raw.trim.toLowerCase)

  private def string(json: Json, name: String): Option[String] =
    json match
      case obj: Json.Obj =>
        direct(obj, name).orElse(obj.fields.flatMap((_, child) => string(child, name)).headOption)
      case _ => None

  private def direct(obj: Json.Obj, name: String): Option[String] =
    obj.fields.collectFirst { case (key, Json.Str(text)) if key == name && text.nonEmpty => text }

  private def render(json: Json): String =
    json match
      case Json.Null                          => ""
      case Json.Obj(fields) if fields.isEmpty => ""
      case other                              => other.toJson
end ToolBody
