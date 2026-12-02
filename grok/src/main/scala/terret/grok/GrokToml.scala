package terret.grok

import org.tomlj.{Toml, TomlArray, TomlParseResult, TomlTable, TomlVersion}
import zio.{IO, ZIO}

import java.time.format.DateTimeFormatter
import java.time.{LocalDate, LocalDateTime, LocalTime, OffsetDateTime}
import java.util.List as JList

import scala.jdk.CollectionConverters.*

private[grok] object GrokToml:
  private val ambientMcp = "mcp_servers"

  // Use zio-config-toml's backing parser: ConfigProvider flattens keys and values and cannot round-trip a document.
  def withoutAmbientMcp(text: String): IO[GrokHomeError, String] =
    for
      source <- parse(text, GrokHomeError.SourceMalformed)
      kept = entries(source).filterNot(_._1 == ambientMcp)
      result <- ZIO.fromEither(render(kept, Vector.empty))
      check  <- parse(result, GrokHomeError.UnsafeRoundTrip)
      _      <- ZIO.fail(GrokHomeError.UnsafeRoundTrip).unless(matches(kept, check))
    yield result

  private def parse(text: String, error: GrokHomeError): IO[GrokHomeError, TomlParseResult] =
    ZIO.attempt(Toml.parse(text, TomlVersion.V1_0_0)).mapError(_ => error).filterOrFail(!_.hasErrors())(error)

  private type Entries = Vector[(String, Object)]
  private type Written = Either[GrokHomeError, String]

  private def entries(table: TomlTable): Entries =
    table.entrySet().asScala.iterator.map(entry => (entry.getKey, entry.getValue)).toVector.sortBy(_._1)

  private def render(fields: Entries, path: Vector[String]): Written =
    val (tables, values) = fields.partition { case (_, value) => value.isInstanceOf[TomlTable] }
    for
      body <- join(values.map((key, value) => assignment(key, value)), "\n")
      rest <- join(
        tables.map {
          case (name, table: TomlTable) =>
            val nested = path :+ name
            val header = nested.map(key).mkString(".")
            render(entries(table), nested).map(contents => s"[$header]\n$contents")
          case _ => Left(GrokHomeError.UnsafeRoundTrip)
        },
        "\n",
      )
    yield Vector(body, rest).filter(_.nonEmpty).mkString("\n")

  private def assignment(name: String, value: Object): Written =
    literal(value).map(s"${key(name)} = " + _)

  private def key(name: String): String =
    if name.matches("[a-zA-Z0-9_-]+") then name else quoted(name)

  private def quoted(text: String): String =
    "\"" + Toml.tomlEscape(text).toString.replace("\\'", "'") + "\""

  private def literal(value: Object): Written = value match
    case text: String         => Right(quoted(text))
    case i: java.lang.Long    => Right(i.toString)
    case b: java.lang.Boolean => Right(b.toString)
    case d: java.lang.Double  =>
      Right(
        if d.isNaN then "nan"
        else if d == Double.PositiveInfinity then "inf"
        else if d == Double.NegativeInfinity then "-inf"
        else d.toString
      )
    case time: OffsetDateTime => Right(DateTimeFormatter.ISO_OFFSET_DATE_TIME.format(time))
    case time: LocalDateTime  => Right(DateTimeFormatter.ISO_LOCAL_DATE_TIME.format(time))
    case date: LocalDate      => Right(DateTimeFormatter.ISO_LOCAL_DATE.format(date))
    case time: LocalTime      => Right(DateTimeFormatter.ISO_LOCAL_TIME.format(time))
    case arr: TomlArray       => join(arr.toList().asScala.toVector.map(literal), ", ").map(s => s"[$s]")
    case table: TomlTable => join(entries(table).map((key, value) => assignment(key, value)), ", ").map(s => s"{$s}")
    case _                => Left(GrokHomeError.UnsafeRoundTrip)

  private def join(parts: Vector[Written], separator: String): Written =
    parts
      .foldLeft[Either[GrokHomeError, Vector[String]]](Right(Vector.empty)) { (acc, next) =>
        for
          fields <- acc
          field  <- next
        yield fields :+ field
      }
      .map(_.mkString(separator))

  private def matches(fields: Entries, actual: TomlTable): Boolean =
    !actual.keySet().contains(ambientMcp) && fields.size == actual.size() && fields.forall { (key, expected) =>
      val found = actual.get(JList.of(key))
      (expected, found) match
        case (left: TomlTable, right: TomlTable) => Toml.equals(left, right)
        case (left: TomlArray, right: TomlArray) => Toml.equals(left, right)
        case _                                   => expected.equals(found)
    }
end GrokToml
