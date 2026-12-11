package terret.mcp

import heddle.endpoint.{Endpoint, SchemaDoc, SchemaField}

/** One MCP tool. `code` is the Scala its schema generates. `program` is the effect that runs it. */
final case class ToolPage(name: String, summary: String, code: String, program: String = "")

/** Scala a host reads for one tool. The function lists the input fields, so the input case class is not repeated. */
object ToolCode:
  def page(endpoint: Endpoint[?, ?, ?]): ToolPage =
    val doc     = endpoint.doc
    val name    = doc.toolName
    val summary = doc.summary.orElse(doc.description).getOrElse("")
    val input   = doc.requestBody.map(_.schema).getOrElse(SchemaDoc.Object(None, Nil, Nil))
    val output  = doc.responses
      .collectFirst { case row if row.status.isSuccess => row.schema }
      .flatten
      .getOrElse(SchemaDoc.Null)
    direct(name, summary, input, output)

  def direct(name: String, summary: String, input: SchemaDoc, output: SchemaDoc): ToolPage =
    val (in, _)  = input.unwrapOptional
    val (out, _) = output.unwrapOptional
    ToolPage(name, summary, render(name, summary, in, out))

  private def render(name: String, summary: String, input: SchemaDoc, output: SchemaDoc): String =
    val fields = input match
      case SchemaDoc.Object(_, found, _) => found
      case other                         => List(SchemaField(name = "body", doc = other, optional = false))
    val skip = input match
      case SchemaDoc.Object(Some(title), _, _) => Set(title)
      case _                                   => Set.empty
    val (fromInput, afterInput) = gather(input, skip, Set.empty, Set.empty)
    val (fromOutput, _)         = gather(output, skip, afterInput, Set.empty)
    val types                   = fromInput ++ fromOutput
    val body                    = definition(name, summary, fields, typeName(output))
    if types.isEmpty then body else body + "\n\n" + types.mkString("\n\n")

  private def definition(name: String, summary: String, fields: List[SchemaField], result: String): String =
    val note = summary.replace("*/", "* /").replace('\n', ' ').trim
    val head = if note.isEmpty then "" else s"/** $note */\n"
    val args =
      if fields.isEmpty then "()"
      else "(\n" + fields.map(field => s"  ${ident(field.name)}: ${shown(field)},").mkString("\n") + "\n)"
    head + s"def ${ident(name)}$args: $result"

  private def gather(
      doc: SchemaDoc,
      skip: Set[String],
      done: Set[String],
      stack: Set[String],
  ): (List[String], Set[String]) =
    doc match
      case SchemaDoc.Null | SchemaDoc.Boolean | SchemaDoc.Integer(_) | SchemaDoc.Number(_) | SchemaDoc.Str(_) |
          SchemaDoc.Ref(_) | SchemaDoc.Enum(None, _) =>
        (Nil, done)
      case SchemaDoc.Array(items)              => gather(items, skip, done, stack)
      case SchemaDoc.Optional(inner)           => gather(inner, skip, done, stack)
      case SchemaDoc.Enum(Some(title), values) =>
        if skip.contains(title) || done.contains(title) || stack.contains(title) then (Nil, done)
        else (List(enumDecl(title, values)), done + title)
      case SchemaDoc.OneOf(None, variants) =>
        variants.foldLeft((List.empty[String], done)) { case ((acc, seen), variant) =>
          val (more, next) = gather(variantPayload(variant), skip, seen, stack)
          (acc ++ more, next)
        }
      case SchemaDoc.OneOf(Some(title), variants) =>
        if done.contains(title) || stack.contains(title) then (Nil, done)
        else
          val (kids, seen) = variants.foldLeft((List.empty[String], done)) { case ((acc, seen), variant) =>
            val (more, next) = gather(variantPayload(variant), skip, seen, stack + title)
            (acc ++ more, next)
          }
          if skip.contains(title) then (kids, seen + title)
          else (kids :+ oneOfDecl(title, variants), seen + title)
      case SchemaDoc.Object(None, fields, _) =>
        fields.foldLeft((List.empty[String], done)) { case ((acc, seen), field) =>
          val (more, next) = gather(field.doc, skip, seen, stack)
          (acc ++ more, next)
        }
      case SchemaDoc.Object(Some(title), fields, _) =>
        if done.contains(title) || stack.contains(title) then (Nil, done)
        else
          val (kids, seen) = fields.foldLeft((List.empty[String], done)) { case ((acc, seen), field) =>
            val (more, next) = gather(field.doc, skip, seen, stack + title)
            (acc ++ more, next)
          }
          if skip.contains(title) then (kids, seen + title)
          else (kids :+ caseDecl(title, fields), seen + title)

  private def variantPayload(doc: SchemaDoc): SchemaDoc =
    doc match
      case SchemaDoc.Object(_, List(field), _) => field.doc
      case other                               => other

  private def caseDecl(title: String, fields: List[SchemaField]): String =
    if fields.isEmpty then s"final case class ${ident(title)}()"
    else
      val lines = fields.map(field => s"  ${ident(field.name)}: ${shown(field)},")
      (s"final case class ${ident(title)}(" :: lines).mkString("\n") + "\n)"

  private def enumDecl(title: String, values: List[String]): String =
    (s"enum ${ident(title)}:" :: values.map(value => s"  case ${ident(value)}")).mkString("\n")

  private def oneOfDecl(title: String, variants: List[SchemaDoc]): String =
    (s"enum ${ident(title)}:" :: variants.map(variantLine)).mkString("\n")

  private def variantLine(doc: SchemaDoc): String =
    doc match
      case SchemaDoc.Object(_, List(SchemaField(label, SchemaDoc.Object(_, fields, _), _)), _) =>
        val body = if fields.isEmpty then "" else params(fields)
        s"  case ${ident(label)}($body)"
      case SchemaDoc.Object(_, List(SchemaField(label, inner, _)), _) =>
        s"  case ${ident(label)}(${ident(label)}: ${typeName(inner)})"
      case SchemaDoc.Enum(_, values) =>
        values.map(value => s"  case ${ident(value)}").mkString("\n")
      case other =>
        s"  case ${ident(typeName(other))}"

  private def params(fields: List[SchemaField]): String =
    fields.map(field => s"${ident(field.name)}: ${shown(field)}").mkString(", ")

  private def shown(field: SchemaField): String =
    val base = typeName(field.doc)
    if field.optional then s"Option[$base]" else base

  private def typeName(doc: SchemaDoc): String =
    doc match
      case SchemaDoc.Null            => "Null"
      case SchemaDoc.Boolean         => "Boolean"
      case SchemaDoc.Integer(format) =>
        format match
          case Some("int32") => "Int"
          case _             => "Long"
      case SchemaDoc.Number(format) =>
        format match
          case Some("float") => "Float"
          case _             => "Double"
      case SchemaDoc.Str(_)                    => "String"
      case SchemaDoc.Array(items)              => s"Chunk[${typeName(items)}]"
      case SchemaDoc.Optional(inner)           => s"Option[${typeName(inner)}]"
      case SchemaDoc.Object(Some(title), _, _) => title
      case SchemaDoc.Object(None, _, _)        => "Json"
      case SchemaDoc.OneOf(Some(title), _)     => title
      case SchemaDoc.OneOf(None, _)            => "Json"
      case SchemaDoc.Enum(Some(title), _)      => title
      case SchemaDoc.Enum(None, _)             => "String"
      case SchemaDoc.Ref(name)                 => name

  private def ident(name: String): String =
    val plain =
      name.nonEmpty && (name.head.isLetter || name.head == '_') && name.forall(ch => ch.isLetterOrDigit || ch == '_')
    if plain && !keywords.contains(name) then name else s"`$name`"

  private val keywords = Set(
    "abstract",
    "case",
    "catch",
    "class",
    "def",
    "do",
    "else",
    "end",
    "enum",
    "export",
    "extends",
    "false",
    "final",
    "finally",
    "for",
    "given",
    "if",
    "implicit",
    "import",
    "lazy",
    "match",
    "new",
    "null",
    "object",
    "override",
    "package",
    "private",
    "protected",
    "return",
    "sealed",
    "super",
    "then",
    "this",
    "throw",
    "trait",
    "true",
    "try",
    "type",
    "using",
    "val",
    "var",
    "while",
    "with",
    "yield",
  )
end ToolCode

/** The MCP tools Terret exposes. A session does not have to have called one for it to be here. */
object ToolCatalog:
  def listed: zio.Chunk[ToolPage] = Jobs.toolPages

  def pages: zio.UIO[zio.Chunk[ToolPage]] =
    zio.ZIO.foreach(listed) { page =>
      ToolProgram.of(page.name).map(program => page.copy(program = program))
    }
end ToolCatalog
