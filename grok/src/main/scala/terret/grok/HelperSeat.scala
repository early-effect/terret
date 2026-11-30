package terret.grok

import terret.permission.{Ceiling, Permission}
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.{Chunk, UIO}

import java.nio.file.Path

/** The parent session's confinement. A helper is this value, not a wider one. */
private[grok] final case class Confinement(
    workspace: Path,
    reads: Chunk[Path],
    writes: Chunk[Path],
    exec: Chunk[Path],
    hosts: Set[String],
    temp: Option[Path],
    allow: Set[Permission],
)

/** A spawn request named something the parent session does not have. */
private[grok] enum SeatFault:
  case Wider(field: String)

  def explain: String =
    val sentence = this match
      case Wider("reads")  => "reads are"
      case Wider("writes") => "writes are"
      case Wider(field)    => s"$field is"
    s"spawn_subagent $sentence wider than the session"
end SeatFault

/** `spawn_subagent` is admitted only inside the parent seat. The seat returned is that parent. */
private[grok] object HelperSeat:
  def isSpawn(tool: Json.Obj, kind: String): Boolean =
    names(tool, kind).exists(spawnName)

  def requested(params: Json): Boolean =
    toolOf(params).exists(tool => isSpawn(tool, JsonFields.str(tool, "kind").getOrElse("")))

  def callId(params: Json): Option[String] =
    toolOf(params).flatMap(tool => JsonFields.str(tool, "toolCallId").filter(_.nonEmpty))

  def confine(
      workspace: Workspace,
      readRoots: Chunk[Workspace],
      writeRoots: Chunk[Workspace],
      ceiling: Ceiling,
      network: NetworkPolicy,
      temp: Option[Path],
  ): Confinement =
    val root   = workspace.path.normalize
    val reads  = distinct((workspace +: readRoots).map(_.path.normalize))
    val writes =
      if ceiling.allow.contains(Permission.WriteWorkspace) then
        distinct((workspace +: writeRoots).map(_.path.normalize))
      else Chunk.empty
    val hosts =
      if ceiling.allow.contains(Permission.Network) then network.hosts.map(normalizeHost)
      else Set.empty
    Confinement(root, reads, writes, Chunk(root), hosts, temp.map(_.normalize), ceiling.allow)

  def seated(
      workspace: Workspace,
      readRoots: Chunk[Workspace],
      writeRoots: Chunk[Workspace],
      ceiling: Ceiling,
      network: NetworkPolicy,
      sandbox: ShellSandbox,
      home: Path,
      tool: Json.Obj,
  ): UIO[Either[SeatFault, Confinement]] =
    sandbox.launchEnv.map { env =>
      val parent = confine(
        workspace,
        readRoots,
        writeRoots,
        ceiling,
        network,
        env.get(terret.proc.ChildEnv.TmpDir).flatMap(text => FileRoots.lexical(text, workspace.path, home)),
      )
      admit(parent, tool, ceiling, home)
    }

  /** The helper seat is `parent`. A request that names something outside it is refused. */
  def admit(parent: Confinement, tool: Json.Obj, ceiling: Ceiling, home: Path): Either[SeatFault, Confinement] =
    objects(tool).foldLeft[Either[SeatFault, Confinement]](Right(parent)) { (acc, obj) =>
      acc.flatMap(_ => check(parent, obj, ceiling, home))
    }

  def spawnName(raw: String): Boolean =
    val folded = raw.trim.toLowerCase.replace("-", "_").replace(" ", "")
    folded == "spawn_subagent" || folded == "spawnsubagent"

  private def check(
      parent: Confinement,
      obj: Json.Obj,
      ceiling: Ceiling,
      home: Path,
  ): Either[SeatFault, Confinement] =
    isolation(obj)
      .orElse(execAt(parent, obj, home, "cwd"))
      .orElse(execAt(parent, obj, home, "workspace"))
      .orElse(paths(parent, parent.reads, obj, "reads", home, "readRoots", "read_roots", "reads"))
      .orElse(paths(parent, parent.writes, obj, "writes", home, "writeRoots", "write_roots", "writes"))
      .orElse(paths(parent, parent.exec, obj, "exec", home, "execRoots", "exec_roots", "exec"))
      .orElse(network(parent, obj, ceiling))
      .orElse(temp(parent, obj, home))
      .orElse(allow(parent, obj)) match
      case Some(fault) => Left(fault)
      case None        => Right(parent)

  private def isolation(obj: Json.Obj): Option[SeatFault] =
    JsonFields.field(obj, "isolation") match
      case None                 => None
      case Some(Json.Str(text)) =>
        val folded = text.trim.toLowerCase
        if folded.isEmpty || folded == "none" then None else Some(SeatFault.Wider("isolation"))
      case Some(_) => Some(SeatFault.Wider("isolation"))

  private def execAt(parent: Confinement, obj: Json.Obj, home: Path, key: String): Option[SeatFault] =
    JsonFields.field(obj, key).flatMap {
      case Json.Str(text) if text.isEmpty                             => None
      case Json.Str(text) if covered(parent, parent.exec, text, home) => None
      case _                                                          => Some(SeatFault.Wider("exec"))
    }

  private def paths(
      parent: Confinement,
      roots: Chunk[Path],
      obj: Json.Obj,
      label: String,
      home: Path,
      keys: String*
  ): Option[SeatFault] =
    val faults = Chunk.fromIterable(keys).flatMap { key =>
      JsonFields.field(obj, key) match
        case Some(json) =>
          entries(json) match
            case None        => Chunk(SeatFault.Wider(label))
            case Some(texts) =>
              if texts.exists(text => !covered(parent, roots, text, home)) then Chunk(SeatFault.Wider(label))
              else Chunk.empty
        case None => Chunk.empty
    }
    faults.headOption

  private def covered(parent: Confinement, roots: Chunk[Path], text: String, home: Path): Boolean =
    FileRoots.lexical(text, parent.workspace, home) match
      case Some(path) => roots.exists(root => path.startsWith(root))
      case None       => false

  private def network(parent: Confinement, obj: Json.Obj, ceiling: Ceiling): Option[SeatFault] =
    val flagged = JsonFields.field(obj, "network") match
      case Some(Json.Bool(true)) if !ceiling.allow.contains(Permission.Network) => Some(SeatFault.Wider("network"))
      case Some(Json.Bool(_))                                                   => None
      case Some(json)                                                           => unlisted(parent, json)
      case None                                                                 => None
    flagged.orElse(JsonFields.field(obj, "hosts").flatMap(unlisted(parent, _)))

  private def unlisted(parent: Confinement, json: Json): Option[SeatFault] =
    entries(json) match
      case None        => Some(SeatFault.Wider("network"))
      case Some(hosts) =>
        hosts.find(host => !parent.hosts.contains(normalizeHost(host))).map(_ => SeatFault.Wider("network"))

  private def temp(parent: Confinement, obj: Json.Obj, home: Path): Option[SeatFault] =
    val faults = Chunk("temp", "tmpdir", "TMPDIR").flatMap { key =>
      JsonFields.field(obj, key) match
        case None       => Chunk.empty
        case Some(json) =>
          entries(json) match
            case None        => Chunk(SeatFault.Wider("temp"))
            case Some(texts) =>
              if texts.exists(text => !sameTemp(parent, text, home)) then Chunk(SeatFault.Wider("temp"))
              else Chunk.empty
      end match
    }
    faults.headOption

  private def sameTemp(parent: Confinement, text: String, home: Path): Boolean =
    FileRoots.lexical(text, parent.workspace, home) match
      case Some(path) => parent.temp.contains(path)
      case None       => false

  private def allow(parent: Confinement, obj: Json.Obj): Option[SeatFault] =
    val faults = Chunk("allow", "permissions").flatMap { key =>
      JsonFields.field(obj, key) match
        case None       => Chunk.empty
        case Some(json) =>
          entries(json) match
            case None        => Chunk(SeatFault.Wider("allow"))
            case Some(names) =>
              if names.exists(name => !granted(parent, name)) then Chunk(SeatFault.Wider("allow"))
              else Chunk.empty
      end match
    }
    faults.headOption

  private def granted(parent: Confinement, name: String): Boolean =
    Permission.values.find(_.productPrefix == name) match
      case Some(permission) => parent.allow.contains(permission)
      case None             => false

  private def entries(json: Json): Option[Chunk[String]] =
    json match
      case Json.Str(text) if text.nonEmpty => Some(Chunk(text))
      case Json.Str(_)                     => Some(Chunk.empty)
      case Json.Arr(values)                =>
        values.foldLeft(Option(Chunk.empty[String])) { (acc, value) =>
          acc.flatMap { got =>
            value match
              case Json.Str(text) if text.nonEmpty => Some(got :+ text)
              case Json.Str(_)                     => Some(got)
              case _                               => None
          }
        }
      case _ => None

  private def normalizeHost(host: String): String =
    host.toLowerCase.stripSuffix(".")

  private def objects(tool: Json.Obj): Chunk[Json.Obj] =
    val raw    = JsonFields.field(tool, "rawInput").flatMap(JsonFields.obj)
    val nested = raw.flatMap(obj => JsonFields.field(obj, "tool_input").flatMap(JsonFields.obj))
    Chunk(tool) ++ Chunk.fromIterable(raw.toList ++ nested.toList)

  private def names(tool: Json.Obj, kind: String): Chunk[String] =
    Chunk(
      JsonFields.str(tool, "name"),
      JsonFields.str(tool, "toolName"),
      JsonFields.str(tool, "title"),
      metaName(tool),
      variant(tool),
      rawToolName(tool),
      Some(kind).filter(_.nonEmpty),
    ).flatten

  private def metaName(tool: Json.Obj): Option[String] =
    JsonFields.field(tool, "_meta").flatMap(JsonFields.obj).flatMap { meta =>
      JsonFields
        .field(meta, "x.ai/tool")
        .flatMap(JsonFields.obj)
        .flatMap(found => JsonFields.str(found, "name").filter(_.nonEmpty))
    }

  private def variant(tool: Json.Obj): Option[String] =
    JsonFields
      .field(tool, "rawInput")
      .flatMap(JsonFields.obj)
      .flatMap(raw => JsonFields.str(raw, "variant").filter(_.nonEmpty))

  private def rawToolName(tool: Json.Obj): Option[String] =
    JsonFields
      .field(tool, "rawInput")
      .flatMap(JsonFields.obj)
      .flatMap(raw => JsonFields.str(raw, "tool_name").filter(_.nonEmpty))

  private def toolOf(params: Json): Option[Json.Obj] =
    JsonFields.obj(params).flatMap(JsonFields.field(_, "toolCall")).flatMap(JsonFields.obj)

  private def distinct(paths: Chunk[Path]): Chunk[Path] =
    paths.foldLeft(Chunk.empty[Path])((acc, path) => if acc.contains(path) then acc else acc :+ path)
end HelperSeat
