package terret.app.watch

import terret.catalog.BaseUrl
import zio.json.*
import zio.json.ast.Json
import zio.Chunk

/** SSO profiles and the Bedrock invoke allowlist. Callers supply the file text and the JSON. Nothing here starts a
  * process.
  */
object BedrockGrant:
  val DefaultProfile: String   = "us-dev"
  val PolicyUnreadable: String = "the role policy could not be read"
  val LoginFailed: String      = "the login did not finish"

  final case class Profile(name: String, role: String, region: Option[String])

  final case class Grant(ids: Chunk[(String, String)], wildRegions: Chunk[String], denied: Chunk[String])

  object Grant:
    val empty: Grant = Grant(Chunk.empty, Chunk.empty, Chunk.empty)

  def parse(text: String): Chunk[Profile] =
    val (open, done) = text.split("\n", -1).foldLeft((Option.empty[Draft], List.empty[Profile])) { (state, line) =>
      val (draft, acc) = state
      val raw          = line.takeWhile(_ != '#').trim
      if raw.isEmpty then state else section(draft, acc, raw)
    }
    Chunk.fromIterable(flush(open, done).reverse)

  def choose(profiles: Chunk[Profile], asked: Option[String], env: Option[String]): Either[String, Profile] =
    asked.map(_.trim).filter(_.nonEmpty) match
      case Some(name) => token(name).flatMap(ok => profiles.find(_.name == ok).toRight("profile is not an sso profile"))
      case None       =>
        val preferred = env.flatMap(raw => token(raw).toOption).flatMap(name => profiles.find(_.name == name))
        preferred.orElse(profiles.find(_.name == DefaultProfile)).orElse(profiles.headOption).toRight("no sso profile")

  def token(raw: String): Either[String, String] =
    val text = raw.trim
    if text.nonEmpty && text.length <= 128 && !text.startsWith("-") && text.forall(okToken) then Right(text)
    else Left("profile is not a single token")

  def loginArgv(profile: String): Either[String, List[String]] =
    token(profile).map(name => List("aws", "sso", "login", "--profile", name))

  def identityArgv(profile: String): Either[String, List[String]] =
    token(profile).map(name => List("aws", "sts", "get-caller-identity", "--profile", name, "--output", "json"))

  def profilesArgv(region: String, profile: String): Either[String, List[String]] =
    for
      place <- ModelLists.region(region)
      name  <- token(profile)
    yield List(
      "aws",
      "bedrock",
      "list-inference-profiles",
      "--region",
      place,
      "--profile",
      name,
      "--output",
      "json",
    )

  def attachedArgv(profile: String, role: String): Either[String, List[String]] =
    iam(profile, role, "list-attached-role-policies")

  def inlineArgv(profile: String, role: String): Either[String, List[String]] =
    iam(profile, role, "list-role-policies")

  def policyArgv(profile: String, arn: String): Either[String, List[String]] =
    for
      name <- token(profile)
      id   <- arnOf(arn)
    yield List("aws", "iam", "get-policy", "--policy-arn", id, "--profile", name, "--output", "json")

  def versionArgv(profile: String, arn: String, version: String): Either[String, List[String]] =
    for
      name  <- token(profile)
      id    <- arnOf(arn)
      which <- token(version)
    yield List(
      "aws",
      "iam",
      "get-policy-version",
      "--policy-arn",
      id,
      "--version-id",
      which,
      "--profile",
      name,
      "--output",
      "json",
    )

  def inlineDocArgv(profile: String, role: String, policy: String): Either[String, List[String]] =
    for
      name <- token(profile)
      who  <- token(role)
      doc  <- token(policy)
    yield List(
      "aws",
      "iam",
      "get-role-policy",
      "--role-name",
      who,
      "--policy-name",
      doc,
      "--profile",
      name,
      "--output",
      "json",
    )

  def attachedArns(raw: String): Either[String, Chunk[String]] =
    objects(raw, "AttachedPolicies").map(_.flatMap(obj => stringField(obj, "PolicyArn")))

  def defaultVersion(raw: String): Either[String, String] =
    raw.fromJson[Json] match
      case Right(obj: Json.Obj) =>
        field(obj, "Policy").collect { case nested: Json.Obj => stringField(nested, "DefaultVersionId") }.flatten match
          case Some(version) => token(version)
          case None          => Left(PolicyUnreadable)
      case _ => Left(PolicyUnreadable)

  def inlineNames(raw: String): Either[String, Chunk[String]] =
    raw.fromJson[Json] match
      case Right(obj: Json.Obj) =>
        field(obj, "PolicyNames") match
          case Some(Json.Arr(values)) => Right(values.collect { case Json.Str(name) => name })
          case None                   => Right(Chunk.empty)
          case Some(_)                => Left(PolicyUnreadable)
      case _ => Left(PolicyUnreadable)

  /** The role name inside an assumed-role ARN. The session name is dropped. */
  def roleName(raw: String): Option[String] =
    raw.fromJson[Json].toOption.flatMap {
      case obj: Json.Obj =>
        obj.fields.collectFirst { case ("Arn", Json.Str(arn)) => arn }.flatMap { arn =>
          val marker = ":assumed-role/"
          val at     = arn.indexOf(marker)
          if at < 0 then None
          else
            val rest = arn.substring(at + marker.length)
            val name = rest.takeWhile(_ != '/')
            token(name).toOption
        }
      case _ => None
    }

  def policies(documents: Chunk[String]): Grant =
    documents.foldLeft(Grant.empty) { (grant, raw) =>
      raw.fromJson[Json].toOption match
        case Some(json) => merge(grant, statements(json))
        case None       => grant
    }

  def broad(grant: Grant, region: String): Boolean =
    !grant.denied.contains("*") && (grant.wildRegions.contains("*") || grant.wildRegions.contains(region))

  def visible(grant: Grant, region: String, catalog: Chunk[String]): Chunk[String] =
    if grant.denied.contains("*") then Chunk.empty
    else
      val denied   = grant.denied.toSet
      val named    = grant.ids.collect { case (place, id) if place == "*" || place == region => id }
      val fromWild = if broad(grant, region) then catalog else Chunk.empty
      (fromWild ++ named.filter(catalog.contains)).filterNot(denied.contains).distinct.sorted

  /** One availability read. The model id is a single token, so it never reaches a shell. */
  def availabilityArgv(region: String, profile: String, model: String): Either[String, List[String]] =
    for
      place <- Either.cond(realRegion(region), region, "region")
      name  <- token(profile)
      id    <- modelId(model)
    yield List(
      "aws",
      "bedrock",
      "get-foundation-model-availability",
      "--model-id",
      id,
      "--region",
      place,
      "--profile",
      name,
      "--output",
      "json",
    )

  /** What one availability document says. `Unknown` is not treated as denied. */
  def availability(raw: String): Access =
    raw.fromJson[Json].toOption.collect { case obj: Json.Obj => obj } match
      case None      => Access.Unknown
      case Some(obj) =>
        val auth      = stringField(obj, "authorizationStatus")
        val entitled  = stringField(obj, "entitlementAvailability")
        val place     = stringField(obj, "regionAvailability")
        val agreement = field(obj, "agreementAvailability").collect { case nested: Json.Obj =>
          stringField(nested, "status")
        }.flatten
        if auth.isEmpty && entitled.isEmpty && place.isEmpty then Access.Unknown
        else if auth.contains("NOT_AUTHORIZED") || entitled.contains("NOT_AVAILABLE") ||
          place.contains("NOT_AVAILABLE")
        then Access.Blocked
        else if agreement.contains("NOT_AVAILABLE") || agreement.contains("ERROR") || agreement.contains("PENDING")
        then Access.Blocked
        else if auth.contains("AUTHORIZED") && entitled.contains("AVAILABLE") && place.contains("AVAILABLE") then
          Access.Usable
        else Access.Unknown

  enum Access:
    case Usable, Blocked, Unknown

  def regions(grant: Grant, profileRegion: Option[String]): Chunk[String] =
    val named = grant.ids.map(_._1).filter(_ != "*") ++ grant.wildRegions.filter(_ != "*") ++ profileRegion
    val found = named.distinct.filter(realRegion)
    if found.isEmpty then Chunk(ModelLists.DefaultRegion) else found.sorted

  /** An OpenAI base for an id the catalog can store. Anthropic Messages has none. */
  def saveBase(model: String, region: String): Option[String] =
    val id = model.trim
    if anthropic(id) then None
    else if id.startsWith("openai.") then ModelLists.mantle(region).toOption
    else runtime(region)

  def anthropic(id: String): Boolean =
    id.startsWith("us.anthropic.") || id.startsWith("anthropic.") || id.startsWith("eu.anthropic.") ||
      id.startsWith("global.anthropic.")

  def realRegion(raw: String): Boolean =
    ModelLists.region(raw).isRight && raw.count(_ == '-') >= 2 && raw.exists(_.isDigit)

  private def runtime(region: String): Option[String] =
    ModelLists.region(region).toOption.flatMap { token =>
      BaseUrl.from(s"https://bedrock-runtime.$token.amazonaws.com/openai/v1").toOption.map(_.value)
    }

  private def iam(profile: String, role: String, command: String): Either[String, List[String]] =
    for
      name <- token(profile)
      who  <- token(role)
    yield List("aws", "iam", command, "--role-name", who, "--profile", name, "--output", "json")

  private def arnOf(raw: String): Either[String, String] =
    val text = raw.trim
    if text.startsWith("arn:") && text.length <= 512 && !text.exists(_.isWhitespace) then Right(text)
    else Left("policy arn")

  private def modelId(raw: String): Either[String, String] =
    val text = raw.trim
    if text.nonEmpty && text.length <= 140 && !text.startsWith("-") && text.forall(okModel) then Right(text)
    else Left("model")

  private def okToken(ch: Char): Boolean =
    ch.isLetterOrDigit || ch == '-' || ch == '_' || ch == '.'

  private def okModel(ch: Char): Boolean =
    okToken(ch) || ch == ':' || ch == '/'

  private def section(
      draft: Option[Draft],
      acc: List[Profile],
      raw: String,
  ): (Option[Draft], List[Profile]) =
    header(raw) match
      case Some(name)                  => (Some(Draft(name, "", None, sso = false)), flush(draft, acc))
      case None if raw.startsWith("[") => (None, flush(draft, acc))
      case None                        =>
        draft match
          case None    => (None, acc)
          case Some(d) => (Some(assign(d, raw)), acc)

  private final case class Draft(name: String, role: String, region: Option[String], sso: Boolean)

  private def flush(draft: Option[Draft], acc: List[Profile]): List[Profile] =
    draft match
      case Some(d) if d.sso && token(d.name).isRight => Profile(d.name, d.role, d.region.filter(realRegion)) :: acc
      case _                                         => acc

  private def header(raw: String): Option[String] =
    if raw.startsWith("[") && raw.endsWith("]") then
      val body = raw.substring(1, raw.length - 1).trim
      if body.startsWith("profile ") then Some(body.substring("profile ".length).trim)
      else if body == "default" then Some("default")
      else None
    else None

  private def assign(draft: Draft, raw: String): Draft =
    val eq = raw.indexOf('=')
    if eq < 0 then draft
    else
      val key   = raw.substring(0, eq).trim
      val value = raw.substring(eq + 1).trim
      key match
        case "sso_role_name" => draft.copy(role = value, sso = true)
        case "sso_session"   => draft.copy(sso = true)
        case "region"        => draft.copy(region = Some(value))
        case _               => draft

  private def statements(json: Json): Chunk[Json.Obj] =
    document(json) match
      case None      => Chunk.empty
      case Some(obj) =>
        field(obj, "Statement") match
          case Some(Json.Arr(values)) => values.collect { case item: Json.Obj => item }
          case Some(item: Json.Obj)   => Chunk(item)
          case _                      => Chunk.empty

  private def document(json: Json): Option[Json.Obj] =
    json match
      case obj: Json.Obj =>
        field(obj, "PolicyDocument").orElse(field(obj, "PolicyVersion").flatMap {
          case version: Json.Obj => field(version, "Document")
          case _                 => None
        }) match
          case Some(nested: Json.Obj)  => Some(nested)
          case Some(Json.Str(encoded)) =>
            encoded.fromJson[Json].toOption.orElse(decode(encoded).fromJson[Json].toOption).collect {
              case obj: Json.Obj =>
                obj
            }
          case Some(_) => None
          case None    => Some(obj)
      case _ => None

  private def decode(raw: String): String =
    scala.util.Try(java.net.URLDecoder.decode(raw, java.nio.charset.StandardCharsets.UTF_8)).getOrElse(raw)

  private def merge(grant: Grant, statements: Chunk[Json.Obj]): Grant =
    statements.foldLeft(grant) { (acc, statement) =>
      if !invoke(statement) then acc
      else
        val effect = field(statement, "Effect").collect { case Json.Str(value) => value.toLowerCase }
        val refs   = field(statement, "Resource").fold(Chunk.empty[String])(resources)
        effect match
          case Some("deny")  => acc.copy(denied = acc.denied ++ refs.flatMap(denyOf))
          case Some("allow") =>
            val (wild, ids) = refs.foldLeft((acc.wildRegions, acc.ids)) { (soFar, resource) =>
              allowOf(resource) match
                case Some(Left(region))      => (soFar._1 :+ region, soFar._2)
                case Some(Right(region, id)) => (soFar._1, soFar._2 :+ (region -> id))
                case None                    => soFar
            }
            acc.copy(ids = ids, wildRegions = wild)
          case _ => acc
    }

  private def invoke(statement: Json.Obj): Boolean =
    val actions = field(statement, "Action").fold(Chunk.empty[String])(strings)
    actions.exists { action =>
      val name = action.trim
      name == "*" || name == "bedrock:*" || name == "bedrock:InvokeModel" ||
      name == "bedrock:InvokeModelWithResponseStream" || name == "bedrock:Converse"
    }

  private def denyOf(resource: String): Chunk[String] =
    allowOf(resource) match
      case Some(Left(_))           => Chunk("*")
      case Some(Right(_, id))      => Chunk(id)
      case None if resource == "*" => Chunk("*")
      case None                    => Chunk.empty

  /** Left is a wildcard region (`*` means every region). Right is one id in a region. */
  private def allowOf(resource: String): Option[Either[String, (String, String)]] =
    if resource == "*" then Some(Left("*"))
    else
      val marker = ":bedrock:"
      val at     = resource.indexOf(marker)
      if at < 0 then None
      else
        val rest   = resource.substring(at + marker.length)
        val region = rest.takeWhile(_ != ':')
        val kind   = rest.substring(math.min(rest.length, region.length + 1))
        val id     = kind.dropWhile(_ != '/').drop(1)
        if region.isEmpty then None
        else if id.isEmpty || id.contains('*') then Some(Left(if region == "*" then "*" else region))
        else Some(Right(region -> id))

  private def resources(json: Json): Chunk[String] =
    strings(json)

  private def strings(json: Json): Chunk[String] =
    json match
      case Json.Str(value)  => Chunk(value)
      case Json.Arr(values) => values.collect { case Json.Str(value) => value }
      case _                => Chunk.empty

  private def objects(raw: String, name: String): Either[String, Chunk[Json.Obj]] =
    raw.fromJson[Json] match
      case Right(obj: Json.Obj) =>
        field(obj, name) match
          case Some(Json.Arr(values)) => Right(values.collect { case item: Json.Obj => item })
          case None                   => Right(Chunk.empty)
          case Some(_)                => Left(PolicyUnreadable)
      case _ => Left(PolicyUnreadable)

  private def stringField(obj: Json.Obj, name: String): Option[String] =
    field(obj, name).collect { case Json.Str(value) => value }

  private def field(obj: Json.Obj, name: String): Option[Json] =
    obj.fields.collectFirst { case (key, value) if key == name => value }
end BedrockGrant
