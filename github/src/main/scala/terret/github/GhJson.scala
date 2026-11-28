package terret.github

import zio.json.*
import zio.json.ast.Json

/** The fields a push is allowed to read. A remote URL in the payload is ignored. */
object GhJson:
  final case class RemoteBranch(blocked: Boolean, tip: Option[String])

  /** Default branch for coordinates terret already holds. `nameWithOwner` and `url` are not read. */
  def defaultBranch(raw: String, coords: GhCoordinates): Either[GhProblem, PushRepo] =
    raw.fromJson[Json] match
      case Right(root: Json.Obj) =>
        field(root, "errors") match
          case Some(Json.Arr(values)) if values.nonEmpty => Left(GhProblem.Repo)
          case _                                         =>
            repoChild(root, "data").flatMap(data => repoChild(data, "repository")).flatMap { repository =>
              default(repository).flatMap(branch => PushRepo.from(coords.owner, coords.name, branch))
            }
      case _ => Left(GhProblem.Repo)

  def remote(raw: String): Either[GhProblem, RemoteBranch] =
    raw.fromJson[Json] match
      case Right(root: Json.Obj) =>
        field(root, "errors") match
          case Some(Json.Arr(values)) if values.nonEmpty => Left(GhProblem.Lookup)
          case _                                         =>
            child(root, "data").flatMap(data => child(data, "repository")).flatMap(refOf)
      case _ => Left(GhProblem.Lookup)

  private def refOf(repository: Json.Obj): Either[GhProblem, RemoteBranch] =
    field(repository, "ref") match
      case None | Some(Json.Null) => Right(RemoteBranch(false, None))
      case Some(obj: Json.Obj)    =>
        val blocked = field(obj, "branchProtectionRule") match
          case None | Some(Json.Null) => false
          case Some(_)                => true
        tip(obj).map(sha => RemoteBranch(blocked, sha))
      case Some(_) => Left(GhProblem.Lookup)

  private def tip(ref: Json.Obj): Either[GhProblem, Option[String]] =
    field(ref, "target") match
      case None | Some(Json.Null) => Right(None)
      case Some(obj: Json.Obj)    =>
        str(obj, "oid") match
          case None      => Left(GhProblem.Lookup)
          case Some(raw) =>
            Sha.check(raw) match
              case Left(_)    => Left(GhProblem.Lookup)
              case Right(sha) => Right(Some(sha))
      case Some(_) => Left(GhProblem.Lookup)

  private def default(root: Json.Obj): Either[GhProblem, String] =
    field(root, "defaultBranchRef") match
      case Some(ref: Json.Obj) =>
        str(ref, "name") match
          case Some(name) => Right(name)
          case None       => Left(GhProblem.Repo)
      case _ => Left(GhProblem.Repo)

  private def repoChild(obj: Json.Obj, name: String): Either[GhProblem, Json.Obj] =
    field(obj, name) match
      case Some(value: Json.Obj) => Right(value)
      case _                     => Left(GhProblem.Repo)

  private def child(obj: Json.Obj, name: String): Either[GhProblem, Json.Obj] =
    field(obj, name) match
      case Some(value: Json.Obj) => Right(value)
      case _                     => Left(GhProblem.Lookup)

  private def str(obj: Json.Obj, name: String): Option[String] =
    field(obj, name) match
      case Some(Json.Str(value)) => Some(value)
      case _                     => None

  private def field(obj: Json.Obj, name: String): Option[Json] =
    obj.fields.collectFirst { case (key, value) if key == name => value }
end GhJson
