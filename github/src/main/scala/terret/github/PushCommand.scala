package terret.github

import zio.Chunk

/** The git invocation for one push. The credential helper is a fixed command. The token is not an argument. */
final case class PushInvoke(url: String, refspec: String, argv: Chunk[String])

object PushCommand:
  val DefaultQuery: String =
    "query($owner:String!,$name:String!){repository(owner:$owner,name:$name){defaultBranchRef{name}}}"

  val Query: String =
    "query($owner:String!,$name:String!,$ref:String!){repository(owner:$owner,name:$name){" +
      "ref(qualifiedName:$ref){target{oid}branchProtectionRule{pattern}}}}"

  def prepare(repo: PushRepo, branch: String): Either[GhProblem, PushInvoke] =
    for
      _    <- PushRepo.from(repo.owner, repo.name, repo.defaultBranch)
      name <- BranchName.check(branch)
      spec = s"refs/heads/$name:refs/heads/$name"
      argv = git(Chunk("push", "--no-verify", "--recurse-submodules=no", repo.https, spec))
      _ <- force(argv, spec)
    yield PushInvoke(repo.https, spec, argv)

  /** Default branch of the configured repository. The arguments do not name a workspace remote. */
  def defaultArgs(coords: GhCoordinates): Chunk[String] =
    Chunk(
      "gh",
      "api",
      "graphql",
      "-f",
      s"owner=${coords.owner}",
      "-f",
      s"name=${coords.name}",
      "-f",
      s"query=$DefaultQuery",
    )

  def remoteArgs(repo: PushRepo, branch: String): Either[GhProblem, Chunk[String]] =
    for
      _    <- PushRepo.from(repo.owner, repo.name, repo.defaultBranch)
      name <- BranchName.check(branch)
    yield Chunk(
      "gh",
      "api",
      "graphql",
      "-f",
      s"owner=${repo.owner}",
      "-f",
      s"name=${repo.name}",
      "-f",
      s"ref=refs/heads/$name",
      "-f",
      s"query=$Query",
    )

  /** Fetch into a fixed local ref. The destination is not the branch, and the refspec has no `+`. */
  def fetch(repo: PushRepo, branch: String): Either[GhProblem, Chunk[String]] =
    for
      _    <- PushRepo.from(repo.owner, repo.name, repo.defaultBranch)
      name <- BranchName.check(branch)
    yield git(
      Chunk(
        "fetch",
        "--no-tags",
        "--recurse-submodules=no",
        "--no-write-fetch-head",
        repo.https,
        s"refs/heads/$name:refs/terret/tip",
      )
    )

  def ancestor(older: String, newer: String): Either[GhProblem, Chunk[String]] =
    for
      past    <- Sha.check(older)
      present <- Sha.check(newer)
    yield git(Chunk("merge-base", "--is-ancestor", past, present))

  def init(template: String, repo: String): Chunk[String] =
    Chunk("git", "init", "--bare", "-q", s"--template=$template", repo)

  private def git(args: Chunk[String]): Chunk[String] =
    Chunk("git") ++ config ++ args

  // An empty helper clears helpers from config. The next value is the only one. Redirects stay off.
  private val config: Chunk[String] =
    Chunk(
      "-c",
      "core.hooksPath=/dev/null",
      "-c",
      "core.sshCommand=",
      "-c",
      "credential.helper=",
      "-c",
      "credential.helper=!gh auth git-credential",
      "-c",
      "http.proxy=",
      "-c",
      "https.proxy=",
      "-c",
      "http.extraHeader=",
      "-c",
      "http.followRedirects=false",
      "-c",
      "protocol.file.allow=never",
      "-c",
      "protocol.ext.allow=never",
      "-c",
      "push.followTags=false",
      "-c",
      "submodule.recurse=false",
    )

  private def force(argv: Chunk[String], spec: String): Either[GhProblem, Unit] =
    if spec.startsWith("+") || argv.exists(forced) then Left(GhProblem.Force) else Right(())

  private def forced(arg: String): Boolean =
    arg == "--force" || arg == "--force-with-lease" || arg.startsWith("--force=") || arg.startsWith("+refs/")
end PushCommand
