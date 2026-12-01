package terret.git

import zio.{Chunk, IO, ZIO}

import java.io.{IOException, UncheckedIOException}
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{FileAlreadyExistsException, Files, InvalidPathException, LinkOption, Path}

/** Creates and validates linked checkouts without granting the checkout root access to the project. */
object SessionWorktree:
  /** Opens the requested branch in the managed root, reusing an existing checkout only when Git registers it there. */
  def open(
      project: Option[Path],
      checkoutRoot: WorktreeRoot,
      repo: Path,
      request: WorktreeRequest,
  ): IO[WorktreeError, Path] =
    for
      checked <- ZIO.fromEither(GitRef.checked(request))
      fence   <- boundary(project, checkoutRoot)
      source  <- repository(fence, repo)
      default <- defaultBranch(source.path)
      _       <- require(!checked.branch.equalsIgnoreCase(default), WorktreeError.Protected)
      _       <- commit(source.path, checked.base)
      name    <- ZIO.fromOption(Option(source.path.getFileName)).orElseFail(WorktreeError.NotRepository)
      dest    <- safepath(fence, fence.checkout.resolve(name).resolve(checked.branch.replace('/', '-')))
      rows    <- listed(source.path)
      row     <- branchRow(rows, checked.branch)
      opened  <- row match
        case Some(row) => reuse(fence, source, dest, row, checked.branch)
        case None      => fresh(fence, source, dest, checked)
    yield opened

  /** Returns the canonical path of a managed, reciprocally registered linked checkout. */
  def managed(project: Path, checkoutRoot: WorktreeRoot, workspace: Path): IO[WorktreeError, Path] =
    for
      fence    <- boundary(Some(project), checkoutRoot)
      checkout <- registration(fence, workspace)
      rows     <- listed(checkout.path)
      row      <- linkedRow(fence, rows, checkout.path)
      stable   <- registration(fence, row.path)
      _        <- same(stable.path, checkout.path, WorktreeError.NotManaged)
      _        <- same(stable.git.admin, checkout.git.admin, WorktreeError.NotManaged)
    yield stable.path

  /** Removes the checkout, not its branch. A prune failure means deletion already happened. Pruning clears expired
    * registration metadata for the entire repository.
    */
  def remove(
      project: Option[Path],
      checkoutRoot: WorktreeRoot,
      repo: Path,
      target: Path,
      policy: WorktreeRemoval,
  )(guard: Path => IO[WorktreeError, Unit]): IO[WorktreeError, Path] =
    for
      fence  <- boundary(project, checkoutRoot)
      source <- repository(fence, repo)
      inProject = GitLayout.strictlyInside(fence.project, target) || GitLayout.strictlyInside(fence.realProject, target)
      _ <- io(Files.exists(target) && Files.isSameFile(target, source.path))
        .flatMap(isMain => require(!isMain, WorktreeError.MainWorktree))
        .when(inProject)
      reg     <- registeredTarget(fence, source, target)
      pinned  <- identity(source, reg.checkout)
      _       <- safeConfig(source.path) *> safeConfig(reg.checkout.path)
      _       <- checkPolicy(reg.checkout.path, policy)
      removed <- ZIO.uninterruptible {
        for
          _       <- verifyIdentity(source, reg.checkout, pinned)
          _       <- guard(reg.checkout.path)
          origin  <- repository(fence, repo)
          _       <- require(origin == source, WorktreeError.NotManaged)
          current <- registeredTarget(fence, origin, target)
          _       <- require(reg == current, WorktreeError.NotManaged)
          _       <- verifyIdentity(origin, current.checkout, pinned)
          _       <- safeConfig(origin.path) *> safeConfig(current.checkout.path)
          _       <- checkPolicy(current.checkout.path, policy)
          _       <- verifyIdentity(origin, current.checkout, pinned)
          _       <- removeCheckout(origin, current, policy)
          pruned  <- git(origin.path, Chunk("worktree", "prune", "--expire=now")).mapError(_ =>
            WorktreeError.PruneFailed
          )
          _ <- require(pruned.code == 0, WorktreeError.PruneFailed)
        yield current.checkout.path
      }
    yield removed

  private[git] def scrub(env: java.util.Map[String, String]): Unit = GitCommand.scrub(env)

  private def boundary(project: Option[Path], root: WorktreeRoot): IO[WorktreeError, Boundary] =
    for
      configured <- ZIO.fromOption(project).orElseFail(WorktreeError.NoRoot)
      _          <- require(configured.isAbsolute && GitLayout.plain(configured), WorktreeError.Escaped)
      actual     <- real(configured, WorktreeError.Failed)
      checkout   <- root.canonical(project).mapError(WorktreeError.InvalidRoot(_))
    yield Boundary(configured, actual, root, checkout)

  private def repository(fence: Boundary, repo: Path): IO[WorktreeError, Source] =
    for
      _ <- require(
        GitLayout.strictlyInside(fence.project, repo) || GitLayout.strictlyInside(fence.realProject, repo),
        WorktreeError.Escaped,
      )
      path   <- real(repo, WorktreeError.NotRepository)
      _      <- require(GitLayout.strictlyInside(fence.realProject, path), WorktreeError.Escaped)
      top    <- gitPath(path, "--show-toplevel", WorktreeError.NotRepository)
      _      <- same(top, path, WorktreeError.NotRepository)
      gitDir <- gitPathOutput(path, "--git-common-dir", WorktreeError.NotRepository)
      _      <- require(
        GitLayout.strictlyInside(fence.realProject, gitDir) || GitLayout.strictlyInside(fence.project, gitDir),
        WorktreeError.Escaped,
      )
      common <- real(gitDir, WorktreeError.NotRepository)
      _      <- require(GitLayout.strictlyInside(fence.realProject, common), WorktreeError.Escaped)
      admin  <- gitPath(path, "--git-dir", WorktreeError.NotRepository)
      _      <- same(admin, common, WorktreeError.NotRepository)
    yield Source(path, common)

  private def safepath(fence: Boundary, target: Path): IO[WorktreeError, Path] =
    io(WorktreeRoot.descendant(fence.root.path, fence.checkout, target)).flatMap(ZIO.fromEither)

  private def registration(fence: Boundary, target: Path): IO[WorktreeError, Registration] =
    for
      root   <- fence.root.canonical(Some(fence.project)).mapError(WorktreeError.InvalidRoot(_))
      _      <- require(root == fence.checkout, WorktreeError.Escaped)
      safe   <- safepath(fence, target)
      exists <- io(Files.isDirectory(safe, LinkOption.NOFOLLOW_LINKS))
      _      <- require(exists, WorktreeError.NotManaged)
      path   <- real(safe, WorktreeError.NotManaged)
      _      <- require(GitLayout.strictlyInside(fence.checkout, path), WorktreeError.Escaped)
      _      <- noCheckoutAncestor(fence.checkout, path)
      result <- GitLayout.locate(path, Some(fence.project), Some(fence.root.path)).mapError {
        case GitFault.Escaped                                                                 => WorktreeError.Escaped
        case GitFault.Unreadable | GitFault.BadPointer | GitFault.Mismatch | GitFault.BadPath =>
          WorktreeError.NotManaged
      }
      git <- ZIO.fromOption(result).orElseFail(WorktreeError.NotManaged)
    yield Registration(path, git)

  private def registeredTarget(fence: Boundary, source: Source, target: Path): IO[WorktreeError, RemovalTarget] =
    for
      checkout   <- registration(fence, target)
      _          <- same(checkout.git.common, source.common, WorktreeError.WrongRepository)
      rows       <- listed(source.path)
      main       <- ZIO.fromOption(rows.headOption).orElseFail(WorktreeError.Failed)
      _          <- same(main.path, source.path, WorktreeError.NotRepository)
      row        <- linkedRow(fence, rows, checkout.path)
      _          <- require(!row.locked, WorktreeError.Locked)
      registered <- registration(fence, row.path)
      _          <- same(registered.path, checkout.path, WorktreeError.NotManaged)
      _          <- same(registered.git.common, source.common, WorktreeError.WrongRepository)
    yield RemovalTarget(registered, row.path)

  private def linkedRow(fence: Boundary, rows: Chunk[WorktreeRow], checkout: Path): IO[WorktreeError, WorktreeRow] =
    ZIO
      .filter(rows.drop(1)) { row =>
        safepath(fence, row.path)
          .flatMap(safe => io(Files.exists(safe) && Files.isSameFile(safe, checkout)))
          .catchSome { case WorktreeError.Escaped => ZIO.succeed(false) }
      }
      .flatMap { matches =>
        matches.toList match
          case only :: Nil => ZIO.succeed(only)
          case _           => ZIO.fail(WorktreeError.NotManaged)
      }

  private def identity(source: Source, checkout: Registration): IO[WorktreeError, Chunk[Object]] =
    val entries = Chunk(
      source.path,
      source.path.resolve(".git"),
      source.common,
      checkout.path,
      checkout.path.resolve(".git"),
      checkout.git.admin,
      checkout.git.admin.resolve("gitdir"),
      checkout.git.admin.resolve("commondir"),
    )
    ZIO.foreach(entries) { path =>
      io(Files.readAttributes(path, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS), WorktreeError.NotManaged)
        .flatMap { info =>
          require(!info.isSymbolicLink, WorktreeError.NotManaged) *>
            ZIO.fromOption(Option(info.fileKey())).orElseFail(WorktreeError.NotManaged)
        }
    }

  private def verifyIdentity(source: Source, checkout: Registration, expected: Chunk[Object]): IO[WorktreeError, Unit] =
    identity(source, checkout).flatMap(actual => require(actual == expected, WorktreeError.NotManaged))

  private def removeCheckout(source: Source, target: RemovalTarget, policy: WorktreeRemoval): IO[WorktreeError, Unit] =
    val prefix = Chunk("worktree", "remove")
    val args   = policy match
      case WorktreeRemoval.CleanOnly => prefix
      case WorktreeRemoval.Force     => prefix :+ "--force"
    // Use Git's verified registration spelling, never the caller's path or a basename lookup.
    def remove: IO[WorktreeError, Boolean] =
      git(source.path, args ++ Chunk("--", target.registered.toString)).map(_.code == 0)
    policy match
      case WorktreeRemoval.Force     => remove.flatMap(require(_, WorktreeError.Failed))
      case WorktreeRemoval.CleanOnly =>
        remove.flatMap { removed =>
          if removed then ZIO.unit
          else safeConfig(target.checkout.path) *> clean(target.checkout.path) *> ZIO.fail(WorktreeError.Failed)
        }

  private def checkPolicy(path: Path, policy: WorktreeRemoval): IO[WorktreeError, Unit] =
    noNestedCheckout(path) *> (policy match
      case WorktreeRemoval.CleanOnly => clean(path)
      case WorktreeRemoval.Force     => ZIO.unit)

  private def noCheckoutAncestor(root: Path, checkout: Path): IO[WorktreeError, Unit] =
    def clear(parent: Path): Boolean =
      if parent == root then true
      else Files.notExists(parent.resolve(".git"), LinkOption.NOFOLLOW_LINKS) && Option(parent.getParent).exists(clear)
    io(Option(checkout.getParent).exists(clear)).flatMap(require(_, WorktreeError.NestedCheckout))

  private def noNestedCheckout(checkout: Path): IO[WorktreeError, Unit] =
    io {
      val matches = Files.find(
        checkout,
        Int.MaxValue,
        (entry, _) =>
          entry != checkout.resolve(".git") && Option(entry.getFileName).exists(_.toString.equalsIgnoreCase(".git")),
      )
      try matches.findFirst().isEmpty
      finally matches.close()
    }.flatMap(require(_, WorktreeError.NestedCheckout))

  private def clean(path: Path): IO[WorktreeError, Unit] =
    for
      tracked <- git(path, Chunk("ls-files", "-v", "--stage", "-z"))
      entries <- records(tracked, WorktreeError.Failed)
      // Non-H tags can hide modifications; gitlinks can load unvetted submodule configuration in status.
      _ <- require(
        entries.forall(entry => entry.startsWith("H ") && !entry.startsWith("H 160000 ")),
        WorktreeError.Dirty,
      )
      status <- git(
        path,
        Chunk("status", "--porcelain=v1", "-z", "--ignore-submodules=none", "--untracked-files=normal", "--ignored"),
      )
      _ <- require(status.code == 0, WorktreeError.Failed)
      _ <- require(status.text.isEmpty, WorktreeError.Dirty)
    yield ()

  private def safeConfig(path: Path): IO[WorktreeError, Unit] =
    for
      output <- git(path, Chunk("config", "--no-includes", "--null", "--name-only", "--list"))
      keys   <- records(output, WorktreeError.UnsafeGitConfig)
      _      <- require(!keys.exists(unsafeConfigKey), WorktreeError.UnsafeGitConfig)
    yield ()

  private def unsafeConfigKey(key: String): Boolean =
    val filter = key.startsWith("filter.") &&
      (key.endsWith(".clean") || key.endsWith(".smudge") || key.endsWith(".process"))
    filter || key == "core.worktree" || key == "include.path" ||
    (key.startsWith("includeif.") && key.endsWith(".path"))

  private def records(output: GitCommand.Output, error: WorktreeError): IO[WorktreeError, Chunk[String]] =
    require(output.code == 0 && (output.text.isEmpty || output.text.endsWith("\u0000")), error)
      .as(Chunk.fromArray(output.text.split("\u0000", -1)).dropRight(1))

  private def reuse(
      fence: Boundary,
      source: Source,
      dest: Path,
      row: WorktreeRow,
      branch: String,
  ): IO[WorktreeError, Path] =
    for
      opened <- accept(fence, source, row, branch)
      exists <- io(Files.exists(dest, LinkOption.NOFOLLOW_LINKS))
      _      <- same(opened, dest, WorktreeError.Occupied).when(exists)
    yield opened

  private def fresh(fence: Boundary, source: Source, dest: Path, checked: CheckedRef): IO[WorktreeError, Path] =
    for
      exists <- io(Files.exists(dest, LinkOption.NOFOLLOW_LINKS))
      _      <- require(!exists, WorktreeError.Occupied)
      branch <- git(source.path, Chunk("show-ref", "--verify", "--quiet", "refs/heads/" + checked.branch))
      _      <- require(branch.code != 0, WorktreeError.BranchTaken)
      _      <- require(branch.code == 1, WorktreeError.Failed)
      _      <- fence.root.materialize(Some(fence.project), fence.checkout).mapError(WorktreeError.InvalidRoot(_))
      parent <- ZIO.fromOption(Option(dest.getParent)).orElseFail(WorktreeError.Escaped)
      _      <- makeBucket(parent)
      safe   <- safepath(fence, dest)
      taken  <- io(Files.exists(safe, LinkOption.NOFOLLOW_LINKS))
      _      <- require(!taken, WorktreeError.Occupied)
      _      <- noCheckoutAncestor(fence.checkout, safe)
      _      <- safeConfig(source.path)
      opened <- add(fence, source, safe, checked)
    yield opened

  private def add(fence: Boundary, source: Source, dest: Path, checked: CheckedRef): IO[WorktreeError, Path] =
    val created = for
      added <- git(
        source.path,
        Chunk("worktree", "add", "--quiet", "-b", checked.branch, "--", dest.toString, checked.base),
      )
      _      <- require(added.code == 0, WorktreeError.Failed)
      rows   <- listed(source.path)
      picked <- branchRow(rows, checked.branch)
      row    <- ZIO.fromOption(picked).orElseFail(WorktreeError.Failed)
      opened <- accept(fence, source, row, checked.branch)
      _      <- same(opened, dest, WorktreeError.Failed)
    yield opened

    // Failed Git mutations may have created a ref or checkout. Retain them for operator inspection.
    created.catchAll { _ =>
      git(source.path, Chunk("show-ref", "--verify", "--quiet", "refs/heads/" + checked.branch))
        .zip(io(Files.exists(dest, LinkOption.NOFOLLOW_LINKS)))
        .mapError(_ => WorktreeError.AddIncomplete)
        .flatMap { (branch, exists) =>
          ZIO.fail(if branch.code == 1 && !exists then WorktreeError.Failed else WorktreeError.AddIncomplete)
        }
    }.uninterruptible
  end add

  private def makeBucket(path: Path): IO[WorktreeError, Unit] =
    io {
      try WorktreeRoot.privateDirectory(path)
      catch case _: FileAlreadyExistsException => ()
      !Files.isSymbolicLink(path) && Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS)
    }.flatMap(require(_, WorktreeError.Escaped))

  private def accept(fence: Boundary, source: Source, row: WorktreeRow, branch: String): IO[WorktreeError, Path] =
    for
      checkout <- registration(fence, row.path)
      _        <- same(checkout.git.common, source.common, WorktreeError.WrongRepository)
      head     <- line(checkout.path, Chunk("symbolic-ref", "--quiet", "HEAD"), WorktreeError.BranchTaken)
      _        <- require(head == "refs/heads/" + branch, WorktreeError.BranchTaken)
    yield checkout.path

  private def defaultBranch(repo: Path): IO[WorktreeError, String] =
    line(repo, Chunk("symbolic-ref", "--quiet", "--short", "HEAD"), WorktreeError.Detached)

  private def commit(repo: Path, base: String): IO[WorktreeError, Unit] =
    git(repo, Chunk("rev-parse", "--verify", "--quiet", "--end-of-options", base + "^{commit}"))
      .flatMap(result => require(result.code == 0, WorktreeError.MissingBase))

  private def listed(repo: Path): IO[WorktreeError, Chunk[WorktreeRow]] =
    git(repo, Chunk("worktree", "list", "--porcelain", "-z")).flatMap { output =>
      require(output.code == 0, WorktreeError.Failed) *> ZIO.fromEither(porcelain(output.text))
    }

  private def branchRow(rows: Chunk[WorktreeRow], branch: String): IO[WorktreeError, Option[WorktreeRow]] =
    val ref = "refs/heads/" + branch
    rows.filter(_.branch.contains(ref)).toList match
      case only :: Nil => ZIO.succeed(Some(only))
      case Nil         => ZIO.none
      case _           => ZIO.fail(WorktreeError.Failed)

  private def porcelain(text: String): Either[WorktreeError, Chunk[WorktreeRow]] =
    val blocks = text.split("\u0000\u0000", -1).filter(_.nonEmpty)
    blocks.foldLeft[Either[WorktreeError, Chunk[WorktreeRow]]](Right(Chunk.empty)) { (acc, block) =>
      for
        rows <- acc
        row  <- rowOf(block.split("\u0000", -1).toList)
      yield rows.appended(row)
    }

  private def rowOf(lines: List[String]): Either[WorktreeError, WorktreeRow] = lines match
    case first :: rest if first.startsWith("worktree ") =>
      val branch = rest.find(_.startsWith("branch ")).map(_.drop("branch ".length))
      val locked = rest.exists(line => line == "locked" || line.startsWith("locked "))
      parsePath(first.drop("worktree ".length)).flatMap { path =>
        if branch.exists(ref => ref.startsWith("refs/heads/") && !ref.exists(illegal)) ||
          (branch.isEmpty && (rest.contains("detached") || rest.contains("bare")))
        then Right(WorktreeRow(path, branch, locked))
        else Left(WorktreeError.Failed)
      }
    case _ => Left(WorktreeError.Failed)

  private def gitPath(repo: Path, flag: String, error: WorktreeError): IO[WorktreeError, Path] =
    gitPathOutput(repo, flag, error).flatMap(real(_, error))

  private def gitPathOutput(repo: Path, flag: String, error: WorktreeError): IO[WorktreeError, Path] =
    line(repo, Chunk("rev-parse", "--path-format=absolute", flag), error)
      .flatMap(raw => ZIO.fromEither(parsePath(raw)).mapError(_ => error))

  private def parsePath(raw: String): Either[WorktreeError, Path] =
    if raw.exists(illegal) then Left(WorktreeError.Failed)
    else
      try
        val path = Path.of(raw)
        if path.isAbsolute && GitLayout.plain(path) then Right(path) else Left(WorktreeError.Failed)
      catch case _: InvalidPathException => Left(WorktreeError.Failed)

  private def line(repo: Path, args: Chunk[String], error: WorktreeError): IO[WorktreeError, String] =
    git(repo, args).flatMap { output =>
      val text = output.text.stripSuffix("\n").stripSuffix("\r")
      require(output.code == 0 && text.nonEmpty && !text.exists(illegal), error).as(text)
    }

  private def git(repo: Path, args: Chunk[String]): IO[WorktreeError, GitCommand.Output] =
    GitCommand.run(repo, args, 1024 * 1024, WorktreeError.Failed: WorktreeError)

  private def io[A](effect: => A, failed: WorktreeError = WorktreeError.Failed): IO[WorktreeError, A] =
    ZIO.attemptBlocking(effect).refineOrDie {
      case _: IOException | _: UncheckedIOException | _: SecurityException | _: InvalidPathException =>
        failed
    }

  private def real(path: Path, failed: WorktreeError): IO[WorktreeError, Path] = io(path.toRealPath(), failed)

  private def same(left: Path, right: Path, error: WorktreeError): IO[WorktreeError, Unit] =
    io(Files.isSameFile(left, right), error).flatMap(require(_, error))

  private def require(ok: Boolean, error: WorktreeError): IO[WorktreeError, Unit] =
    if ok then ZIO.unit else ZIO.fail(error)

  private def illegal(char: Char): Boolean = char < ' ' || char == '\u007f'

  private final case class Boundary(project: Path, realProject: Path, root: WorktreeRoot, checkout: Path)
  private final case class Source(path: Path, common: Path)
  private final case class Registration(path: Path, git: WorktreeGit)
  private final case class RemovalTarget(checkout: Registration, registered: Path)
  private final case class WorktreeRow(path: Path, branch: Option[String], locked: Boolean)
end SessionWorktree
