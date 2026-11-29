package terret.git

import terret.proc.ChildEnv
import zio.{Chunk, IO, UIO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, InvalidPathException, LinkOption, Path}
import scala.jdk.CollectionConverters.*

/** Creates or reuses one linked worktree beside a repository, then returns the path a session can open.
  *
  * `SessionWorktree.open(Some(root), repo, WorktreeRequest("fix/sandbox", "main"))` checks the names, places
  * `<repo>-fix-sandbox` under `root`, and runs `git worktree add` with an argument vector. A path or branch that
  * already exists is refused unless that path is already this repository's worktree for that branch.
  */
object SessionWorktree:
  def open(root: Option[Path], repo: Path, request: WorktreeRequest): IO[WorktreeError, Path] =
    ZIO.fromEither(GitRef.checked(request)).flatMap { checked =>
      root match
        case None       => ZIO.fail(WorktreeError.NoRoot)
        case Some(path) => place(path, repo, checked)
    }

  /** Drops git location and config-injection variables, then pins the null git config. */
  private[git] def scrub(env: java.util.Map[String, String]): Unit =
    val keys = Chunk.from(env.keySet.asScala).filter(drop)
    keys.foreach(key => env.remove(key))
    ChildEnv.isolateGit(env)
    env.put("GIT_TERMINAL_PROMPT", "0")

  private def place(root: Path, repo: Path, checked: CheckedRef): IO[WorktreeError, Path] =
    val lexicalRoot = root.normalize
    val lexicalRepo = repo.normalize
    if !held(lexicalRoot, lexicalRepo) then ZIO.fail(WorktreeError.Escaped)
    else
      for
        realRoot <- real(lexicalRoot, WorktreeError.Failed)
        realRepo <- real(lexicalRepo, WorktreeError.NotRepository)
        _        <- inside(realRoot, realRepo)
        dest     <- intended(lexicalRoot, realRoot, lexicalRepo, slug(checked.branch))
        source   <- repository(lexicalRepo, realRepo, realRoot)
        _        <- forbidden(checked.branch, source.defaultBranch)
        _        <- commit(lexicalRepo, checked.base)
        rows     <- listed(lexicalRepo)
        picked   <- branchRow(rows, checked.branch)
        opened   <- picked match
          case Some(row) => reuse(lexicalRoot, realRoot, dest, row, source.common, checked.branch)
          case None      => fresh(lexicalRoot, realRoot, lexicalRepo, dest, checked, source.common)
      yield opened

  private def held(root: Path, repo: Path): Boolean =
    GitLayout.strictlyInside(root, repo) && plain(root.toString)

  private def inside(root: Path, child: Path): IO[WorktreeError, Unit] =
    if GitLayout.strictlyInside(root, child) then ZIO.unit else ZIO.fail(WorktreeError.Escaped)

  private def intended(root: Path, realRoot: Path, repo: Path, slug: String): IO[WorktreeError, Path] =
    named(repo).flatMap { (parent, name) =>
      val dest = parent.resolve(name + "-" + slug).normalize
      if !GitLayout.strictlyInside(root, dest) || !plain(dest.toString) then ZIO.fail(WorktreeError.Escaped)
      else
        ZIO
          .attemptBlocking(resolveDest(realRoot, dest))
          .refineOrDie { case _: IOException | _: SecurityException | _: InvalidPathException =>
            WorktreeError.Failed
          }
          .flatMap(ZIO.fromEither)
    }

  private def named(repo: Path): IO[WorktreeError, (Path, String)] =
    ZIO.fromEither {
      Option(repo.getParent).zip(Option(repo.getFileName).map(_.toString).filter(fileName)) match
        case Some(parent -> name) => Right((parent, name))
        case None                 => Left(WorktreeError.Escaped)
    }

  private def fileName(name: String): Boolean =
    name.nonEmpty && name != "." && name != ".." && !name.contains("/")

  private def resolveDest(realRoot: Path, dest: Path): Either[WorktreeError, Path] =
    if Files.isSymbolicLink(dest) then Left(WorktreeError.Escaped)
    else
      Option(dest.getParent).zip(Option(dest.getFileName)) match
        case Some((parent, name)) =>
          val resolved = parent.toRealPath().resolve(name).normalize
          if GitLayout.strictlyInside(realRoot, resolved) then Right(dest) else Left(WorktreeError.Escaped)
        case None => Left(WorktreeError.Escaped)

  private def repository(repo: Path, realRepo: Path, realRoot: Path): IO[WorktreeError, Source] =
    for
      insideTree <- git(repo, Chunk("rev-parse", "--is-inside-work-tree"))
      _          <- when(insideTree.code == 0 && insideTree.text.trim == "true", WorktreeError.NotRepository)
      topLine    <- line(
        repo,
        Chunk("rev-parse", "--path-format=absolute", "--show-toplevel"),
        WorktreeError.NotRepository,
      )
      top        <- real(Path.of(topLine), WorktreeError.NotRepository)
      _          <- same(top, realRepo, WorktreeError.NotRepository)
      commonLine <- line(
        repo,
        Chunk("rev-parse", "--path-format=absolute", "--git-common-dir"),
        WorktreeError.NotRepository,
      )
      common  <- real(Path.of(commonLine), WorktreeError.Failed)
      _       <- inside(realRoot, common)
      default <- defaultBranch(repo)
    yield Source(common, default)

  private def defaultBranch(repo: Path): IO[WorktreeError, String] =
    git(repo, Chunk("symbolic-ref", "--quiet", "--short", "HEAD")).flatMap { text =>
      if text.code != 0 then ZIO.fail(WorktreeError.Detached)
      else ZIO.fromEither(single(text.text)).mapError(_ => WorktreeError.Detached)
    }

  private def forbidden(branch: String, defaultBranch: String): IO[WorktreeError, Unit] =
    if branch.equalsIgnoreCase(defaultBranch) then ZIO.fail(WorktreeError.Protected) else ZIO.unit

  private def commit(repo: Path, base: String): IO[WorktreeError, Unit] =
    git(repo, Chunk("rev-parse", "--verify", "--quiet", "--end-of-options", base + "^{commit}")).flatMap { text =>
      if text.code == 0 then ZIO.unit else ZIO.fail(WorktreeError.MissingBase)
    }

  private def fresh(
      root: Path,
      realRoot: Path,
      repo: Path,
      dest: Path,
      checked: CheckedRef,
      common: Path,
  ): IO[WorktreeError, Path] =
    occupied(dest).flatMap {
      case true  => ZIO.fail(WorktreeError.Occupied)
      case false =>
        taken(repo, checked.branch).flatMap {
          case true  => ZIO.fail(WorktreeError.BranchTaken)
          case false => create(root, realRoot, repo, dest, checked, common)
        }
    }

  private def occupied(dest: Path): IO[WorktreeError, Boolean] =
    ZIO
      .attemptBlocking(Files.exists(dest, LinkOption.NOFOLLOW_LINKS))
      .refineOrDie { case _: IOException | _: SecurityException =>
        WorktreeError.Failed
      }

  private def taken(repo: Path, branch: String): IO[WorktreeError, Boolean] =
    git(repo, Chunk("show-ref", "--verify", "--quiet", "refs/heads/" + branch)).map(_.code == 0)

  private def create(
      root: Path,
      realRoot: Path,
      repo: Path,
      dest: Path,
      checked: CheckedRef,
      common: Path,
  ): IO[WorktreeError, Path] =
    val args = Chunk("worktree", "add", "--quiet", "-b", checked.branch, dest.toString, checked.base)
    git(repo, args).flatMap { text =>
      if text.code != 0 then ZIO.fail(WorktreeError.Failed)
      else confirm(root, realRoot, repo, dest, checked.branch, common).tapError(_ => remove(repo, dest))
    }

  private def confirm(
      root: Path,
      realRoot: Path,
      repo: Path,
      dest: Path,
      branch: String,
      common: Path,
  ): IO[WorktreeError, Path] =
    for
      rows   <- listed(repo)
      picked <- branchRow(rows, branch)
      row    <- ZIO.fromEither(picked.toRight(WorktreeError.Failed))
      opened <- accept(root, realRoot, row, common, branch)
      made   <- real(opened, WorktreeError.Failed)
      asked  <- real(dest, WorktreeError.Failed)
      _      <- same(made, asked, WorktreeError.Failed)
    yield dest

  private def reuse(
      root: Path,
      realRoot: Path,
      dest: Path,
      row: WorktreeRow,
      common: Path,
      branch: String,
  ): IO[WorktreeError, Path] =
    occupied(dest).flatMap { exists =>
      accept(root, realRoot, row, common, branch).flatMap { opened =>
        if !exists then ZIO.succeed(opened)
        else
          real(opened, WorktreeError.Failed).zip(real(dest, WorktreeError.Failed)).flatMap { (made, asked) =>
            if made.toString == asked.toString then ZIO.succeed(opened) else ZIO.fail(WorktreeError.Occupied)
          }
      }
    }

  private def accept(
      root: Path,
      realRoot: Path,
      row: WorktreeRow,
      common: Path,
      branch: String,
  ): IO[WorktreeError, Path] =
    for
      path   <- lexical(root, realRoot, row.path)
      linked <- GitLayout.locate(path, Some(root)).mapError(fault)
      git    <- ZIO.fromEither(linked.toRight(WorktreeError.Occupied))
      _      <- same(git.common, common, WorktreeError.Escaped)
      head   <- line(path, Chunk("rev-parse", "--abbrev-ref", "HEAD"), WorktreeError.Failed)
      _      <- when(head == branch, WorktreeError.BranchTaken)
    yield path

  private def lexical(root: Path, realRoot: Path, raw: String): IO[WorktreeError, Path] =
    ZIO
      .attemptBlocking(under(root, realRoot, Path.of(raw)))
      .refineOrDie { case _: IOException | _: SecurityException | _: InvalidPathException =>
        WorktreeError.Failed
      }
      .flatMap(ZIO.fromEither)

  private def under(root: Path, realRoot: Path, candidate: Path): Either[WorktreeError, Path] =
    if Files.isSymbolicLink(candidate) then Left(WorktreeError.Escaped)
    else if !Files.exists(candidate, LinkOption.NOFOLLOW_LINKS) then Left(WorktreeError.Failed)
    else
      val resolved = candidate.toRealPath()
      if !GitLayout.strictlyInside(realRoot, resolved) then Left(WorktreeError.Escaped)
      else
        val lexical =
          if GitLayout.strictlyInside(root, candidate.normalize) then candidate.normalize
          else root.resolve(realRoot.relativize(resolved)).normalize
        if !GitLayout.strictlyInside(root, lexical) then Left(WorktreeError.Escaped)
        else if lexical.toRealPath().toString != resolved.toString then Left(WorktreeError.Escaped)
        else Right(lexical)

  private def listed(repo: Path): IO[WorktreeError, Chunk[WorktreeRow]] =
    git(repo, Chunk("worktree", "list", "--porcelain")).flatMap { text =>
      if text.code != 0 then ZIO.fail(WorktreeError.Failed)
      else ZIO.fromEither(porcelain(text.text))
    }

  private def branchRow(rows: Chunk[WorktreeRow], branch: String): IO[WorktreeError, Option[WorktreeRow]] =
    val ref = "refs/heads/" + branch
    rows.filter(_.branch.contains(ref)).toList match
      case only :: Nil => ZIO.succeed(Some(only))
      case Nil         => ZIO.succeed(None)
      case _           => ZIO.fail(WorktreeError.Failed)

  private def porcelain(text: String): Either[WorktreeError, Chunk[WorktreeRow]] =
    val blocks = text.split("\n\n", -1).filter(_.nonEmpty)
    blocks.foldLeft[Either[WorktreeError, Chunk[WorktreeRow]]](Right(Chunk.empty)) { (acc, block) =>
      acc.flatMap(rows => rowOf(block).map(row => rows.appended(row)))
    }

  private def rowOf(block: String): Either[WorktreeError, WorktreeRow] =
    val lines = block.split("\n", -1).filter(_.nonEmpty)
    prefixed(lines, "worktree ").flatMap { path =>
      if !path.startsWith("/") || path.exists(illegal) then Left(WorktreeError.Failed)
      else
        val detached = lines.contains("detached")
        prefixed(lines, "branch ") match
          case Right(ref) if !detached && ref.startsWith("refs/heads/") && !ref.exists(illegal) =>
            Right(WorktreeRow(path, Some(ref)))
          case Left(_) if detached => Right(WorktreeRow(path, None))
          case _                   => Left(WorktreeError.Failed)
    }

  private def prefixed(lines: Array[String], prefix: String): Either[WorktreeError, String] =
    lines.find(_.startsWith(prefix)) match
      case Some(line) =>
        val value = line.drop(prefix.length).stripSuffix("\r")
        if value.isEmpty then Left(WorktreeError.Failed) else Right(value)
      case None => Left(WorktreeError.Failed)

  private def remove(repo: Path, dest: Path): UIO[Unit] =
    git(repo, Chunk("worktree", "remove", "--quiet", dest.toString)).ignore

  private def line(repo: Path, args: Chunk[String], error: WorktreeError): IO[WorktreeError, String] =
    git(repo, args).flatMap { text =>
      if text.code != 0 then ZIO.fail(error)
      else ZIO.fromEither(single(text.text)).mapError(_ => error)
    }

  private def single(raw: String): Either[WorktreeError, String] =
    val text = raw.stripSuffix("\n").stripSuffix("\r")
    if text.isEmpty || text.exists(illegal) || text.contains("\n") then Left(WorktreeError.Failed)
    else Right(text)

  private def git(repo: Path, args: Chunk[String]): IO[WorktreeError, GitText] =
    ZIO.scoped {
      ZIO.acquireRelease(start(repo, args))(stop).flatMap(read)
    }

  private def start(repo: Path, args: Chunk[String]): IO[WorktreeError, Process] =
    ZIO
      .attemptBlockingInterrupt {
        val builder = new ProcessBuilder((Chunk("git") ++ overrides ++ Chunk("-C", repo.toString) ++ args).toList*)
        scrub(builder.environment())
        builder.redirectError(ProcessBuilder.Redirect.DISCARD)
        builder.start()
      }
      .refineOrDie { case _: IOException | _: SecurityException =>
        WorktreeError.Failed
      }

  private def stop(process: Process): UIO[Unit] =
    ZIO.attemptBlocking(process.destroy()).ignore

  private def read(process: Process): IO[WorktreeError, GitText] =
    ZIO
      .attemptBlockingInterrupt {
        val bytes = process.getInputStream.readNBytes(Cap + 1)
        val code  = process.waitFor()
        GitText(code, bytes)
      }
      .refineOrDie { case _: IOException | _: SecurityException =>
        WorktreeError.Failed
      }
      .flatMap { text =>
        if text.bytes.length > Cap then ZIO.fail(WorktreeError.Failed) else ZIO.succeed(text)
      }

  private def real(path: Path, missing: WorktreeError): IO[WorktreeError, Path] =
    ZIO
      .attemptBlocking(path.toRealPath())
      .refineOrDie { case _: IOException | _: SecurityException | _: InvalidPathException =>
        missing
      }

  private def same(left: Path, right: Path, error: WorktreeError): IO[WorktreeError, Unit] =
    if left.toString == right.toString then ZIO.unit else ZIO.fail(error)

  private def when(ok: Boolean, error: WorktreeError): IO[WorktreeError, Unit] =
    if ok then ZIO.unit else ZIO.fail(error)

  private def slug(branch: String): String =
    branch.replace("/", "-")

  private def plain(text: String): Boolean =
    text.split('/').forall(part => part != ".." && part != ".")

  private def drop(key: String): Boolean =
    dropped.contains(key) || key.startsWith("GIT_CONFIG_KEY_") || key.startsWith("GIT_CONFIG_VALUE_")

  private def illegal(char: Char): Boolean =
    char < ' ' || char == '\u007f'

  private def fault(error: GitFault): WorktreeError =
    error match
      case GitFault.Escaped => WorktreeError.Escaped
      case _                => WorktreeError.Failed

  private val overrides: Chunk[String] = Chunk(
    "-c",
    "core.hooksPath=/dev/null",
    "-c",
    "alias.rev-parse=",
    "-c",
    "alias.symbolic-ref=",
    "-c",
    "alias.show-ref=",
    "-c",
    "alias.worktree=",
  )

  private val dropped: Set[String] = Set(
    "GIT_DIR",
    "GIT_WORK_TREE",
    "GIT_COMMON_DIR",
    "GIT_OBJECT_DIRECTORY",
    "GIT_ALTERNATE_OBJECT_DIRECTORIES",
    "GIT_NAMESPACE",
    "GIT_CONFIG_PARAMETERS",
    "GIT_CONFIG_COUNT",
    "GIT_CONFIG_GLOBAL",
    "GIT_CONFIG_SYSTEM",
    "GIT_CEILING_DIRECTORIES",
    "GIT_ASKPASS",
    "SSH_ASKPASS",
    "GIT_SSH",
    "GIT_SSH_COMMAND",
    "GH_REPO",
  )

  private val Cap: Int = 1024 * 1024

  private final case class Source(common: Path, defaultBranch: String)

  private final case class WorktreeRow(path: String, branch: Option[String])

  private final case class GitText(code: Int, bytes: Array[Byte]):
    def text: String = new String(bytes, StandardCharsets.UTF_8)
end SessionWorktree
