package terret.grok

import terret.permission.{Ceiling, Permission, PermissionPolicy}
import terret.session.{ManagedDir, ManagedDirs, SessionId, SessionRoots}
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, ZIO}

import java.nio.file.Path

object ManagedRootSpec extends ZIOSpecDefault:
  private val owner   = SessionId("owner")
  private val other   = SessionId("other")
  private val home    = "/var/terret/terret-a"
  private val file    = s"$home/agent-host/projects/p/agent-transcripts/u/compaction/segment_000.md"
  private val sibling = "/var/terret/terret-b/segment_000.md"
  private val parent  = "/var/terret/notes.md"

  private val open = Ceiling(Set(Permission.ReadWorkspace, Permission.WriteWorkspace, Permission.RunCommands))
  private val read = Ceiling(Set(Permission.ReadWorkspace))

  private val options = Json.Arr(
    Json.Obj("optionId" -> Json.Str("allow-once"), "kind"  -> Json.Str("allow_once")),
    Json.Obj("optionId" -> Json.Str("reject-once"), "kind" -> Json.Str("reject_once")),
  )

  def spec = suite("ManagedRoot")(
    test("a declared directory is readable and writable, and a path outside it is refused") {
      for
        dirs    <- ManagedDirs.make
        managed <- ZIO.fromEither(ManagedDir.from(Path.of(home)))
        work    <- ZIO.fromEither(Workspace.from("/work"))
        seen    <- ZIO.scoped {
          dirs.declare(owner, managed) *>
            dirs.roots(owner, Chunk.empty, Chunk.empty).zip(dirs.roots(other, Chunk.empty, Chunk.empty))
        }
        (owned, foreign) = seen
        allowedRead  <- decide(work, owned, "read", file)
        allowedWrite <- decide(work, owned, "write", file)
        wide         <- decide(work, owned, "write", sibling)
        above        <- decide(work, owned, "read", parent)
        inherited    <- decide(work, foreign, "write", file)
      yield assertTrue(
        allowedRead == PermissionAnswer.Selected("allow-once"),
        allowedWrite == PermissionAnswer.Selected("allow-once"),
        wide == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          s"write writes $sibling, outside the workspace; grant it in terret.writeRoots",
        ),
        above == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          s"read reads $parent, outside the workspace; grant it in terret.readRoots",
        ),
        inherited == PermissionAnswer.Refused(
          "reject-once",
          "call_1",
          s"write writes $file, outside the workspace; grant it in terret.writeRoots",
        ),
      )
    },
    test("ShellBounds and the helper seat include the directory when WriteWorkspace is granted") {
      for
        dirs    <- ManagedDirs.make
        managed <- ZIO.fromEither(ManagedDir.from(Path.of(home)))
        work    <- ZIO.fromEither(Workspace.from("/work"))
        owned   <- ZIO.scoped(dirs.declare(owner, managed) *> dirs.roots(owner, Chunk.empty, Chunk.empty))
      yield
        val writing = ShellBounds.of(open, work, owned.reads, owned.writes, work.path)
        val reading = ShellBounds.of(read, work, owned.reads, owned.writes, work.path)
        val seated  = HelperSeat.confine(work, owned.reads, owned.writes, open, NetworkPolicy.empty, None)
        val held    = HelperSeat.confine(work, owned.reads, owned.writes, read, NetworkPolicy.empty, None)
        assertTrue(
          writing.writes.exists(_.toString == home),
          writing.reads.exists(_.toString == home),
          reading.writes.isEmpty,
          reading.reads.exists(_.toString == home),
          seated.writes.exists(_.toString == home),
          held.writes.isEmpty,
        )
    },
  )

  private def decide(workspace: Workspace, roots: SessionRoots, kind: String, path: String) =
    PermissionChoice.decide(
      PermissionPolicy.Clamp(open),
      open,
      workspace,
      roots.reads,
      roots.writes,
      Json.Obj(
        "toolCall" -> Json.Obj(
          "toolCallId" -> Json.Str("call_1"),
          "kind"       -> Json.Str(kind),
          "locations"  -> Json.Arr(Json.Obj("path" -> Json.Str(path))),
        ),
        "options" -> options,
      ),
      FileRoots.unchanged,
      sandbox = ShellSandbox.ready,
    )
end ManagedRootSpec
