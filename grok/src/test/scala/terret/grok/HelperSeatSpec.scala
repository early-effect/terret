package terret.grok

import terret.permission.{Ceiling, Permission}
import terret.workspace.Workspace
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, ZIO}

import java.nio.file.Path

object HelperSeatSpec extends ZIOSpecDefault:
  private val ceiling = Ceiling(
    Set(Permission.ReadWorkspace, Permission.WriteWorkspace, Permission.RunCommands, Permission.SpawnSubagents)
  )
  private val home = Path.of("/home/session")
  private val temp = Path.of("/session-temp")

  def spec = suite("HelperSeat")(
    test("a helper seat is the parent, and a wider request is refused") {
      ZIO.fromEither(Workspace.from("/work")).map { root =>
        val parent = HelperSeat.confine(root, Chunk.empty, Chunk.empty, ceiling, NetworkPolicy.empty, Some(temp))
        val plain  = Json.Obj("prompt" -> Json.Str("look"))
        val tool   =
          Json.Obj("toolCallId" -> Json.Str("call_h"), "title" -> Json.Str("spawn_subagent"), "rawInput" -> plain)
        val beside = Json.Obj(
          "toolCallId" -> Json.Str("call_h"),
          "title"      -> Json.Str("spawn_subagent"),
          "isolation"  -> Json.Str("worktree"),
          "rawInput"   -> plain,
        )
        assertTrue(
          HelperSeat.admit(parent, tool, ceiling, home) == Right(parent),
          parent.workspace == root.path.normalize,
          parent.reads == Chunk(root.path.normalize),
          parent.writes == Chunk(root.path.normalize),
          parent.exec == Chunk(root.path.normalize),
          parent.hosts.isEmpty,
          parent.temp.contains(temp.normalize),
          parent.allow == ceiling.allow,
          HelperSeat.admit(parent, widened("isolation", Json.Str("worktree")), ceiling, home) ==
            Left(SeatFault.Wider("isolation")),
          HelperSeat.admit(parent, beside, ceiling, home) == Left(SeatFault.Wider("isolation")),
          HelperSeat.admit(parent, widened("cwd", Json.Str("/other")), ceiling, home) ==
            Left(SeatFault.Wider("exec")),
          HelperSeat.admit(parent, widened("readRoots", Json.Arr(Json.Str("/etc"))), ceiling, home) ==
            Left(SeatFault.Wider("reads")),
          HelperSeat.admit(parent, widened("writeRoots", Json.Arr(Json.Str("/tmp"))), ceiling, home) ==
            Left(SeatFault.Wider("writes")),
          HelperSeat.admit(parent, widened("hosts", Json.Arr(Json.Str("evil.test"))), ceiling, home) ==
            Left(SeatFault.Wider("network")),
          HelperSeat.admit(parent, widened("temp", Json.Str("/tmp")), ceiling, home) ==
            Left(SeatFault.Wider("temp")),
          HelperSeat.admit(parent, widened("allow", Json.Arr(Json.Str("Network"))), ceiling, home) ==
            Left(SeatFault.Wider("allow")),
          HelperSeat.admit(parent, widened("temp", Json.Str(temp.toString)), ceiling, home) == Right(parent),
          HelperSeat.admit(parent, widened("cwd", Json.Str("src")), ceiling, home) == Right(parent),
          HelperSeat.admit(parent, widened("cwd", Json.Str("../outside")), ceiling, home) ==
            Left(SeatFault.Wider("exec")),
        )
      }
    },
    test("a non-string field or a second root is refused") {
      ZIO.fromEither(Workspace.from("/work")).flatMap { root =>
        ZIO.fromEither(Workspace.from("/data")).map { extra =>
          val open   = ceiling.copy(allow = ceiling.allow + Permission.Network)
          val parent = HelperSeat.confine(
            root,
            Chunk(extra),
            Chunk(extra),
            open,
            NetworkPolicy(Set("Example.com.")),
            Some(temp),
          )
          val inside = widened("readRoots", Json.Arr(Json.Str("/data/file")))
          val both   = Json.Obj(
            "rawInput" -> Json.Obj(
              "cwd"       -> Json.Str("/work"),
              "workspace" -> Json.Str("/other"),
            )
          )
          assertTrue(
            parent.hosts == Set("example.com"),
            parent.reads.exists(_.startsWith(extra.path.normalize)),
            parent.writes.exists(_.startsWith(extra.path.normalize)),
            HelperSeat.admit(parent, inside, open, home) == Right(parent),
            HelperSeat.admit(parent, widened("hosts", Json.Arr(Json.Str("example.com"))), open, home) ==
              Right(parent),
            HelperSeat.admit(parent, widened("isolation", Json.Bool(true)), open, home) ==
              Left(SeatFault.Wider("isolation")),
            HelperSeat.admit(parent, widened("readRoots", Json.Obj("path" -> Json.Str("/data"))), open, home) ==
              Left(SeatFault.Wider("reads")),
            HelperSeat.admit(parent, both, open, home) == Left(SeatFault.Wider("exec")),
            SeatFault.Wider("isolation").explain == "spawn_subagent isolation is wider than the session",
          )
        }
      }
    },
  )

  private def widened(key: String, value: Json): Json.Obj =
    Json.Obj("rawInput" -> Json.Obj("prompt" -> Json.Str("look"), key -> value))
end HelperSeatSpec
