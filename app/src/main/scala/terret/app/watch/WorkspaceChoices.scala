package terret.app.watch

import terret.workspace.Workspace
import zio.{Chunk, UIO, ZIO}

import java.io.IOException
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** One directory the session form can submit. `path` is the form value. `label` is the directory name. */
final case class WorkspaceChoice(path: String, label: String)

/** Directories a session can open: each configured root, then the directories inside it.
  *
  * A name that starts with `.` is omitted. A missing root stays selectable.
  */
object WorkspaceChoices:
  private val Limit = 256

  def list(roots: Chunk[Workspace]): UIO[Chunk[WorkspaceChoice]] =
    ZIO.foreach(roots)(one).map { groups =>
      Chunk.fromIterable(groups.flatten.distinctBy(_.path)).take(Limit)
    }

  private def one(root: Workspace): UIO[Chunk[WorkspaceChoice]] =
    val path = root.path.normalize
    val self = WorkspaceChoice(path.toString, nameOf(path))
    ZIO
      .attemptBlocking(Files.newDirectoryStream(path))
      .foldZIO(
        _ => ZIO.succeed(Chunk(self)),
        stream =>
          ZIO
            .attemptBlocking {
              val found = stream.asScala.flatMap(child).toVector.sortBy(_.label)
              Chunk.fromIterable(found)
            }
            .orElseSucceed(Chunk.empty)
            .ensuring(ZIO.attemptBlocking(stream.close()).ignore)
            .map(kids => self +: kids),
      )

  private def child(entry: Path): Option[WorkspaceChoice] =
    Try {
      val name = Option(entry.getFileName).map(_.toString).getOrElse("")
      if name.isEmpty || name.startsWith(".") then None
      else if Files.isDirectory(entry) then Some(WorkspaceChoice(entry.normalize.toString, name))
      else None
    }.recover { case _: IOException => None }.getOrElse(None)

  private def nameOf(path: Path): String =
    Option(path.getFileName).map(_.toString).filter(_.nonEmpty).getOrElse(path.toString)
end WorkspaceChoices
