package terret.github

import zio.{UIO, ZIO}

import java.nio.file.Path

/** The `owner/name` slug of a workspace `origin`, when the git config can be read. A missing or refused origin is
  * absent. The list of sessions uses this and does not fail when a workspace has no origin.
  */
object WorkspaceOrigin:
  def slug(workspace: Path): UIO[Option[String]] =
    OriginRepo.read(workspace, None).map(coords => Some(coords.slug)).catchAll(_ => ZIO.none)
