package terret.app

import terret.session.SessionIndex

import java.nio.file.Path

/** `sessions.json` lives in an absolute state directory. A relative path is rejected. */
object SessionFiles:
  def directory(configured: Option[Path], pidFile: Path): Either[ProcessError, Path] =
    configured match
      case Some(dir) =>
        if dir.isAbsolute then Right(dir.normalize) else Left(ProcessError.State)
      case None =>
        Option(pidFile.getParent).filter(parent => parent.isAbsolute) match
          case Some(parent) => Right(parent.normalize)
          case None         => Left(ProcessError.State)

  def file(dir: Path): Path = dir.resolve(SessionIndex.FileName)
end SessionFiles
