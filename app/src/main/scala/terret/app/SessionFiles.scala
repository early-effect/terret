package terret.app

import terret.session.SessionIndex

import java.nio.file.Path

/** `sessions.json` lives in an absolute state directory. Unset, that directory is `~/.terret`. A relative path is
  * rejected.
  */
object SessionFiles:
  def defaultDirectory: Path =
    Option(System.getProperty("user.home")).filter(_.nonEmpty) match
      case Some(home) => Path.of(home, ".terret")
      case None       => Path.of(".terret")

  def directory(configured: Option[Path]): Either[ProcessError, Path] =
    absolute(configured.getOrElse(defaultDirectory))

  def file(dir: Path): Path = dir.resolve(SessionIndex.FileName)

  private def absolute(dir: Path): Either[ProcessError, Path] =
    if dir.isAbsolute then Right(dir.normalize) else Left(ProcessError.State)
end SessionFiles
