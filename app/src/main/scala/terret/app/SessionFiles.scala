package terret.app

import terret.session.SessionIndex

import java.nio.file.Path

/** `sessions.json` lives in the configured state directory, or beside the pid file when that is unset. */
object SessionFiles:
  def directory(configured: Option[Path], pidFile: Path): Path =
    configured.getOrElse(Option(pidFile.getParent).getOrElse(Path.of(".terret")))

  def file(dir: Path): Path = dir.resolve(SessionIndex.FileName)
end SessionFiles
