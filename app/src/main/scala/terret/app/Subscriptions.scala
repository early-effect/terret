package terret.app

import java.nio.file.Path

/** Webhook subscription snapshot. It lives in the state directory, beside `sessions.json`. */
object Subscriptions:
  def file: Path =
    in(SessionFiles.defaultDirectory)

  def in(directory: Path): Path =
    directory.resolve("subscriptions.json")
end Subscriptions
