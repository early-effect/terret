package terret.grok

import terret.proc.ChildEnv

import java.nio.file.Path

/** Temp keys for a grok child. The allowlist and the quote rules live on `ChildEnv`. */
private[grok] object SessionLaunch:
  val TmpDir: String          = ChildEnv.TmpDir
  val Tmp: String             = ChildEnv.Tmp
  val Temp: String            = ChildEnv.Temp
  val JdkOptions: String      = ChildEnv.JdkOptions
  val JavaToolOptions: String = ChildEnv.JavaToolOptions
  val GrokHomeKey: String     = "GROK_HOME"

  def env(temp: AbsPath, jdkOptions: Option[String]): Map[String, String] =
    ChildEnv.pinned(temp.text, jdkOptions)

  def child(inherited: Map[String, String], pinned: Map[String, String], home: Path): Map[String, String] =
    val isolated = Map(
      GrokHomeKey                -> home.toString,
      "GROK_SHARED_DAEMON"       -> "false",
      "GROK_CLAUDE_MCPS_ENABLED" -> "false",
      "GROK_CURSOR_MCPS_ENABLED" -> "false",
    )
    (inherited ++ pinned ++ isolated) - JavaToolOptions - "GROK_CONFIG" - "GROK_CONFIG_PATH" - "GROK_WORKSPACE_HOME"

  def appendJdk(existing: Option[String], temp: String): String =
    ChildEnv.appendJdk(existing, temp)
end SessionLaunch
