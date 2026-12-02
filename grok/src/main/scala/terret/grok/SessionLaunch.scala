package terret.grok

import terret.proc.ChildEnv

import java.nio.file.Path
import java.util.Map as JMap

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

  def installChild(env: JMap[String, String], pinned: Map[String, String], home: Path): Unit =
    val isolated = Map(
      GrokHomeKey                -> home.toString,
      "GROK_SHARED_DAEMON"       -> "false",
      "GROK_CLAUDE_MCPS_ENABLED" -> "false",
      "GROK_CURSOR_MCPS_ENABLED" -> "false",
    )
    ChildEnv.install(env, pinned ++ isolated)
    env.remove("GROK_CONFIG")
    env.remove("GROK_CONFIG_PATH")
    env.remove("GROK_WORKSPACE_HOME")
    ()

  def appendJdk(existing: Option[String], temp: String): String =
    ChildEnv.appendJdk(existing, temp)

  def inherited(env: JMap[String, String]): Option[String] =
    ChildEnv.inherited(env)
end SessionLaunch
