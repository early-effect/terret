package terret.grok

import terret.proc.ChildEnv

import java.util.Map as JMap

/** Temp keys for a grok child. The allowlist and the quote rules live on `ChildEnv`. */
private[grok] object SessionLaunch:
  val TmpDir: String          = ChildEnv.TmpDir
  val Tmp: String             = ChildEnv.Tmp
  val Temp: String            = ChildEnv.Temp
  val JdkOptions: String      = ChildEnv.JdkOptions
  val JavaToolOptions: String = ChildEnv.JavaToolOptions

  def env(temp: AbsPath, jdkOptions: Option[String]): Map[String, String] =
    ChildEnv.pinned(temp.text, jdkOptions)

  def install(env: JMap[String, String], pinned: Map[String, String]): Unit =
    ChildEnv.install(env, pinned)

  def appendJdk(existing: Option[String], temp: String): String =
    ChildEnv.appendJdk(existing, temp)

  def inherited(env: JMap[String, String]): Option[String] =
    ChildEnv.inherited(env)

  def inherited: Option[String] =
    ChildEnv.inherited
end SessionLaunch
