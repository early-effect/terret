package terret.proc

import java.util.Map as JMap

/** Allowlisted environment for one child.
  *
  * The map is `PATH`, `LANG`, the git config nulls, and the temp variables. Git exits fatal when a config file is
  * denied, so the system and global files are `/dev/null`. `JDK_JAVA_OPTIONS` keeps earlier flags and appends
  * `-Djava.io.tmpdir`. The launcher uses the last flag in that variable. An unclosed quote in the inherited text is
  * closed first, or that flag stays inside the quote and does not apply. `JAVA_TOOL_OPTIONS` is never copied, so it
  * cannot name a later temp directory. A `-Djava.io.tmpdir` on the java command line is applied after this variable and
  * is not rewritten here.
  */
object ChildEnv:
  val Path: String            = "PATH"
  val Lang: String            = "LANG"
  val TmpDir: String          = "TMPDIR"
  val Tmp: String             = "TMP"
  val Temp: String            = "TEMP"
  val JdkOptions: String      = "JDK_JAVA_OPTIONS"
  val JavaToolOptions: String = "JAVA_TOOL_OPTIONS"
  val GitNoSystem: String     = "GIT_CONFIG_NOSYSTEM"
  val GitGlobal: String       = "GIT_CONFIG_GLOBAL"
  val GitSystem: String       = "GIT_CONFIG_SYSTEM"
  val DefaultPath: String     = "/usr/bin:/bin"

  def gitConfig: Map[String, String] =
    Map(
      GitNoSystem -> "1",
      GitGlobal   -> "/dev/null",
      GitSystem   -> "/dev/null",
    )

  def isolateGit(env: JMap[String, String]): Unit =
    gitConfig.foreach { (key, value) =>
      env.put(key, value)
    }

  def allowlist(path: Option[String], jdkOptions: Option[String], temp: String): Map[String, String] =
    Map(
      Path -> path.filter(_.nonEmpty).getOrElse(DefaultPath),
      Lang -> "C",
    ) ++ gitConfig ++ pinned(temp, jdkOptions)

  def pinned(temp: String, jdkOptions: Option[String]): Map[String, String] =
    Map(
      TmpDir     -> temp,
      Tmp        -> temp,
      Temp       -> temp,
      JdkOptions -> appendJdk(jdkOptions, temp),
    )

  /** `pinned` wins for every key it sets. `JAVA_TOOL_OPTIONS` is removed afterwards, including a value inside `pinned`.
    */
  def install(env: JMap[String, String], pinned: Map[String, String]): Unit =
    pinned.foreach { (key, value) =>
      if key != JavaToolOptions then env.put(key, value)
    }
    env.remove(JavaToolOptions)

  /** The child map replaces the process environment. `JAVA_TOOL_OPTIONS` does not survive a value that was already
    * there.
    */
  def replace(env: JMap[String, String], child: Map[String, String]): Unit =
    env.clear()
    install(env, child)

  def appendJdk(existing: Option[String], temp: String): String =
    val flag = "-Djava.io.tmpdir=" + quoted(temp)
    existing.map(_.trim).filter(_.nonEmpty) match
      case None        => flag
      case Some(prior) => closeQuotes(prior) + " " + flag

  def inherited(env: JMap[String, String]): Option[String] =
    Option(env.get(JdkOptions)).map(_.trim).filter(_.nonEmpty)

  private def quoted(raw: String): String =
    val escaped = raw.flatMap {
      case '\\' => "\\\\"
      case '"'  => "\\\""
      case ch   => ch.toString
    }
    "\"" + escaped + "\""

  private def closeQuotes(raw: String): String =
    if unclosed(raw) then raw + "\"" else raw

  private def unclosed(raw: String): Boolean =
    def go(index: Int, quoted: Boolean): Boolean =
      if index >= raw.length then quoted
      else
        val ch = raw.charAt(index)
        if quoted && ch == '\\' && index + 1 < raw.length then go(index + 2, quoted)
        else if ch == '"' then go(index + 1, !quoted)
        else go(index + 1, quoted)
    go(0, false)
end ChildEnv
