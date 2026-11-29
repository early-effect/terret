package terret.grok

import java.util.Map as JMap

/** Temp environment for one directory.
  *
  * Terret's `TMPDIR`, `TMP`, `TEMP`, and `JDK_JAVA_OPTIONS` replace an inherited value. `JDK_JAVA_OPTIONS` keeps
  * earlier flags and appends `-Djava.io.tmpdir`. The launcher uses the last flag in that variable. An unclosed quote in
  * the inherited text is closed first, or that flag stays inside the quote and does not apply. `JAVA_TOOL_OPTIONS` is
  * removed, so it cannot supply a later temp directory. A `-Djava.io.tmpdir` on the java command line is applied by the
  * launcher after this variable and is not rewritten here.
  */
private[grok] object SessionLaunch:
  val TmpDir: String          = "TMPDIR"
  val Tmp: String             = "TMP"
  val Temp: String            = "TEMP"
  val JdkOptions: String      = "JDK_JAVA_OPTIONS"
  val JavaToolOptions: String = "JAVA_TOOL_OPTIONS"

  def env(temp: AbsPath, jdkOptions: Option[String]): Map[String, String] =
    Map(
      TmpDir     -> temp.text,
      Tmp        -> temp.text,
      Temp       -> temp.text,
      JdkOptions -> appendJdk(jdkOptions, temp.text),
    )

  /** `pinned` wins for every key it sets. `JAVA_TOOL_OPTIONS` is removed afterwards, including a value inside `pinned`.
    */
  def install(env: JMap[String, String], pinned: Map[String, String]): Unit =
    pinned.foreach { (key, value) =>
      if key != JavaToolOptions then env.put(key, value)
    }
    env.remove(JavaToolOptions)

  def appendJdk(existing: Option[String], temp: String): String =
    val flag = "-Djava.io.tmpdir=" + quoted(temp)
    existing.map(_.trim).filter(_.nonEmpty) match
      case None        => flag
      case Some(prior) => closeQuotes(prior) + " " + flag

  def inherited(env: JMap[String, String]): Option[String] =
    Option(env.get(JdkOptions)).map(_.trim).filter(_.nonEmpty)

  def inherited: Option[String] =
    Option(System.getenv(JdkOptions)).map(_.trim).filter(_.nonEmpty)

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
end SessionLaunch
