package terret.grok

import java.util.{Map => JMap}

/** Temp environment for one sandbox. Terret's values replace an inherited temp location.
  *
  * `JDK_JAVA_OPTIONS` is appended, not replaced. The launcher keeps the last `-Djava.io.tmpdir`. An unclosed quote in
  * the inherited text is closed first, or that flag stays inside the quote and does not apply.
  */
private[grok] object SessionLaunch:
  val TmpDir: String     = "TMPDIR"
  val Tmp: String        = "TMP"
  val Temp: String       = "TEMP"
  val JdkOptions: String = "JDK_JAVA_OPTIONS"

  def env(temp: AbsPath, jdkOptions: Option[String]): Map[String, String] =
    Map(
      TmpDir     -> temp.text,
      Tmp        -> temp.text,
      Temp       -> temp.text,
      JdkOptions -> appendJdk(jdkOptions, temp.text),
    )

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
