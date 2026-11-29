package terret.grok

import terret.redact.Redact
import zio.Chunk

/** What a finished command tells the model. A tagged denial is a fact. `EPERM` without one is a hint. */
object RefusalReport:
  val Limit: Int = 8

  def annotate(output: String, exit: Option[Int], denials: Chunk[Denial]): String =
    exit match
      case Some(code) if code != 0 => append(output, note(denials, output))
      case _                       => output

  /** Denials not yet reported. A zero exit reports nothing and does not advance. */
  def unseen(
      sent: Int,
      exit: Option[Int],
      denials: Chunk[Denial],
      command: String,
      callId: String,
  ): (Int, Chunk[FreshDenial]) =
    exit match
      case Some(code) if code != 0 && sent < denials.length =>
        val fresh = denials.drop(sent).take(Limit).map { denial =>
          FreshDenial(callId, Denial.verb(denial.operation), denial.path, command)
        }
        (denials.length, fresh)
      case _ => (sent, Chunk.empty)

  private def note(denials: Chunk[Denial], output: String): String =
    if denials.nonEmpty then
      val lines = denials.take(Limit).map(line)
      val more  =
        if denials.length > Limit then
          Chunk("Sandbox refused more paths than this report lists. Russ has been notified.")
        else Chunk.empty
      (lines ++ more).mkString("\n")
    else if unconfirmed(output) then
      "Sandbox refusal is unconfirmed. The output says \"Operation not permitted\" and no tagged denial was recorded."
    else ""

  private def line(denial: Denial): String =
    Redact.text(s"Sandbox refused ${Denial.verb(denial.operation)} of ${denial.path}. Russ has been notified.")

  private def unconfirmed(output: String): Boolean =
    output.contains("Operation not permitted") || token(output, "EPERM")

  private def token(raw: String, word: String): Boolean =
    def go(index: Int): Boolean =
      if index < 0 then false
      else
        val before = index == 0 || boundary(raw, index - 1)
        val after  = index + word.length >= raw.length || boundary(raw, index + word.length)
        if before && after then true else go(raw.indexOf(word, index + word.length))
    go(raw.indexOf(word))

  private def boundary(raw: String, index: Int): Boolean =
    index >= 0 && index < raw.length && !raw.charAt(index).isLetterOrDigit

  private def append(output: String, note: String): String =
    if note.isEmpty then output
    else if output.isEmpty then note
    else if output.endsWith("\n") then output + note
    else output + "\n" + note
end RefusalReport

/** A denial a command has not reported yet. `operation` is the verb, not the seatbelt token. */
final case class FreshDenial(callId: String, operation: String, path: String, command: String)
