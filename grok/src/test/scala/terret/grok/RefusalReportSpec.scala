package terret.grok

import zio.Chunk
import zio.test.*

object RefusalReportSpec extends ZIOSpecDefault:
  private val path = "/Users/russ/.ssh/known_hosts"
  private val read = Denial("file-read-data", path, SandboxProcess("bash", 42))

  def spec = suite("refusal report")(
    test("a non-zero exit with a tagged denial names the operation and path") {
      val text          = RefusalReport.annotate("cat: denied\n", Some(1), Chunk(read))
      val (sent, fresh) = RefusalReport.unseen(0, Some(1), Chunk(read), "cat secret", "t1")
      assertTrue(
        text.contains(s"Sandbox refused read of $path. Russ has been notified."),
        text.startsWith("cat: denied\n"),
        sent == 1,
        fresh == Chunk(FreshDenial("t1", "read", path, "cat secret")),
      )
    },
    test("a zero exit and a second report add nothing") {
      val quiet         = RefusalReport.annotate("ok", Some(0), Chunk(read))
      val (sent, fresh) = RefusalReport.unseen(1, Some(1), Chunk(read), "cat", "t1")
      assertTrue(quiet == "ok", sent == 1, fresh.isEmpty)
    },
    test("EPERM without a tagged denial is an unconfirmed hint") {
      val hinted = RefusalReport.annotate("cat: Operation not permitted\n", Some(1), Chunk.empty)
      val token  = RefusalReport.annotate("errno EPERM\n", Some(1), Chunk.empty)
      val both   = RefusalReport.annotate("Operation not permitted\n", Some(1), Chunk(read))
      val word   = RefusalReport.annotate("SEEPERM\n", Some(1), Chunk.empty)
      assertTrue(
        hinted.contains("unconfirmed"),
        token.contains("unconfirmed"),
        both.contains("Russ has been notified.") && !both.contains("unconfirmed"),
        word == "SEEPERM\n",
      )
    },
    test("a token in the path is redacted before the line is shown") {
      val leaked = Denial("file-read-data", "/tmp/ghp_AbcdefghijklmnopQRSTUV123456", SandboxProcess("bash", 1))
      val text   = RefusalReport.annotate("", Some(1), Chunk(leaked))
      assertTrue(text.contains("[redacted]"), !text.contains("ghp_"))
    },
  )
end RefusalReportSpec
