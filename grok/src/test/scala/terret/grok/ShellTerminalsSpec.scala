package terret.grok

import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, Ref, ZIO}

import java.nio.file.Path

object ShellTerminalsSpec extends ZIOSpecDefault:
  private val work = Path.of("/work")

  def spec = suite("shell terminals")(
    test("a non-zero command appends the tagged denial and reports it once") {
      ZIO.scoped {
        for
          seen  <- Ref.make(Chunk.empty[DenialTag])
          feed  <- SandboxFeed.make
          state <- Ref.make[Detection](Detection.On)
          terms <- ShellTerminals.make(script(seen, "nope", 1), SandboxLog.attached(feed, state))
          id    <- terms.create(Chunk("/bin/cat"), bounds, 1000, "cat /Users/russ/.ssh/known_hosts")
          tags  <- seen.get
          _     <- ZIO.foreachDiscard(tags)(tag => SandboxLog.acceptLine(ndjson(tag.text), feed, state))
          read  <- terms.output(id)
          again <- terms.output(id)
        yield assertTrue(
          read.view.output.contains("Sandbox refused read of /Users/russ/.ssh/known_hosts. Russ has been notified."),
          read.fresh == Chunk(
            FreshDenial(id, "read", "/Users/russ/.ssh/known_hosts", "cat /Users/russ/.ssh/known_hosts")
          ),
          again.fresh.isEmpty,
          again.view.output == read.view.output,
        )
      }
    },
    test("a zero exit keeps the output, and EPERM alone is unconfirmed") {
      ZIO.scoped {
        for
          seen  <- Ref.make(Chunk.empty[DenialTag])
          feed  <- SandboxFeed.make
          state <- Ref.make[Detection](Detection.On)
          terms <- ShellTerminals.make(script(seen, "ok", 0), SandboxLog.attached(feed, state))
          id    <- terms.create(Chunk("/bin/echo"), bounds, 1000, "echo")
          tags  <- seen.get
          _     <- ZIO.foreachDiscard(tags)(tag => SandboxLog.acceptLine(ndjson(tag.text), feed, state))
          clean <- terms.output(id)
          hint  <- ShellTerminals.make(holding("Operation not permitted", 1), SandboxLog.quiet)
          hid   <- hint.create(Chunk("/bin/cat"), bounds, 1000, "cat")
          vague <- hint.output(hid)
        yield assertTrue(
          clean.view.output == "ok",
          clean.fresh.isEmpty,
          vague.view.output.contains("unconfirmed"),
          vague.fresh.isEmpty,
        )
      }
    },
  )

  private val bounds: ShellBounds =
    ShellBounds(work, Chunk(work), Chunk.empty, network = false, writable = false)

  private def ndjson(raw: String): String =
    val event = s"Sandbox: bash(42) deny(1) file-read-data /Users/russ/.ssh/known_hosts Message: $raw"
    Json.Obj("eventMessage" -> Json.Str(event)).toJson

  private def script(seen: Ref[Chunk[DenialTag]], text: String, code: Int): ShellSandbox =
    new:
      def profile(bounds: ShellBounds)                                                = ZIO.succeed("profile")
      def run(argv: Chunk[String], bounds: ShellBounds)                               = ZIO.dieMessage("not used")
      def start(argv: Chunk[String], bounds: ShellBounds, limit: Int, tag: DenialTag) =
        seen.update(_ :+ tag).as(done(text, code))

  private def holding(text: String, code: Int): ShellSandbox = new:
    def profile(bounds: ShellBounds)                                                = ZIO.succeed("profile")
    def run(argv: Chunk[String], bounds: ShellBounds)                               = ZIO.dieMessage("not used")
    def start(argv: Chunk[String], bounds: ShellBounds, limit: Int, tag: DenialTag) =
      ZIO.succeed(done(text, code))

  private def done(text: String, code: Int): SandboxHandle = new:
    def snapshot  = ZIO.succeed((text, false, Some(code)))
    def awaitExit = ZIO.succeed(code)
    def kill      = ZIO.unit
end ShellTerminalsSpec
