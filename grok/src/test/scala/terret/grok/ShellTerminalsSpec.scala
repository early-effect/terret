package terret.grok

import terret.config.CommandBudget
import zio.json.*
import zio.json.ast.Json
import zio.test.{TestClock, *}
import zio.{Chunk, Promise, Ref, ZIO, durationInt}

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
    test("completion is the process exit code") {
      ZIO.scoped {
        for
          terms <- ShellTerminals.make(holding("BUILD SUCCESS", 7))
          id    <- terms.create(Chunk("/bin/echo"), bounds, 1000, "echo")
          exit  <- terms.wait(id)
        yield assertTrue(exit == TerminalWait.Exited(7, Chunk.empty))
      }
    },
    test("root exit alone cannot release a terminal with an unconfirmed descendant") {
      val sandbox = fixed(new SandboxHandle:
        def snapshot                               = ZIO.succeed(("", false, Some(0)))
        def awaitExit                              = ZIO.dieMessage("release must not wait for exit")
        def kill                                   = ZIO.unit
        override private[grok] def retirementReady = ZIO.succeed(false))
      ZIO.scoped {
        for
          terms   <- ShellTerminals.make(sandbox)
          id      <- terms.create(Chunk("fixture"), bounds, 1000, "fixture")
          refused <- terms.release(id).either
          busy    <- terms.hasUnconfirmedExit
        yield assertTrue(refused == Left(SandboxError.Rejected), busy)
      }
    },
    test("retirement refuses a pending terminal and blocks a later spawn until its scope closes") {
      ZIO.scoped {
        for
          spawning <- Promise.make[Nothing, Unit]
          continue <- Promise.make[Nothing, Unit]
          sandbox = new ShellSandbox:
            def profile(bounds: ShellBounds)                                                = ZIO.succeed("profile")
            def run(argv: Chunk[String], bounds: ShellBounds)                               = ZIO.dieMessage("not used")
            def start(argv: Chunk[String], bounds: ShellBounds, limit: Int, tag: DenialTag) =
              spawning.succeed(()) *> continue.await.as(done("", 0))
          terms <- ShellTerminals.make(sandbox)
          start = terms.create(Chunk("fixture"), bounds, 1000, "fixture")
          fiber <- start.forkScoped
          _     <- spawning.await
          busy  <- ZIO.scoped(terms.reserveRetirement).either.ensuring(continue.succeed(()))
          _     <- fiber.join
          late  <- ZIO.scoped(terms.reserveRetirement *> start.either)
          next  <- start.either
        yield assertTrue(busy == Left(SandboxError.Rejected), late == Left(SandboxError.Rejected), next.isRight)
      }
    },
    test("a command still running at the cap is killed") {
      val budget = CommandBudget(2.minutes, 10.minutes)
      ZIO.scoped {
        for
          killed <- Ref.make(false)
          terms  <- ShellTerminals.make(parked(killed), SandboxLog.quiet, budget)
          id     <- terms.create(Chunk("/bin/sleep"), bounds, 1000, "sleep")
          fiber  <- terms.wait(id).either.fork
          _      <- (ZIO.yieldNow *> TestClock.sleeps).repeatUntil(_.nonEmpty)
          _      <- TestClock.adjust(2.minutes)
          result <- fiber.join
          saw    <- killed.get
        yield assertTrue(result == Right(TerminalWait.TimedOut(Chunk.empty)), saw)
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

  private def holding(text: String, code: Int): ShellSandbox = fixed(done(text, code))

  private def fixed(handle: SandboxHandle): ShellSandbox = new:
    def profile(bounds: ShellBounds)                                                = ZIO.succeed("profile")
    def run(argv: Chunk[String], bounds: ShellBounds)                               = ZIO.dieMessage("not used")
    def start(argv: Chunk[String], bounds: ShellBounds, limit: Int, tag: DenialTag) = ZIO.succeed(handle)

  private def done(text: String, code: Int): SandboxHandle = new:
    def snapshot  = ZIO.succeed((text, false, Some(code)))
    def awaitExit = ZIO.succeed(code)
    def kill      = ZIO.unit

  private def parked(killed: Ref[Boolean]): ShellSandbox = new:
    def profile(bounds: ShellBounds)                                                = ZIO.succeed("profile")
    def run(argv: Chunk[String], bounds: ShellBounds)                               = ZIO.dieMessage("not used")
    def start(argv: Chunk[String], bounds: ShellBounds, limit: Int, tag: DenialTag) =
      Promise.make[Nothing, Int].map { exit =>
        new SandboxHandle:
          def snapshot  = ZIO.succeed(("", false, None))
          def awaitExit = exit.await
          def kill      = killed.set(true) *> exit.succeed(137).unit
      }
end ShellTerminalsSpec
