package terret.grok

import zio.json.*
import zio.json.ast.Json
import zio.stream.ZStream
import zio.test.*
import zio.{Chunk, Exit, Promise, Ref, Scope, UIO, ZIO, durationInt}

import java.nio.charset.StandardCharsets

object SandboxLogSpec extends ZIOSpecDefault:
  private val nonce = "0123456789abcdef0123456789abcdef"
  private val tag   = s"terret:t1:$nonce"
  private val path  = "/Users/russ/.ssh/known_hosts"

  def spec = suite("sandbox log")(
    test("scope stops the log source before joining its blocked reader") {
      ZIO.scoped {
        for
          lifetime   <- Scope.make
          reading    <- Promise.make[Nothing, Unit]
          released   <- Promise.make[Nothing, Unit]
          stopped    <- Promise.make[Nothing, Unit]
          readerExit <- Promise.make[Nothing, Unit]
          stop = stopped.succeed(()) *> released.succeed(()).unit
          read = (reading.succeed(()) *> released.await).uninterruptible.ensuring(readerExit.succeed(()).unit)
          _       <- lifetime.extend(SandboxLog.supervise(ZIO.unit)(_ => stop)(_ => read))
          _       <- reading.await
          closing <- lifetime.close(Exit.unit).forkScoped
          check   <- stopped.await.timeout(1.second).forkScoped
          _       <- TestClock.adjust(1.second)
          sawStop <- check.join
          _       <- released.succeed(())
          _       <- closing.join
          ended   <- readerExit.isDone
        yield assertTrue(sawStop.contains(()), ended)
      }
    },
    test("the probe tag is a routable terret denial, and null:probe: is dropped") {
      val raw    = "terret:probe:" + ("0" * 32)
      val parsed = SandboxLog.parse(message(raw, path))
      val broken = SandboxLog.parse(message("null:probe:", path))
      assertTrue(
        DenialTag.probe.text == raw,
        DenialTag.from(raw) == Right(DenialTag.probe),
        parsed.toOption.exists(row => row._1.text == raw && row._2.path == path),
        broken == Left(LogError.Garbled),
      )
    },
    test("a tagged ndjson denial parses, and a tag in another field does not") {
      val parsed  = SandboxLog.parse(ndjson(message(tag, path)))
      val planted = SandboxLog.parse(
        Json
          .Obj(
            "eventMessage" -> Json.Str("Sandbox: bash(42) deny(1) file-read-data /tmp/x"),
            "subsystem"    -> Json.Str(tag),
          )
          .toJson
      )
      val swapped = SandboxLog.parse(ndjson(message(s"terret:other:$nonce", path)))
      assertTrue(
        parsed.map(_._1.text) == Right(tag),
        parsed.toOption.exists(_._2.path == path),
        parsed.toOption.exists(_._2.operation == "file-read-data"),
        parsed.toOption.exists(row => row._2.process.name == "bash" && row._2.process.pid == 42),
      ) && assertTrue(planted == Left(LogError.Garbled), swapped.toOption.exists(_._1.text != tag))
    },
    test("recorded denial lines keep the tag, the path, and the process") {
      val plain   = SandboxLog.parse(message(tag, "/Users/russ/My Files/secret"))
      val wrapped = SandboxLog.parse(s"Sandbox: sh(7) deny(1) file-write-data /tmp/out ($tag)")
      val comma   = SandboxLog.parse(s"Sandbox: sh(7) deny(1) network-outbound /tmp/out, Message: $tag")
      val quoted  = SandboxLog.parse(s"""Sandbox: sh(7) deny(1) file-read-data /tmp/out (message: "$tag")""")
      assertTrue(
        plain.toOption.exists(row => row._2.path == "/Users/russ/My Files/secret" && row._1.text == tag),
        wrapped.toOption.exists(_._2.operation == "file-write-data"),
        comma.toOption.exists(_._2.operation == "network-outbound"),
        quoted.toOption.exists(_._1.text == tag),
      )
    },
    test("a line that is not a tagged denial is garbled, including a non-canonical path") {
      val long = "x" * (SandboxLog.MaxLine + 1)
      assertTrue(
        SandboxLog.parse("not a denial") == Left(LogError.Garbled),
        SandboxLog.parse(long) == Left(LogError.Garbled),
        SandboxLog.parse(message(tag, "/tmp/../etc/passwd")) == Left(LogError.Garbled),
        SandboxLog.parse(message("terret:t1:short", path)) == Left(LogError.Garbled),
      )
    },
    test("an admin diagnostic is exact and is not read out of a denial") {
      val embedded = SandboxLog.parse(message(tag, "/tmp/log: Operation not permitted"))
      assertTrue(
        SandboxLog.parse("log: Operation not permitted") == Left(LogError.NeedsAdmin),
        SandboxLog.parse("log: Could not setup log stream: Operation not permitted") == Left(LogError.NeedsAdmin),
        SandboxLog.parse("noise log: Operation not permitted") == Left(LogError.Garbled),
        embedded.toOption.exists(_._2.path == "/tmp/log: Operation not permitted"),
      )
    },
    test("a denial is delivered only to the tag it names") {
      ZIO.scoped {
        for
          feed   <- SandboxFeed.make
          state  <- Ref.make[Detection](Detection.On)
          minted <- mustTag(tag)
          other  <- mustTag(s"terret:t2:$nonce")
          mine   <- feed.listen(minted)
          theirs <- feed.listen(other)
          _      <- SandboxLog.acceptLine(ndjson(message(tag, path)), feed, state)
          got    <- mine.current
          missed <- theirs.current
          status <- state.get
        yield assertTrue(
          got.map(_.path) == Chunk(path),
          missed.isEmpty,
          status == Detection.On,
        )
      }
    },
    test("a closed subscription receives nothing, and an admin line turns detection off") {
      ZIO.scoped {
        for
          feed   <- SandboxFeed.make
          state  <- Ref.make[Detection](Detection.On)
          minted <- mustTag(tag)
          child  <- Scope.make
          mine   <- child.extend(feed.listen(minted))
          _      <- child.close(Exit.unit)
          _      <- SandboxLog.acceptLine(ndjson(message(tag, path)), feed, state)
          closed <- mine.current
          _      <- SandboxLog.acceptLine("log: Operation not permitted", feed, state)
          _      <- SandboxLog.acceptLine(ndjson(message(tag, "/tmp/later")), feed, state)
          status <- state.get
        yield assertTrue(
          closed.isEmpty,
          status == Detection.Off(LogError.NeedsAdmin),
        )
      }
    },
    test("quiet detection stays off and does not route") {
      ZIO.scoped {
        for
          feed <- SandboxLog.quiet.listen(DenialTag.probe)
          got  <- feed.current
          on   <- SandboxLog.quiet.status
        yield assertTrue(got.isEmpty, on == Detection.Off(LogError.Unavailable))
      }
    },
    test("a line split across chunks is one line") {
      split(bytes("hel"), bytes("lo\nwor"), bytes("ld")).map { got =>
        assertTrue(got == Chunk(SandboxLog.Read.Text("hello"), SandboxLog.Read.Text("world")))
      }
    },
    test("an over-long line is discarded through its newline") {
      val head = Chunk.fill(SandboxLog.MaxLine + 1)('x'.toByte)
      split(head.take(SandboxLog.MaxLine), head.drop(SandboxLog.MaxLine), bytes("\nok")).zip(split(head)).map {
        (ended, open) =>
          assertTrue(
            ended == Chunk(SandboxLog.Read.TooLong, SandboxLog.Read.Text("ok")),
            open == Chunk(SandboxLog.Read.TooLong),
          )
      }
    },
    test("a final line with no newline is kept") {
      split(bytes("tail")).map(got => assertTrue(got == Chunk(SandboxLog.Read.Text("tail"))))
    },
    test("a line of exactly the bound is kept") {
      val exact = Chunk.fill(SandboxLog.MaxLine)('a'.toByte)
      split(exact, bytes("\n")).map { got =>
        assertTrue(got == Chunk(SandboxLog.Read.Text("a" * SandboxLog.MaxLine)))
      }
    },
  )

  private def split(parts: Chunk[Byte]*): UIO[Chunk[SandboxLog.Read]] =
    ZStream.fromChunks(parts*).via(SandboxLog.lines).runCollect

  private def bytes(text: String): Chunk[Byte] =
    Chunk.fromArray(text.getBytes(StandardCharsets.UTF_8))

  private def mustTag(raw: String): UIO[DenialTag] =
    ZIO.fromEither(DenialTag.from(raw)).orDieWith(_ => new IllegalArgumentException("denial tag"))

  private def message(raw: String, file: String): String =
    s"Sandbox: bash(42) deny(1) file-read-data $file Message: $raw"

  private def ndjson(event: String): String =
    Json.Obj("eventMessage" -> Json.Str(event), "process" -> Json.Str("kernel")).toJson
end SandboxLogSpec
