package terret.grok

import terret.harness.HarnessFailure
import terret.permission.{Ceiling, PermissionPolicy}
import terret.prompt.Prompt
import terret.session.SessionId
import terret.workspace.Workspace
import zio.test.*
import zio.{Chunk, IO, Ref, UIO, ZIO}

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, InputStream, OutputStream}

object ResumeSpawnSpec extends ZIOSpecDefault:
  private val grokId = SessionId("22222222-2222-2222-2222-222222222222")
  private val id     = SessionId("33333333-3333-3333-3333-333333333333")

  def spec = suite("resume spawn")(
    test("a run on an attached session spawns grok with --resume and the grok id") {
      ZIO.scoped {
        for
          calls   <- Ref.make(Chunk.empty[Chunk[String]])
          spawner <- ZIO.succeed(recording(calls))
          harness <- GrokHarness.make(
            GrokConfig.stdio,
            spawner,
            AcpOpen.live(GrokConfig.stdio, spawner),
            sandbox = ShellSandbox.missing,
          )
          root    <- ZIO.fromEither(Workspace.from("/work")).orDieWith(_ => new IllegalArgumentException("workspace"))
          _       <- harness.attach(id, grokId, root, Ceiling.closed, PermissionPolicy.Closed, None)
          exit    <- harness.prompt(id, Prompt("continue")).runDrain.exit
          spawned <- calls.get
          expected = Launch.stdio(
            GrokConfig.stdio,
            PermissionPolicy.Closed,
            Ceiling.closed,
            resume = Some(grokId),
          )
        yield assertTrue(exit.isFailure, spawned.lift(0) == Some(expected.rendered))
      }
    }
  )

  private def recording(calls: Ref[Chunk[Chunk[String]]]): Spawner = new:
    def spawn(command: String, args: Chunk[String], cwd: Workspace): IO[HarnessFailure, Spawned] =
      calls.update(_ :+ (command +: args)) *> ZIO.succeed(scripted)

  private def scripted: Spawned =
    val out = ByteArrayInputStream(Array.emptyByteArray)
    val err = ByteArrayInputStream(Array.emptyByteArray)
    val in  = ByteArrayOutputStream()
    new:
      def stdin: OutputStream           = in
      def stdout: InputStream           = out
      def stderr: InputStream           = err
      def exit: IO[HarnessFailure, Int] = ZIO.succeed(0)
      def destroy: UIO[Unit]            = ZIO.unit
end ResumeSpawnSpec
