package terret.catalog

import zio.json.*
import zio.{IO, UIO, ZIO}

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.TimeUnit

/** Runs one provider command.
  *
  * `refresh` asks the helper to log in again. The process implementation inherits standard error, so a browser login
  * stays visible, and its standard output is only the bearer JSON. The mint interrupts this effect at the provider
  * timeout, and that implementation then kills the helper and any child it spawned.
  *
  * {{{
  * TokenCommand.process.run(provider, refresh = true)
  * }}}
  */
trait TokenCommand:
  def run(provider: AuthProvider, refresh: Boolean): IO[MintFault, (Secret, Long)]

object TokenCommand:
  /** The edge that starts the configured executable. Arguments are the command and its argv, not a shell. */
  def process: TokenCommand = ProcessCommand

  /** A refresh forces a login. Clearing the variable stops a stale parent environment from forcing one. */
  def loginFlag(env: java.util.Map[String, String], refresh: Boolean): Unit =
    if refresh then env.put(BearerMint.Expired, "1")
    else env.remove(BearerMint.Expired)
    ()

  private val MaxOutput = 256 * 1024
  private val StopWait  = 1L

  private final case class Minted(access_token: String, expires_in: Long) derives JsonCodec

  private object ProcessCommand extends TokenCommand:
    def run(provider: AuthProvider, refresh: Boolean): IO[MintFault, (Secret, Long)] =
      ZIO.scoped {
        ZIO.acquireRelease(start(provider, refresh))(stop).flatMap { process =>
          ZIO
            .attemptBlockingInterrupt(finish(process))
            .refineOrDie(failed)
            .flatMap(ZIO.fromEither)
        }
      }

    private def finish(process: Process): Either[MintFault, (Secret, Long)] =
      val code = process.waitFor()
      if code != 0 then Left(MintFault.Failed)
      else readCapped(process).flatMap(decode)

    private def start(provider: AuthProvider, refresh: Boolean): IO[MintFault, Process] =
      ZIO
        .attemptBlocking {
          val builder = new ProcessBuilder((provider.command.value +: provider.args.map(_.value).toList)*)
          builder.redirectError(ProcessBuilder.Redirect.INHERIT)
          builder.redirectInput(ProcessBuilder.Redirect.INHERIT)
          loginFlag(builder.environment(), refresh)
          builder.start()
        }
        .refineOrDie(failed)

    private def stop(process: Process): UIO[Unit] =
      ZIO.attemptBlocking {
        halt(process)
        process.waitFor(StopWait, TimeUnit.SECONDS)
        ()
      }.ignore

    /** The helper may have spawned the browser login. Killing only that process would leave the child running. */
    private def halt(process: Process): Unit =
      val handle = process.toHandle()
      handle.descendants().forEach(child => child.destroyForcibly())
      handle.destroyForcibly()

    private def readCapped(process: Process): Either[MintFault, String] =
      val bytes = process.getInputStream.readNBytes(MaxOutput + 1)
      if bytes.length > MaxOutput then
        halt(process)
        Left(MintFault.Malformed)
      else Right(new String(bytes, UTF_8))

    private def decode(text: String): Either[MintFault, (Secret, Long)] =
      text.trim.fromJson[Minted].left.map(_ => MintFault.Malformed).flatMap { minted =>
        if minted.expires_in <= 0 then Left(MintFault.Malformed)
        else
          Secret.from(minted.access_token).left.map(_ => MintFault.Malformed).map(secret => (secret, minted.expires_in))
      }

    private val failed: PartialFunction[Throwable, MintFault] =
      case _: IOException | _: SecurityException => MintFault.Failed
  end ProcessCommand
end TokenCommand
