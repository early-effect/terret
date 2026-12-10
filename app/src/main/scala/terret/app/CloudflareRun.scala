package terret.app

import zio.{Config, Scope, ZIO}

import scala.jdk.CollectionConverters.*

/** cloudflared as a scoped child of `./histos run app`. Absent settings start no tunnel. A partial section fails
  * startup. The child shares the terminal, and its exit fails the server.
  */
final case class CloudflareRun(command: String, config: String, name: String):
  def argv: List[String] = List(command, "--config", config, "tunnel", "run", name)

object CloudflareRun:
  def from(
      command: Option[String],
      config: Option[String],
      name: Option[String],
  ): Either[String, Option[CloudflareRun]] =
    (
      command.map(_.trim).filter(_.nonEmpty),
      config.map(_.trim).filter(_.nonEmpty),
      name.map(_.trim).filter(_.nonEmpty),
    ) match
      case (None, None, None)                    => Right(None)
      case (Some(bin), Some(file), Some(tunnel)) =>
        if !absolute(bin) then Left("terret.cloudflare.command must be an absolute path")
        else if !absolute(file) then Left("terret.cloudflare.config must be an absolute path")
        else if !token(tunnel) then Left("terret.cloudflare.name must be one token")
        else Right(Some(CloudflareRun(bin, file, tunnel)))
      case _ => Left("terret.cloudflare needs command, config, and name")

  val settings: Config[Either[String, Option[CloudflareRun]]] =
    (
      Config.string("command").optional ++
        Config.string("config").optional ++
        Config.string("name").optional
    ).nested("cloudflare").nested("terret").map { (command, config, name) =>
      from(command, config, name)
    }

  /** Wait until cloudflared exits. The scope destroys the child and anything it spawned. */
  def watch(tunnel: Option[CloudflareRun]): ZIO[Scope, ProcessError, Unit] =
    ZIO.foreachDiscard(tunnel) { run =>
      ZIO
        .acquireRelease(
          ZIO
            .attemptBlocking {
              val builder = new ProcessBuilder(run.argv.asJava)
              val _       = builder.inheritIO()
              builder.start()
            }
            .mapError(_ => ProcessError.Tunnel("cloudflared is not available"))
        )(process => ZIO.succeed(halt(process)))
        .flatMap { process =>
          ZIO
            .attemptBlocking(process.waitFor())
            .mapError(_ => ProcessError.Tunnel("cloudflared exited"))
            .flatMap(code => ZIO.fail(ProcessError.Tunnel(s"cloudflared exited $code")))
        }
    }

  private def absolute(raw: String): Boolean =
    raw.startsWith("/") && raw.length <= 4096 && !raw.exists(_.isWhitespace)

  private def token(raw: String): Boolean =
    raw.nonEmpty && raw.length <= 128 && !raw.startsWith("-") && raw.forall { ch =>
      ch.isLetterOrDigit || ch == '-' || ch == '_' || ch == '.'
    }

  private def halt(process: Process): Unit =
    val handle = process.toHandle()
    handle.descendants().forEach(child => child.destroyForcibly())
    handle.destroyForcibly()
end CloudflareRun
