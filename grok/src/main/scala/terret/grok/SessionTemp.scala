package terret.grok

import terret.proc.{PrivateDir, PrivateDirError}

import java.nio.file.Path
import zio.{IO, UIO}

/** One private directory for a session. Creation and removal are `PrivateDir`. */
private[grok] object SessionTemp:
  def open(parent: Path): IO[SandboxError, Path] =
    PrivateDir.open(parent).mapError(unavailable)

  def openDefault: IO[SandboxError, Path] =
    PrivateDir.openDefault.mapError(unavailable)

  def remove(dir: Path): UIO[Unit] =
    PrivateDir.remove(dir)

  private def unavailable(error: PrivateDirError): SandboxError =
    error match
      case PrivateDirError.Unavailable => SandboxError.Unavailable
end SessionTemp
