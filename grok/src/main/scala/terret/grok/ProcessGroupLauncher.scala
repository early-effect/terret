package terret.grok

import terret.workspace.Workspace
import zio.{IO, Scope, ZIO}

import java.io.{InputStream, OutputStream}

trait ProcessGroupLauncher:
  /** Start a ready worker whose process group and streams are released when the scope closes. */
  def launch(request: ProcessGroupLauncher.Request): ZIO[Scope, LaunchError, ProcessGroup]

object ProcessGroupLauncher:
  /** `environment` supplies all child environment entries as JVM strings, after isolation policy. */
  final case class Request(argv: Argv, workspace: Workspace, environment: Map[String, String])

/** `exit` reports the worker's status, including nonzero exits, independently of group cleanup. */
final case class ProcessGroup(
    stdin: OutputStream,
    stdout: InputStream,
    stderr: InputStream,
    exit: IO[ProcessGroupExitError, Int],
)

enum LaunchError:
  case SetupFailed, StartFailed, NotReady

enum ProcessGroupExitError:
  case StatusUnavailable
