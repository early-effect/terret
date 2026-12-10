package terret.app

import zio.Chunk

enum Command:
  case Serve

final case class Invocation(command: Command, config: Option[String])

enum CommandError:
  case Unknown(arguments: String)
  case ConfigMissing
  case ConfigRepeated

  def render: String = this match
    case Unknown(arguments) =>
      val shown = if arguments.isEmpty then "(empty)" else arguments
      s"unknown command $shown; expected no arguments, or --config <path>"
    case ConfigMissing  => "--config needs a path"
    case ConfigRepeated => "--config was given twice"
end CommandError

object Command:
  def parse(args: Chunk[String]): Either[CommandError, Invocation] =
    def go(rest: Chunk[String], config: Option[String]): Either[CommandError, Invocation] =
      rest.headOption match
        case None             => Right(Invocation(Command.Serve, config))
        case Some("--config") =>
          rest.drop(1).headOption match
            case None       => Left(CommandError.ConfigMissing)
            case Some(path) =>
              if config.nonEmpty then Left(CommandError.ConfigRepeated)
              else go(rest.drop(2), Some(path))
        case Some(_) => Left(CommandError.Unknown(rest.mkString(" ")))
    go(args, None)
