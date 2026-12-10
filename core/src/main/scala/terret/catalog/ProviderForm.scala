package terret.catalog

import zio.Chunk

/** A token command an agent records. There is no secret. */
object ProviderForm:
  enum Reject:
    case Name, Command, Args, Ttl, Timeout

  def accept(
      name: String,
      command: String,
      args: Chunk[String],
      tokenTtlSecs: Option[Long],
      timeoutSecs: Option[Long],
  ): Either[Reject, AuthProvider] =
    for
      provider <- AuthProviderName.from(name.trim).left.map(_ => Reject.Name)
      helper   <- HelperCommand.from(command.trim).left.map(_ => Reject.Command)
      kept     <- acceptedArgs(args)
      ttl      <- acceptedTtl(tokenTtlSecs)
      timeout  <- acceptedTimeout(timeoutSecs)
    yield AuthProvider(provider, helper, kept, ttl, timeout)

  private def acceptedArgs(args: Chunk[String]): Either[Reject, Chunk[String]] =
    if args.size <= AuthProvider.MaxArgs && args.forall(AuthProvider.acceptArg) then Right(args)
    else Left(Reject.Args)

  private def acceptedTtl(raw: Option[Long]): Either[Reject, Option[Long]] =
    raw match
      case None                                                       => Right(None)
      case Some(secs) if secs >= 1 && secs <= AuthProvider.MaxTtlSecs => Right(Some(secs))
      case Some(_)                                                    => Left(Reject.Ttl)

  private def acceptedTimeout(raw: Option[Long]): Either[Reject, Long] =
    raw match
      case None                                                           => Right(AuthProvider.DefaultTimeoutSecs)
      case Some(secs) if secs >= 1 && secs <= AuthProvider.MaxTimeoutSecs => Right(secs)
      case Some(_)                                                        => Left(Reject.Timeout)
end ProviderForm
