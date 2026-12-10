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
      timeout = timeoutSecs.getOrElse(AuthProvider.DefaultTimeoutSecs.value)
      built <- AuthProvider.from(provider, helper, args, tokenTtlSecs, timeout).left.map(reject)
    yield built

  private def reject(error: AuthProvider.Reject): Reject = error match
    case AuthProvider.Reject.Args    => Reject.Args
    case AuthProvider.Reject.Ttl     => Reject.Ttl
    case AuthProvider.Reject.Timeout => Reject.Timeout
end ProviderForm
