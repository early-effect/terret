package terret.catalog

import zio.Chunk

/** A command that prints a bearer token. Several aliases can name one provider.
  *
  * `timeoutSecs` is how long a completion waits while the command runs. A Bedrock helper uses that wait to open a
  * browser when SSO has expired. The default is long enough for that login.
  */
final case class AuthProvider(
    name: AuthProviderName,
    command: HelperCommand,
    args: Chunk[String],
    tokenTtlSecs: Option[Long],
    timeoutSecs: Long,
)

object AuthProvider:
  val DefaultTimeoutSecs: Long = 300
  val MaxTimeoutSecs: Long     = 600
  val MaxTtlSecs: Long         = 86400
  val MaxArgs: Int             = 32

  def accept(provider: AuthProvider): Boolean =
    provider.args.size <= MaxArgs &&
      provider.args.forall(acceptArg) &&
      provider.timeoutSecs >= 1 &&
      provider.timeoutSecs <= MaxTimeoutSecs &&
      provider.tokenTtlSecs.forall(ttl => ttl >= 1 && ttl <= MaxTtlSecs)

  private def acceptArg(arg: String): Boolean =
    arg.nonEmpty && arg.length <= 4096 && !arg.exists(c => c == '\u0000' || c == '\n' || c == '\r')
end AuthProvider
