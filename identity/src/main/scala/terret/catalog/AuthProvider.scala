package terret.catalog

import scala.annotation.publicInBinary
import scala.quoted.*

import zio.json.*
import zio.Chunk

/** A command that prints a bearer token. Several aliases can name one provider.
  *
  * `timeoutSecs` is how long a completion waits while the command runs. A Bedrock helper uses that wait to open a
  * browser when SSO has expired. The default is long enough for that login.
  */
final case class AuthProvider private (
    name: AuthProviderName,
    command: HelperCommand,
    args: Chunk[ProviderArg],
    tokenTtlSecs: Option[TokenTtl],
    timeoutSecs: TimeoutSecs,
)

/** One argument of a token command. It is not a shell word. */
opaque type ProviderArg = String

object ProviderArg:
  def from(raw: String): Either[AuthProvider.Reject, ProviderArg] =
    if AuthProvider.acceptArg(raw) then Right(trusted(raw)) else Left(AuthProvider.Reject.Args)

  extension (arg: ProviderArg) def value: String = arg

  private[catalog] def trusted(raw: String): ProviderArg = raw
end ProviderArg

/** How long a completion waits for the token command. */
opaque type TimeoutSecs = Long

object TimeoutSecs:
  val Max: Long = 600

  val Default: TimeoutSecs = trusted(300)

  inline def apply(inline raw: Long): TimeoutSecs = ${ TimeoutSecsMacro.literal('raw) }

  def from(raw: Long): Either[AuthProvider.Reject, TimeoutSecs] =
    if raw >= 1 && raw <= Max then Right(trusted(raw)) else Left(AuthProvider.Reject.Timeout)

  extension (timeout: TimeoutSecs) def value: Long = timeout

  @publicInBinary private[terret] def trusted(raw: Long): TimeoutSecs = raw
end TimeoutSecs

/** How long a minted bearer may be reused. */
opaque type TokenTtl = Long

object TokenTtl:
  val Max: Long = 86400

  inline def apply(inline raw: Long): TokenTtl = ${ TokenTtlMacro.literal('raw) }

  def from(raw: Long): Either[AuthProvider.Reject, TokenTtl] =
    if raw >= 1 && raw <= Max then Right(trusted(raw)) else Left(AuthProvider.Reject.Ttl)

  extension (ttl: TokenTtl) def value: Long = ttl

  @publicInBinary private[terret] def trusted(raw: Long): TokenTtl = raw
end TokenTtl

object AuthProvider:
  val DefaultTimeoutSecs: TimeoutSecs = TimeoutSecs.Default
  val MaxArgs: Int                    = 32

  enum Reject:
    case Args, Ttl, Timeout

    def message: String = this match
      case Args    => "token command arguments are not usable"
      case Ttl     => "token ttl must be from 1 to 86400 seconds"
      case Timeout => "timeout must be from 1 to 600 seconds"
  end Reject

  private final case class Encoded(
      name: String,
      command: String,
      args: Chunk[String],
      tokenTtlSecs: Option[Long],
      timeoutSecs: Long,
  ) derives JsonCodec

  given JsonCodec[AuthProvider] =
    JsonCodec[Encoded].transformOrFail(
      wire =>
        for
          name    <- AuthProviderName.from(wire.name).left.map(_.message)
          command <- HelperCommand.from(wire.command).left.map(_.message)
          built   <-
            AuthProvider.from(name, command, wire.args, wire.tokenTtlSecs, wire.timeoutSecs).left.map(_.message)
        yield built,
      provider =>
        Encoded(
          provider.name.value,
          provider.command.value,
          provider.args.map(_.value),
          provider.tokenTtlSecs.map(_.value),
          provider.timeoutSecs.value,
        ),
    )

  def from(
      name: AuthProviderName,
      command: HelperCommand,
      args: Chunk[String],
      tokenTtlSecs: Option[Long],
      timeoutSecs: Long,
  ): Either[Reject, AuthProvider] =
    for
      argv    <- argvOf(args)
      ttl     <- ttlOf(tokenTtlSecs)
      timeout <- TimeoutSecs.from(timeoutSecs)
    yield AuthProvider(name, command, argv, ttl, timeout)

  def acceptArg(arg: String): Boolean =
    arg.nonEmpty && arg.length <= 4096 && !arg.exists(c => c == '\u0000' || c == '\n' || c == '\r')

  private def argvOf(args: Chunk[String]): Either[Reject, Chunk[ProviderArg]] =
    if args.size <= MaxArgs && args.forall(acceptArg) then Right(args.map(ProviderArg.trusted))
    else Left(Reject.Args)

  private def ttlOf(raw: Option[Long]): Either[Reject, Option[TokenTtl]] =
    raw match
      case None       => Right(None)
      case Some(secs) => TokenTtl.from(secs).map(Some(_))
end AuthProvider

private object TimeoutSecsMacro:
  def literal(raw: Expr[Long])(using Quotes): Expr[TimeoutSecs] =
    import quotes.reflect.report
    raw.value match
      case None       => report.errorAndAbort("TimeoutSecs(...) takes a literal. Use TimeoutSecs.from at runtime.", raw)
      case Some(secs) =>
        TimeoutSecs.from(secs) match
          case Left(_)  => report.errorAndAbort("timeout must be from 1 to 600 seconds", raw)
          case Right(_) => '{ TimeoutSecs.trusted(${ Expr(secs) }) }

private object TokenTtlMacro:
  def literal(raw: Expr[Long])(using Quotes): Expr[TokenTtl] =
    import quotes.reflect.report
    raw.value match
      case None       => report.errorAndAbort("TokenTtl(...) takes a literal. Use TokenTtl.from at runtime.", raw)
      case Some(secs) =>
        TokenTtl.from(secs) match
          case Left(_)  => report.errorAndAbort("token ttl must be from 1 to 86400 seconds", raw)
          case Right(_) => '{ TokenTtl.trusted(${ Expr(secs) }) }
