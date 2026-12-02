package terret.app

import heddle.oauth.passkey.UserVerification
import terret.mcp.McpApprovalQueue.Lifetime
import zio.{Chunk, Config, Duration}

import java.nio.file.Path

/** Relying party for passkey step-up. An empty origin set accepts no assertion. `file` absent keeps the store in
  * memory. The path is not expanded and is not read until the store layer builds.
  */
final case class PasskeySettings(
    rpId: String,
    origins: Set[String],
    userVerification: UserVerification,
    file: Option[Path],
    mcpStepUp: McpStepUpSettings = McpStepUpSettings(),
    approvalTimeout: Lifetime = Lifetime.default,
)

object PasskeySettings:
  val closed: PasskeySettings =
    PasskeySettings("localhost", Set.empty, UserVerification.Required, None)

  private val dnsLabel = "[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?".r

  private[app] val rpIdConfig: Config[String] =
    Config.string
      .mapOrFail(value => relyingParty(value).left.map(identityError(_)).map(_ => value))
      .nested("rpId")
      .withDefault(closed.rpId)

  private[app] val originsConfig: Config[String] =
    Config.string
      .mapOrFail(value => originList(value).left.map(identityError(_)).map(_ => value))
      .nested("origins")
      .withDefault("")

  private[app] def identity(rpId: String, origins: String): Either[IdentityError, (String, Set[String])] =
    for
      rp      <- relyingParty(rpId)
      allowed <- originList(origins)
      _       <- Either.cond(allowed.forall(_.acceptsRpId(rp)), (), IdentityError.RpIdMismatch)
    yield (rp, allowed.map(_.value).toSet)

  private def relyingParty(value: String): Either[IdentityError, String] =
    val rp     = value.trim
    val labels = rp.split("\\.", -1)
    Either.cond(
      rp == "localhost" || (rp.length <= 253 && labels.length >= 2 &&
        labels.forall(dnsLabel.matches) && labels.last.exists(c => c >= 'a' && c <= 'z') &&
        !labels.last.matches("0x[0-9a-f]+")),
      rp,
      IdentityError.RpId,
    )

  private def originList(value: String): Either[IdentityError, List[WatchOrigin]] =
    if value.trim.isEmpty then Right(Nil)
    else
      value.split(",", -1).foldRight[Either[IdentityError, List[WatchOrigin]]](Right(Nil)) { (part, acc) =>
        for
          origin <- WatchOrigin.from(part.trim).left.map(_ => IdentityError.Origin)
          rest   <- acc
        yield origin :: rest
      }

  private[app] enum IdentityError(val key: String, val detail: String):
    case RpId extends IdentityError("rpId", "expected a lowercase WebAuthn relying-party domain or localhost")
    case Origin
        extends IdentityError("origins", "expected a comma-separated list of browser origins (HTTPS or loopback HTTP)")
    case RpIdMismatch
        extends IdentityError("origins", "each browser origin must match or be a subdomain of the relying-party ID")

  private[app] def identityError(error: IdentityError, parent: Chunk[String] = Chunk.empty): Config.Error =
    Config.Error.InvalidData(if parent.isEmpty then parent else parent :+ error.key, error.detail)
end PasskeySettings

enum PasskeyError:
  case RpId, Origins, RpIdMismatch
  case UserVerification(value: String)
  case File
  case ApprovalTimeout(value: Duration)
