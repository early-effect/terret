package terret.app

import heddle.oauth.passkey.UserVerification
import terret.mcp.McpApprovalQueue.Lifetime
import zio.Duration

import java.nio.file.Path

/** Relying party for passkey step-up. An empty origin set accepts no assertion. `file` absent keeps the store in
  * memory. The path is not expanded and is not read until the store layer builds.
  */
final case class PasskeySettings(
    rpId: String,
    origins: Set[String],
    userVerification: UserVerification,
    file: Option[Path],
    mcpStepUp: Boolean = false,
    approvalTimeout: Lifetime = Lifetime.default,
)

object PasskeySettings:
  val closed: PasskeySettings =
    PasskeySettings("localhost", Set.empty, UserVerification.Required, None)

enum PasskeyError:
  case RpId
  case UserVerification(value: String)
  case File
  case ApprovalTimeout(value: Duration)
