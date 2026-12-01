package terret.app.watch

import heddle.mcp.approval.{ChallengeBinding, ChallengeFault, ChallengeStore, Issued, WebAuthnFault, WebAuthnVerifier}
import heddle.mcp.protocol.CanonicalArgs
import zio.{IO, ZIO, durationInt}
import zio.json.ast.Json

private[watch] enum PasskeyLoginError:
  case Closed
  case Challenge(fault: ChallengeFault)
  case Invalid(fault: WebAuthnFault)

private[app] final class PasskeyLogin(val enrollment: PasskeyEnrollment, challenges: ChallengeStore):
  private[watch] def begin(browser: String): IO[PasskeyLoginError, Issued] =
    enrolled *> challenges
      .issue(binding(browser), 3.minutes)
      .withRandom(WatchSecrets.challengeRandom)
      .mapError(PasskeyLoginError.Challenge(_))

  private[watch] def complete(
      browser: String,
      challenge: String,
      assertion: Json.Obj,
  ): ZIO[WebAuthnVerifier, PasskeyLoginError, Unit] =
    enrolled *> challenges
      .take(challenge, binding(browser))
      .mapError(PasskeyLoginError.Challenge(_)) *> ZIO
      .serviceWithZIO[WebAuthnVerifier](_.verify(challenge, assertion))
      .mapError(PasskeyLoginError.Invalid(_))

  private def enrolled: IO[PasskeyLoginError, Unit] =
    enrollment.state.flatMap(state => ZIO.fail(PasskeyLoginError.Closed).unless(state == EnrollmentState.Enrolled).unit)

  private def binding(browser: String): ChallengeBinding =
    ChallengeBinding("terret", "watch_passkey_login", CanonicalArgs.hash(Json.Obj("browser" -> Json.Str(browser))))
end PasskeyLogin
