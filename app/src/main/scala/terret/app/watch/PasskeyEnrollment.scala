package terret.app.watch

import heddle.crypto.Digest
import heddle.mcp.approval.{ChallengeBinding, ChallengeFault, ChallengeStore, Issued}
import heddle.mcp.protocol.CanonicalArgs
import heddle.oauth.passkey.{EnrollmentStore, PasskeyPolicy, PasskeyStore, PasskeyStoreError, RegistrationAttestation}
import zio.json.ast.Json
import zio.{Chunk, IO, Random, Ref, Semaphore, UIO, ZIO, ZLayer, durationInt}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import java.util.Base64

private[app] enum EnrollmentState:
  case Disabled, Empty, Enrolled

private[watch] enum EnrollmentError:
  case OriginsMissing, Origin, BootstrapClosed
  case Challenge(fault: ChallengeFault)
  case Invalid(error: RegistrationAttestation.Error)
  case Store(error: PasskeyStoreError)

private[watch] final case class EnrollmentViewer(viewer: WatchViewer, origin: String, csrf: String)
private[watch] final case class RegistrationReply(
    challenge: String,
    credentialId: String,
    clientData: String,
    attestation: String,
)
private[watch] final case class RegistrationOptions(
    issued: Issued,
    userHandle: Chunk[Byte],
    excluded: Chunk[Chunk[Byte]],
)

private[app] final class PasskeyEnrollment private (
    val policy: PasskeyPolicy,
    val store: PasskeyStore,
    ids: Ref[Chunk[Chunk[Byte]]],
    gate: Semaphore,
    challenges: ChallengeStore,
    digest: Digest,
    random: Random,
    handle: Chunk[Byte],
):
  def state: UIO[EnrollmentState] =
    if policy.origins.isEmpty then ZIO.succeed(EnrollmentState.Disabled)
    else ids.get.map(current => if current.isEmpty then EnrollmentState.Empty else EnrollmentState.Enrolled)

  def start(viewer: EnrollmentViewer): IO[EnrollmentError, RegistrationOptions] =
    for
      _      <- allowed(viewer)
      known  <- ids.get
      _      <- enrollmentAllowed(viewer, known)
      issued <- challenges.issue(binding(viewer), 180.seconds).withRandom(random).mapError(EnrollmentError.Challenge(_))
    yield RegistrationOptions(issued, handle, known)

  def complete[R, E](viewer: EnrollmentViewer, reply: RegistrationReply)(
      approve: ZIO[R, E, Unit]
  ): ZIO[R, E | EnrollmentError, Unit] =
    allowed(viewer) *> gate.withPermit {
      for
        known <- ids.get
        _     <- enrollmentAllowed(viewer, known)
        _     <- approve.withRandom(random).when(known.nonEmpty)
        _     <- challenges.take(reply.challenge, binding(viewer)).mapError(EnrollmentError.Challenge(_))
        _     <- ZIO
          .fromEither(RegistrationAttestation.client(reply.clientData, reply.challenge, viewer.origin))
          .mapError(EnrollmentError.Invalid(_))
        hash <- digest.sha256(PasskeyEnrollment.utf8(policy.rpId))
        key  <- ZIO
          .fromEither(
            RegistrationAttestation.credential(reply.attestation, reply.credentialId, hash, policy.userVerification)
          )
          .mapError(EnrollmentError.Invalid(_))
        _ <- register(key)
      yield ()
    }

  private def register(key: RegistrationAttestation.Credential): IO[EnrollmentError, Unit] =
    // Heddle updates memory before saving. Close bootstrap even if that save reports a failure.
    store
      .register(key.id, key.cose, Some(handle))
      .ensuring(
        store
          .get(key.id)
          .flatMap(found =>
            ids.update(current => if found.nonEmpty && !current.contains(key.id) then current :+ key.id else current)
          )
      )
      .uninterruptible
      .mapError(EnrollmentError.Store(_))

  private def allowed(viewer: EnrollmentViewer): IO[EnrollmentError, Unit] =
    if policy.origins.isEmpty then ZIO.fail(EnrollmentError.OriginsMissing)
    else ZIO.fail(EnrollmentError.Origin).unless(policy.origins.contains(viewer.origin)).unit

  private def enrollmentAllowed(viewer: EnrollmentViewer, known: Chunk[Chunk[Byte]]): IO[EnrollmentError, Unit] =
    ZIO.fail(EnrollmentError.BootstrapClosed).when(!viewer.viewer.signedIn && known.nonEmpty).unit

  private def binding(viewer: EnrollmentViewer): ChallengeBinding =
    val args =
      Json.Obj(
        "actor"  -> Json.Str(viewer.viewer.id),
        "origin" -> Json.Str(viewer.origin),
        "csrf"   -> Json.Str(viewer.csrf),
      )
    ChallengeBinding("terret", "watch_passkey_registration", CanonicalArgs.hash(args))
end PasskeyEnrollment

private[app] object PasskeyEnrollment:
  def layer(
      policy: PasskeyPolicy,
      path: Option[Path],
      owner: String,
  ): ZLayer[Digest & ChallengeStore, PasskeyStoreError, PasskeyEnrollment] =
    ZLayer.fromZIO {
      for
        digest     <- ZIO.service[Digest]
        challenges <- ZIO.service[ChallengeStore]
        loaded     <- path match
          case Some(file) => EnrollmentStore.file(file)
          case None       => ZIO.service[PasskeyStore].provide(PasskeyStore.memory).map(_ -> Chunk.empty[Chunk[Byte]])
        (store, known) = loaded
        ids    <- Ref.make(known)
        gate   <- Semaphore.make(1)
        handle <- digest.sha256(utf8(s"terret/watch/passkey\u0000${policy.rpId}\u0000$owner"))
        random <- ZIO.succeed(Random.RandomScala(new scala.util.Random(new java.security.SecureRandom())))
      yield PasskeyEnrollment(policy, store, ids, gate, challenges, digest, random, handle)
    }

  private def utf8(value: String): Chunk[Byte] = Chunk.fromArray(value.getBytes(UTF_8))

  private[watch] def base64(bytes: Chunk[Byte]): String =
    Base64.getUrlEncoder.withoutPadding.encodeToString(bytes.toArray)
end PasskeyEnrollment
