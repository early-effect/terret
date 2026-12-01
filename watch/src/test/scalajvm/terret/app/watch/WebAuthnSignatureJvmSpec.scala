package terret.app.watch

import zio.{IO, ZIO}
import zio.test.*

import java.security.{KeyPairGenerator, Signature}
import java.security.spec.ECGenParameterSpec

object WebAuthnSignatureJvmSpec extends ZIOSpecDefault:
  def spec = suite("WebAuthn signature conversion")(
    test("JCA DER signatures converted to raw64 verify as P1363 for the same P-256 key and payload") {
      for
        key <- crypto {
          val generator = KeyPairGenerator.getInstance("EC")
          generator.initialize(new ECGenParameterSpec("secp256r1"))
          generator.generateKeyPair()
        }
        result <- check(Gen.chunkOfBounded(0, 512)(Gen.byte)) { payload =>
          for
            der <- crypto {
              val signer = Signature.getInstance("SHA256withECDSA")
              signer.initSign(key.getPrivate)
              signer.update(payload.toArray)
              signer.sign().toVector
            }
            raw      <- ZIO.fromEither(WebAuthnSignature.raw(der))
            verified <- crypto {
              val verifier = Signature.getInstance("SHA256withECDSAinP1363Format")
              verifier.initVerify(key.getPublic)
              verifier.update(payload.toArray)
              verifier.verify(raw.toArray)
            }
          yield assertTrue(raw.size == 64, verified)
        }
      yield result
    }
  )

  private enum CryptoError:
    case OperationFailed(cause: Throwable)

  private def crypto[A](operation: => A): IO[CryptoError, A] =
    ZIO.attempt(operation).mapError(CryptoError.OperationFailed(_))
end WebAuthnSignatureJvmSpec
