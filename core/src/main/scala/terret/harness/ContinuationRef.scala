package terret.harness

import java.nio.charset.StandardCharsets.UTF_8

/** A provider's bounded, non-secret continuation identifier. Only that provider interprets the payload. */
final class ContinuationRef private (val harness: HarnessKey, val version: Int, val payload: String):
  override def equals(other: Any): Boolean = other match
    case that: ContinuationRef => harness == that.harness && version == that.version && payload == that.payload
    case _                     => false

  override def hashCode(): Int = (harness, version, payload).hashCode()

  override def toString: String = s"ContinuationRef(${harness.value}, $version)"
end ContinuationRef

object ContinuationRef:
  val MaxPayloadBytes: Int = 4096

  def from(harness: HarnessKey, version: Int, payload: String): Either[ContinuationError, ContinuationRef] =
    if version < 0 then Left(ContinuationError.InvalidVersion)
    else if payload.isEmpty then Left(ContinuationError.EmptyPayload)
    else if payload.length > MaxPayloadBytes then Left(ContinuationError.PayloadTooLarge)
    else if !UTF_8.newEncoder().canEncode(payload) then Left(ContinuationError.InvalidPayload)
    else if payload.getBytes(UTF_8).length > MaxPayloadBytes then Left(ContinuationError.PayloadTooLarge)
    else Right(new ContinuationRef(harness, version, payload))
end ContinuationRef

enum ContinuationError:
  case InvalidVersion, EmptyPayload, InvalidPayload, PayloadTooLarge

enum SavedContinuation:
  case ProcessLocal, Pending
  case Saved(ref: ContinuationRef)
