package terret.app.watch

private[watch] enum SignatureError:
  case Malformed

private[watch] object WebAuthnSignature:
  /** ES256 DER integers are positive, minimally encoded, nonzero P-256 scalars. */
  def raw(der: Vector[Byte]): Either[SignatureError, Vector[Byte]] =
    def unsigned(index: Int): Option[Int]                                 = der.lift(index).map(_ & 0xff)
    def integer(offset: Int): Either[SignatureError, (Vector[Byte], Int)] =
      for
        tag    <- unsigned(offset).toRight(SignatureError.Malformed)
        length <- unsigned(offset + 1).toRight(SignatureError.Malformed)
        _      <- Either.cond(
          tag == 2 && length >= 1 && length <= 33 && offset + 2 + length <= der.size,
          (),
          SignatureError.Malformed,
        )
        encoded = der.slice(offset + 2, offset + 2 + length)
        first <- encoded.headOption.toRight(SignatureError.Malformed)
        _     <- Either.cond(
          (first & 0x80) == 0 && !(length > 1 && first == 0 && encoded.lift(1).exists(b => (b & 0x80) == 0)),
          (),
          SignatureError.Malformed,
        )
        scalar = if first == 0 then encoded.drop(1) else encoded
        number = BigInt(1, scalar.toArray)
        _ <- Either.cond(scalar.size <= 32 && number > 0 && number < p256Order, (), SignatureError.Malformed)
      yield (Vector.fill(32 - scalar.size)(0.toByte) ++ scalar, offset + 2 + length)
    for
      _ <- Either.cond(
        unsigned(0).contains(0x30) && unsigned(1).contains(der.size - 2) && der.size <= 72,
        (),
        SignatureError.Malformed,
      )
      r <- integer(2)
      s <- integer(r._2)
      _ <- Either.cond(s._2 == der.size, (), SignatureError.Malformed)
    yield r._1 ++ s._1

  private val p256Order = BigInt("ffffffff00000000ffffffffffffffffbce6faada7179e84f3b9cac2fc632551", 16)
end WebAuthnSignature
