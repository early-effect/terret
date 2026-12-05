package terret.session

/** Identifies one admitted turn within the lifetime of its Terret journal. */
final case class TurnRef private[terret] (session: SessionId, epoch: Long)
