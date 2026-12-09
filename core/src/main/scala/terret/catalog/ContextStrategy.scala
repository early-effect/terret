package terret.catalog

import zio.{UIO, ULayer, ZIO, ZLayer}

/** Which transcript policy an alias uses. Fail-closed sends the client's transcript unchanged. */
enum StrategyName:
  case FailClosed

/** The transcript a completion forwards. A new strategy is a new match here, not a silent default. */
trait ContextStrategy:
  def forward[A](name: StrategyName, transcript: A): UIO[A]

object ContextStrategy:
  val failClosed: ContextStrategy = new:
    def forward[A](name: StrategyName, transcript: A): UIO[A] =
      name match
        case StrategyName.FailClosed => ZIO.succeed(transcript)

  val live: ULayer[ContextStrategy] = ZLayer.succeed(failClosed)
end ContextStrategy
