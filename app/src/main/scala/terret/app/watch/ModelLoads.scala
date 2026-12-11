package terret.app.watch

import zio.json.*
import zio.{Promise, Ref, Scope, UIO, ZIO}

/** One in-flight Bedrock catalog. The page offers the work and returns. The catalog request waits for the role list.
  * The access request waits for the availability filter. Both share the fiber started by the page.
  */
trait ModelLoads:
  def live: Boolean
  def offer(key: ModelLoads.Key)(load: UIO[(ModelForm, Option[UIO[ModelForm]])]): UIO[Unit]
  def catalog(key: ModelLoads.Key): UIO[Option[ModelForm]]
  def access(key: ModelLoads.Key): UIO[Option[ModelForm]]
  def forget(profile: String): UIO[Unit]

object ModelLoads:
  final case class Key(profile: String, region: String)

  private final case class Slot(
      catalog: Promise[Nothing, ModelForm],
      access: Promise[Nothing, Option[ModelForm]],
  )

  val ignore: ModelLoads = new:
    def live: Boolean                                                              = false
    def offer(key: Key)(load: UIO[(ModelForm, Option[UIO[ModelForm]])]): UIO[Unit] = ZIO.unit
    def catalog(key: Key): UIO[Option[ModelForm]]                                  = ZIO.none
    def access(key: Key): UIO[Option[ModelForm]]                                   = ZIO.none
    def forget(profile: String): UIO[Unit]                                         = ZIO.unit

  def make: ZIO[Scope, Nothing, ModelLoads] =
    ZIO.scope.flatMap { scope =>
      Ref.make(Map.empty[Key, Slot]).map(slots => Live(scope, slots))
    }

  def body(form: ModelForm): String =
    ModelBody(
      form.models.toList,
      form.regions.toList,
      form.role,
      form.session.productPrefix,
      form.access.getOrElse(""),
      form.unavailable.getOrElse(""),
      form.checking,
    ).toJson

  private final case class ModelBody(
      models: List[String],
      regions: List[String],
      role: String,
      session: String,
      note: String,
      unavailable: String,
      checking: Boolean,
  ) derives JsonEncoder

  private final class Live(scope: Scope, slots: Ref[Map[Key, Slot]]) extends ModelLoads:
    def live: Boolean = true

    def offer(key: Key)(load: UIO[(ModelForm, Option[UIO[ModelForm]])]): UIO[Unit] =
      for
        catalog <- Promise.make[Nothing, ModelForm]
        access  <- Promise.make[Nothing, Option[ModelForm]]
        slot = Slot(catalog, access)
        _ <- slots.modify { map =>
          map.get(key) match
            case Some(_) => (ZIO.unit, map)
            case None    =>
              val run = load
                .flatMap { (shown, rest) =>
                  catalog.succeed(shown) *> (rest match
                    case None         => access.succeed(None)
                    case Some(review) => review.map(done => Some(done)).flatMap(access.succeed))
                }
                .forkIn(scope)
              (run.unit, map.updated(key, slot))
        }.flatten
      yield ()

    def catalog(key: Key): UIO[Option[ModelForm]] =
      slots.get.flatMap {
        _.get(key) match
          case None       => ZIO.none
          case Some(slot) => slot.catalog.await.map(Some(_))
      }

    def access(key: Key): UIO[Option[ModelForm]] =
      slots.get.flatMap {
        _.get(key) match
          case None       => ZIO.none
          case Some(slot) =>
            slot.access.await.flatMap {
              case Some(form) => ZIO.some(form)
              case None       => slot.catalog.await.map(Some(_))
            }
      }

    def forget(profile: String): UIO[Unit] =
      slots.update(_.filterNot(_._1.profile == profile))
  end Live
end ModelLoads
