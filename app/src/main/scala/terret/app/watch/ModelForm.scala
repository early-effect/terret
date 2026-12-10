package terret.app.watch

import zio.Chunk

/** What the models editor can post. `save` is absent when the source has no base or no credential it can name. */
final case class PreparedSave(base: String, auth: String, authName: String)

final case class ModelForm(
    models: Chunk[String],
    unavailable: Option[String],
    save: Option[PreparedSave],
    hosts: Chunk[String],
    regions: Chunk[String],
    region: String,
    workers: Chunk[String],
    profiles: Chunk[String] = Chunk.empty,
    profile: String = "",
    role: String = "",
    session: AwsSession = AwsSession.SignedOut,
)

enum AwsSession:
  case SignedOut
  case SignedIn

object ModelForm:
  val empty: ModelForm =
    ModelForm(Chunk.empty, None, None, Chunk.empty, Chunk("us-east-1"), "us-east-1", Chunk.empty)
