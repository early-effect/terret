package terret.catalog

import zio.json.JsonCodec

/** A save from an editor. A key is present only when this save writes a secret. `None` as the key leaves the stored
  * one.
  */
enum SaveAuth derives JsonCodec:
  case NoAuth
  case Secret(name: CredentialName, key: Option[terret.catalog.Secret])
  case Env(name: EnvName)
  case Provider(name: AuthProviderName)

object SaveAuth:
  def from(auth: ThinkerAuth, key: Option[terret.catalog.Secret]): SaveAuth = auth match
    case ThinkerAuth.None           => NoAuth
    case ThinkerAuth.Secret(name)   => Secret(name, key)
    case ThinkerAuth.Env(name)      => Env(name)
    case ThinkerAuth.Provider(name) => Provider(name)

  def thinker(auth: SaveAuth): (ThinkerAuth, Option[terret.catalog.Secret]) = auth match
    case NoAuth            => (ThinkerAuth.None, None)
    case Secret(name, key) => (ThinkerAuth.Secret(name), key)
    case Env(name)         => (ThinkerAuth.Env(name), None)
    case Provider(name)    => (ThinkerAuth.Provider(name), None)
end SaveAuth
