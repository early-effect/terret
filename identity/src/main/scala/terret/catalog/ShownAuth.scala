package terret.catalog

import zio.json.JsonCodec

/** What an editor may show. A saved key exists only on a secret. */
enum ShownAuth derives JsonCodec:
  case NoAuth
  case Secret(name: CredentialName, saved: Boolean)
  case Env(name: EnvName)
  case Provider(name: AuthProviderName)

object ShownAuth:
  def from(auth: ThinkerAuth, saved: Boolean): ShownAuth = auth match
    case ThinkerAuth.None           => NoAuth
    case ThinkerAuth.Secret(name)   => ShownAuth.Secret(name, saved)
    case ThinkerAuth.Env(name)      => ShownAuth.Env(name)
    case ThinkerAuth.Provider(name) => ShownAuth.Provider(name)

  def kind(auth: ShownAuth): String = auth match
    case NoAuth                 => "none"
    case ShownAuth.Secret(_, _) => "secret"
    case ShownAuth.Env(_)       => "env"
    case ShownAuth.Provider(_)  => "provider"

  def words(auth: ShownAuth): String = auth match
    case ShownAuth.Secret(_, true) => "key saved"
    case other                     => kind(other)
end ShownAuth
