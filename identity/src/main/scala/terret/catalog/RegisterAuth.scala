package terret.catalog

import zio.json.JsonCodec

/** An agent registration. There is no secret. A command exists only when the agent defines the provider. */
enum RegisterAuth derives JsonCodec:
  case NoAuth
  case Env(name: EnvName)
  case Existing(name: AuthProviderName)
  case Define(spec: AuthProvider)

object RegisterAuth:
  def thinker(auth: RegisterAuth): ThinkerAuth = auth match
    case NoAuth                      => ThinkerAuth.None
    case RegisterAuth.Env(name)      => ThinkerAuth.Env(name)
    case RegisterAuth.Existing(name) => ThinkerAuth.Provider(name)
    case RegisterAuth.Define(spec)   => ThinkerAuth.Provider(spec.name)
