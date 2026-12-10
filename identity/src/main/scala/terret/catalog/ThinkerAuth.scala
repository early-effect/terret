package terret.catalog

import zio.json.JsonCodec

/** How an alias authenticates to its endpoint. The secret, when there is one, is not a field. */
enum ThinkerAuth derives JsonCodec:
  case None
  case Secret(name: CredentialName)
  case Env(name: EnvName)
  case Provider(name: AuthProviderName)
