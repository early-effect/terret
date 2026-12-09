package terret.catalog

/** How an alias authenticates to its endpoint. The secret, when there is one, is not a field. */
enum ThinkerAuth:
  case None
  case Secret(name: CredentialName)
  case Env(name: EnvName)
  case Provider(name: AuthProviderName)
