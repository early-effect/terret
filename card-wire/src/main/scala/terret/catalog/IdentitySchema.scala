package terret.catalog

import heddle.Schema
import heddle.endpoint.SchemaDoc
import terret.model.ModelKey

/** JSON Schema for the identity types. Decoding stays on the JSON codec, which rejects an illegal value. */
object IdentitySchema:
  given Schema[Alias]            = Schema.of(SchemaDoc.Str(None))
  given Schema[BaseUrl]          = Schema.of(SchemaDoc.Str(None))
  given Schema[UpstreamModel]    = Schema.of(SchemaDoc.Str(None))
  given Schema[CredentialName]   = Schema.of(SchemaDoc.Str(None))
  given Schema[EnvName]          = Schema.of(SchemaDoc.Str(None))
  given Schema[AuthProviderName] = Schema.of(SchemaDoc.Str(None))
  given Schema[HelperCommand]    = Schema.of(SchemaDoc.Str(None))
  given Schema[Secret]           = Schema.of(SchemaDoc.Str(None))
  given Schema[ModelKey]         = Schema.of(SchemaDoc.Str(None))
  given Schema[ProviderArg]      = Schema.of(SchemaDoc.Str(None))
  given Schema[TimeoutSecs]      = Schema.of(SchemaDoc.Integer(Some("int64")))
  given Schema[TokenTtl]         = Schema.of(SchemaDoc.Integer(Some("int64")))
  given Schema[Provider]         = Schema.derived
  given Schema[Worker]           = Schema.derived
  given Schema[AuthProvider]     = Schema.derived
  given Schema[ShownAuth]        = Schema.derived
  given Schema[SaveAuth]         = Schema.derived
  given Schema[RegisterAuth]     = Schema.derived
