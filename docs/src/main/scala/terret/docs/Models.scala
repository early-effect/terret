package terret.docs

import specular.*
import terret.catalog.*
import zio.test.*

/** Aliases, picker names, and the only auth cases a save or a registration can be. */
object Models extends DocSpec:
  def doc = page("Models")(
    md"""
An **alias** is a short name for an upstream model. The host uses that name. Terret sends the
upstream id and the credentials the alias names. The secret is not part of the alias.

One alias has three **picker names**. For an alias `sol` they are `sol`, `drive/sol`, and
`drive/run/sol`. `sol` forwards the client's own tools. `drive/sol` adds the read-only jobs
`find`, `status`, `export`, and `inspect`. `drive/run/sol` also offers `open` and `run`.

```mermaid
flowchart LR
  alias[Alias sol] --> proxy[sol]
  alias --> drive[drive/sol]
  alias --> run[drive/run/sol]
```

The row lives in `models.json` in the state directory. A secret, when there is one, lives only in
`credentials.json` beside it. The directory is mode 0700 and each file is mode 0600.

## What a save can be

A save from the models app or the watch form is one of four cases. A key can be present only on a
secret. Leaving the key out does not erase a key that is already stored.

| Case | What it means |
| --- | --- |
| No authentication | The upstream does not need a credential. |
| Secret | The row names a credential. The key is optional on this save. |
| Environment | The row names an environment variable. The value is not stored. |
| Provider | The row names a token command that is already stored. |

The list the editors show uses the same cases. "Key saved" appears only on a secret, and only when
that secret exists. A row with no authentication cannot claim a saved key.

## What a registration can be

`register_alias` is the job an agent calls. It stores no secret. A token command exists only when
the agent defines the provider.

| Case | What it means |
| --- | --- |
| No authentication | The alias has no credential. |
| Environment | The alias names an environment variable. |
| Existing | The alias names a provider that is already stored. The command is left as it is. |
| Define | The alias names a provider and this call records the command. |

```json
{"alias":"sol","provider":{"OpenAi":{"base":"https://api.example/v1"}},"upstream":"gpt","auth":{"Existing":{"name":"bedrock"}},"worker":"Unset"}
```

`Define` carries the command, its arguments, how long a completion waits, and how long a minted
token may be reused. A command next to "no authentication" is not a value the call accepts.
A relative path is not a command. A missing provider on `Existing` is refused when the row is
stored. The helper prints `{"access_token","expires_in"}`. Terret does not store that token.

Leave the worker unset and the harness keeps its own model. A selected worker is the model key
`open` receives. A key the harness does not have fails and lists the known keys.
""",
    exampleValue(ShownAuth.words(ShownAuth.Secret(CredentialName("openai"), saved = true))).assert { words =>
      assertTrue(words == "key saved", ShownAuth.words(ShownAuth.NoAuth) == "none")
    },
    exampleValue(RegisterAuth.thinker(RegisterAuth.Existing(AuthProviderName("bedrock")))).assert { auth =>
      assertTrue(auth == ThinkerAuth.Provider(AuthProviderName("bedrock")))
    },
    exampleValue(SaveAuth.thinker(SaveAuth.NoAuth)).assert { pair =>
      assertTrue(pair == (ThinkerAuth.None, None))
    },
  )
