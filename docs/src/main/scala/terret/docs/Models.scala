package terret.docs

import specular.*
import terret.catalog.*
import zio.Chunk
import zio.test.*

/** Aliases, picker names, and the only auth cases a save or a registration can be. */
object Models extends DocSpec:
  def doc = page("Models")(
    md"""
An **alias** is a short name for an upstream model. A chat client sends that name. Terret sends
the upstream id and the credentials the alias names. The secret is not part of the alias.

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

The watch editor lists models from the place that serves them. xAI is `GET https://api.x.ai/v1/models`.
Bedrock reads SSO profiles from `~/.aws/config` and lists one profile and one region. The model list
is that role's invoke allowlist intersected with `aws bedrock list-inference-profiles` for the region.
The page paints the profile and region from `~/.aws/config` before any AWS call. A wildcard allow
keeps the catalog except ids a deny names, and then each remaining id is checked with
`get-foundation-model-availability` after that list is on the page. A model the role is not
authorized to invoke, or that the account cannot use in the region, is left out. If that check
cannot be read, the page says so and keeps the regional catalog. An explicit allow keeps an id only when
the catalog also names it. If the role cannot read its own policies, the page says so and does not
treat the catalog as the allowlist. `Sign in` or `Refresh session` is a POST. The default profile
remints the stored Bedrock provider. Any other profile is `aws sso login` for that profile only.
`openai.*` saves `https://bedrock-mantle.<region>.api.aws/openai/v1`. `us.xai.*` and `us.amazon.*`
save `https://bedrock-runtime.<region>.amazonaws.com/openai/v1`. An Anthropic Messages id is listed
and is not saved. Any other OpenAI-compatible server is a host the user names. The suggestions are a
combo, and focusing the field opens the list. A typed id is saved when it is a legal upstream model.
The alias is that id when the id is one segment.
""",
    section("The model router")(
      md"""
An alias is also an OpenAI chat model. The client names a picker name. Terret calls that alias's
base at `/chat/completions`, with the upstream id and the alias's credential. The client's key
opens Terret's door. It is not the bearer Terret sends upstream.

Both HTTP listeners serve `/v1`. Stdio does not. The local listener is
`http://127.0.0.1:8080/v1`. The tunnel listener is the watch port on `127.0.0.1`, 8081 unless
`watch.port` says otherwise. A client off this machine uses the HTTPS origin in front of that
port, and the path is still `/v1`. Neither listener asks for a passkey on `/v1`.

The API key is the [configured key](config.html#key). Send it as `Authorization: Bearer`.
`/mcp` uses the header `x-terret-key` instead. A missing or wrong bearer is `401` and does not
call the upstream. That bearer is not copied onto the upstream request.

`POST` needs `Content-Type: application/json`. A browser cross-site post is refused. A client
that sends no `Origin` is accepted.

```text
curl http://127.0.0.1:8080/v1/models -H "Authorization: Bearer <the key from terret.conf>"
```

```text
curl http://127.0.0.1:8080/v1/chat/completions -H "Authorization: Bearer <the key from terret.conf>" -H "Content-Type: application/json" -d '{"model":"sol","messages":[{"role":"user","content":"hi"}]}'
```

An OpenAI client uses that base URL, that key, and a picker name as the model.

`GET /v1/models` lists every picker name. Each entry is `{"id","object":"model","owned_by":"terret"}`
inside `{"object":"list","data":[...]}`.

`POST /v1/chat/completions` requires `model` and `messages`. `model` is the picker name, not the
upstream id. An upstream id that is not itself a picker name is unknown. Terret replaces `model`
with the upstream id and sends the rest of the JSON on, including `stream`, `temperature`, and
`tools`. The request is read in full, up to 8 MiB. The upstream status and body come back as the
upstream sent them, and the body is streamed. A context-window error comes back unchanged. The
transcript is the one the client wrote.

| Name | What the upstream is offered |
| --- | --- |
| `sol` | The client's tools, unchanged. |
| `drive/sol` | Those tools, plus `find`, `status`, `export`, and `inspect`. |
| `drive/run/sol` | Those, plus `open` and `run`. |

`open` on `drive/run/sol` requires a model only when the alias selected a worker. That value is a
const, and it is the harness key, not the upstream id. An unset worker leaves the harness its own
model. `run` names the session id. Chat Stop does not stop that turn. `cancel` does. A `tools`
value that is not an array is refused before any upstream call.

The upstream base is the alias's OpenAI URL. A loopback base may be `http`. Any other base is
`https`.

| Alias auth | What upstream receives |
| --- | --- |
| No authentication | No `Authorization` header. |
| Secret | `Bearer` and the stored credential. A missing credential does not call upstream. |
| Environment | `Bearer` and the variable's value. A missing variable does not call upstream. |
| Provider | `Bearer` and a token minted from the helper. A `401` from upstream mints once more with refresh and retries that call. A secret or an environment variable returns that `401` unchanged. |

The helper's stdout is still `{"access_token","expires_in"}`. Terret does not store that token.

An upstream response is not rewritten. Terret writes its own body only for the cases below. The
body is `{"error":{"message","type"}}`. An unknown model also sets `code` to `model_not_found`.
The door key and the upstream secret are not in the message.

| Status | type | When |
| --- | --- | --- |
| 401 | `authentication_error` | The bearer is missing or wrong. |
| 400 | `invalid_request_error` | The body is not a JSON object, `model` or `messages` is missing, or `tools` is not an array. |
| 413 | `invalid_request_error` | The body is larger than 8 MiB. |
| 404 | `invalid_request_error` | The picker name is unknown. |
| 502 | `api_error` | The upstream cannot be reached. |
| 503 | `api_error` | The catalog cannot be read, or the named credential, environment variable, or provider is unavailable. |
| 504 | `api_error` | A provider timed out. A browser login that does not finish names that provider. |

This router is not the harness. A session's model is the worker on the alias, or the harness
default. The chat `model` is only the picker name.
"""
    ),
    exampleValue(ShownAuth.words(ShownAuth.Secret(CredentialName("openai"), saved = true))).assert { words =>
      assertTrue(words == "key saved", ShownAuth.words(ShownAuth.NoAuth) == "none")
    },
    exampleValue(RegisterAuth.thinker(RegisterAuth.Existing(AuthProviderName("bedrock")))).assert { auth =>
      assertTrue(auth == ThinkerAuth.Provider(AuthProviderName("bedrock")))
    },
    exampleValue(SaveAuth.thinker(SaveAuth.NoAuth)).assert { pair =>
      assertTrue(pair == (ThinkerAuth.None, None))
    },
    exampleValue(Route.names(Alias("sol"))).assert { names =>
      assertTrue(names == Chunk("sol", "drive/sol", "drive/run/sol"))
    },
  )
