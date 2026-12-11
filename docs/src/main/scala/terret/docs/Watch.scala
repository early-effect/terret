package terret.docs

import specular.*

/** The tunnel watch page: the session list, the live feed, and steering. */
object Watch extends DocSpec:
  def doc = page("Watch")(
    md"""
The **watch** page is a browser over the sessions this process holds. You use it to see a turn
and, when step-up is on, to approve one mutating call. A **step-up** is that extra approval.
The host waits. You confirm in the browser. The call then continues.

```mermaid
sequenceDiagram
  participant Host
  participant Terret
  participant You
  Host->>Terret: mutating tool call
  Terret->>You: approval on /watch
  You->>Terret: passkey assertion
  Terret->>Host: tool result
```

It runs on a separate listener at `127.0.0.1:8081` by default. `./histos run app` prints
`http://127.0.0.1:<port>/watch` when that listener binds. Enable native passkey login, GitHub
OAuth, Cloudflare Access, or any combination. With zero providers, the watch listener stays closed.
`/mcp` on both HTTP listeners requires `x-terret-key`. The local listener and stdio offer no watch UI.

Open `/watch/login` for native passkey or GitHub sign-in. After GitHub redirects back, choose
**Open watch**. A verified Cloudflare Access assertion opens `/watch` directly. Native and GitHub
sessions offer **Sign out**. To end a Cloudflare session, sign out through Cloudflare Access.
`terret.passkey.mcpStepUp` does not affect native passkey sign-in, steering, or enrollment.
See [Config](config.html#watch-authentication) for the keys and [Operations](operations.html#watch-authentication)
for setup.

## Reading

`GET /watch` lists sessions. `GET /watch/{id}` shows that session. An id that is not a session
is the same generic denial as a missing token: status 401, body `access denied`, and the value
is not echoed. Opening, running, open, and settled sessions stay listed. A settled session
shows its turn outcome and that another run is accepted. Ended means the session was closed,
retired, or revoked. An ended session stays listed while
`inactive` is `show` (the default) and its id is not in `gone`. `inactive=hide` drops ended
sessions from the list and leaves the journal alone.

View controls are GET links. The query is the shareable view. Absent keys mean the defaults.
An unknown key, a value past its cap, or more than 17 keys is status 400, body `bad query`, and
the value is not echoed. `after` and `datastar` are reserved for the live feed and are not view
keys.

| Key | Default | Meaning |
| --- | --- | --- |
| `kinds` | every kind except `Thought` and `Turn` | Comma-separated event kinds. A name that is not a kind is a bad query. |
| `tool` | unset | Keep rows for that tool. |
| `status` | unset | Keep rows for that status. |
| `q` | unset | A search string. It is CSS-escaped into a nonce'd style, so it cannot close the style element. |
| `layout` | `tree` | `tree`, `timeline`, `panel`, or `tools`. `tools` lists each tool call and the program an execute, bash, or terminal call would run. |
| `output` | `64k` | `20`, `64k`, or `full`. |
| `inactive` | `show` | `show` or `hide`. |
| `keys` | `vim` | `vim` or `plain`. The page client uses this table for keyboard navigation. |
| `open` | empty | Row ids whose details are expanded. |
| `gone` | empty | Closed, retired, or revoked session ids hidden from the list. |
| `row` | unset | The row the page scrolls to. |
| `view` | `sessions` | `sessions`, `tools`, `models`, or `account`. Sessions is the feed. Tools is the catalog of every MCP tool Terret exposes, including tools no session has called. Models is the alias editor. Account is passkeys and sign out. |
| `code` | unset | On the tools view, the tool whose generated Scala is shown. Letters, digits, and underscores. A name that is not in the catalog still loads the list. |
| `source` | `xai` | On the models view: `xai`, `bedrock`, or `other`. |
| `region` | unset | Bedrock region, such as `us-west-2`. One token, no spaces. A partition such as `us` is refused. Absent uses a region from that role's allowlist, then the profile's region. |
| `profile` | unset | An SSO profile from `~/.aws/config`. One token, no spaces, and not a leading dash. Absent uses `DSH_BEDROCK_PROFILE`, then `AWS_PROFILE`, then `us-dev`, when that name is an SSO profile. |
| `host` | unset | The host named for any other OpenAI-compatible server. |

`GET /watch?view=tools` lists every MCP tool Terret exposes. Choosing one sets `code` and shows
two texts: the Scala generated from that tool's schema, and the implementation that runs the tool.
`layout=tools` is the feed of tool calls a session has already made.

A row's details control is a GET link that adds or removes that id in `open`. Child rows stay
under their parent. Text, tool names, and statuses are redacted before they are written into the
page, and the markup escapes them.

`GET /watch/{id}/events` is the live feed, `text/event-stream`. The cursor is `Last-Event-ID`
when that header is present, otherwise `after`. Both are exclusive. A negative, non-numeric, or
oversized cursor is a bad query. The first frame marks the feed live. Later frames replace the
feed element. A heartbeat is a comment, not an event. Eight streams per viewer, then status 429,
body `too many streams`. Terret identifies a viewer by their signed-in provider or by a hash of
its verified Access JWT. Closing the stream releases the slot. Interrupting the feed leaves the turn running.
`cancel` is still the only stop.

`/watch.js` is the linked Scala.js client for this page, built with ascent's DOM on the same
Scala.js toolchain as the session card. The app build links the client and packages it as the
classpath resource `terret/watch-client.js`. The client scrolls the feed, moves focus, and calls `location.assign` only for a picker
value that starts with `/watch`, for the current URL with the `q` parameter set or removed, or
for the `href` of the selected row, or for a validated watch destination after approval. It opens
an `EventSource` on the feed's `data-stream`
attribute and applies `datastar-patch-elements` frames. It also handles mutating watch forms with
same-origin fetch and WebAuthn approval, as described below. It calls no MCP tools. `/watch.css`
is the style. Both are `script-src 'self'` and
`style-src 'self'`. The document adds a per-response nonce for its own style. The page does not
inline the client.
""",
    section("MCP approvals")(
      md"""
Mutating MCP tools require a fresh passkey assertion when `terret.passkey.mcpStepUp` is `true`
(default `false`). With a configured watch listener and a compatible passkey origin,
authenticated HTTP MCP calls that need approval can wait while you review them out of band in
`/watch`. A headless MCP client makes its normal tool call; the browser handles WebAuthn for that
call, using Touch ID on supported Macs or another enrolled passkey. Open `/watch` on the
configured passkey origin, for example [terret.earlyeffect.rocks/watch](https://terret.earlyeffect.rocks/watch),
and sign in as the owner.

**Pending MCP approvals** shows each tool, its workspace or session when present, a short argument
preview, and when the request expires. Large values are shortened and arbitrary downstream tool
arguments are hidden. The page renders the current queue on load and uses a server-sent event stream
for changes; it works even with no session selected.

- **Approve (Touch ID)** asks the browser to verify an enrolled passkey for that one call. The
  waiting MCP client receives the normal tool result after execution. The watch page stays open.
- **Deny** ends the call with `approval_denied` and requires no passkey ceremony.
- Expiry ends the call with `approval_timeout` and a `watchUrl`. Open the watch page and retry the
  call to create a fresh request. The server defaults to 120 seconds; see [Config](config.html#passkey).

The queue holds up to 32 pending calls. When full it returns `approval_queue_full`. Calls and
approvals are held in memory for the lifetime of the running process. Each call must be approved
separately. See [Security](security.html#mcp-passkey-step-up) for inline clients and challenge binding.
"""
    ),
    md"""
## Steering

Steering is POST, on the tunnel listener only. On the configured watch origin, each request requires a
fresh passkey assertion in `x-terret-step-up`, plus the synchronizer token in the form field `csrf`.
A loopback host that is not that origin accepts the same forms with the synchronizer token and no
assertion. A request on the configured origin without an assertion returns 403 with `approval_required`
and a single-use challenge. The challenge binds
`watch_mutation` to the method, path, rendered query, and UTF-8 form body, including `csrf`.
The [Security](security.html) page specifies the header and assertion format.

Ordinary watch forms use the Scala.js client to complete approval:

1. Submitting captures the action URL, query, and URL-encoded form once. The capture includes
   `csrf`, the keyboard mode, and the actual submit button, so **Stop and send** keeps `mode=stop`.
2. The client sends that request without an assertion. Status 403 with `approval_required` supplies
   the single-use challenge, configured relying-party id, and user-verification policy. No action
   has run yet.
3. The browser asks for an enrolled passkey through WebAuthn. The client sends the assertion in
   `x-terret-step-up` on one retry with the same URL and body.
4. The client requests `application/json`. An approved action returns status 200 with a `location`
   field, and the client navigates to that same-origin watch destination. Signed clients that
   omit JSON negotiation keep the existing status 303 response.

The client disables redirect following on fetches, accepts only same-origin watch actions, and
checks the destination before navigation. Duplicate submissions are blocked while approval is pending.
Changing a field during approval leaves that edit for a later submission. Failures keep the fields
and show a safe message, including cancellation, unavailable WebAuthn, and an unenrolled passkey.
A refusal ends that attempt. The client performs no unsigned fallback or automatic approval loop.
Closing the page releases its listeners and cancels pending requests and ceremonies. An approved
POST may already have executed when its response is lost. Check the session before submitting
again; the client never resends an uncertain mutation. Returning to a document held in the browser's
back-forward cache reloads it so approval and the live feed get fresh scoped workers.

### Enroll a passkey

When native login starts with an empty credential file, Terret prints a one-time enrollment code.
Open `/watch/login`, enter the code, and choose **Enroll passkey** within ten minutes. The code
unlocks first-key enrollment only. After enrollment, sign in with the new passkey. A GitHub or
Cloudflare Access owner can sign in and enroll the first key directly from `/watch`.

Your browser asks your device, password manager, or hardware key to create an ES256 discoverable
passkey. For each additional key, approve enrollment with an existing passkey when prompted.
Use a different authenticator if your current one already holds the passkey.

The client sends two URL-encoded requests with `csrf`. `POST /watch/passkeys/begin` issues the
registration challenge and creation options. `POST /watch/passkeys/complete` submits the challenge,
credential ID, client data, and attestation. Once a credential is enrolled, completion requires a
fresh `x-terret-step-up` assertion bound to those exact fields. A cancelled approval can leave
a credential on the device that Terret never enrolled. The page reports success only after the
server confirms it.

Configure `terret.passkey.rpId`, `terret.passkey.origins`, and `terret.passkey.userVerification`
for the watch origin. The default empty origin set disables enrollment and denies assertions.
`terret.passkey.file` persists enrolled public keys; omitting it keeps the keys only until the
process exits. Reading and the live feed remain available without passkeys. See
[Config](config.html) and [Security](security.html) for the policy and storage contract.

| Path | What it does |
| --- | --- |
| `POST /watch/open` | Open a session. Fields are `workspace`, `model`, `allow`, and `mcp`. `workspace` lists the configured root and each directory inside it. `model` is a harness model key. A saved alias is refused as an alias, and a key the harness does not have is refused. An empty model field keeps the harness default. There is no worktree field. A path that leaves a configured root is refused. |
| `POST /watch/{id}/run` | `prompt`, and `mode` `send` or `stop`. The buttons are Send and Stop and send. `send` starts the prompt, or queues it while a turn is running. `stop` cancels the running turn and starts this prompt ahead of the queue. |
| `POST /watch/{id}/cancel` | Stop the turn. |
| `POST /watch/{id}/delete` | Remove a settled or ended session from the list. A running turn is refused. The session is closed when it was still open, and its saved row is dropped. |
| `POST /watch/{id}/resume` | Resume. It does not send a prompt. |
| `POST /watch/{id}/queue/{item}` | Replace that queued prompt. |
| `POST /watch/{id}/queue/{item}/drop` | Drop that queued prompt. |

An empty prompt is status 400, body `empty prompt`. A prompt over 16384 characters is status
400, body `bad prompt`. A busy session is status 409. An unknown session, an unknown queue
item's session, and a missing token are the same generic denial, and the steer action is not
called. A queued prompt is edited or dropped only when that item is still queued.

## Requests that change state

Steering checks each request in this order. Enrollment uses the same ingress and CSRF checks,
then requires step-up at completion when the store already has a passkey.

1. `Sec-Fetch-Site: cross-site`, or an `Origin` whose host is not the request `Host`, is status
   403, body `access denied`. This check also covers `/mcp`. A client that sends neither header
   still reaches the later checks.
2. A watch POST must send `Sec-Fetch-Site` of `same-origin` or `same-site`, and an `Origin`
   whose host equals `Host`. Without that pair the response is 403.
3. The body must be `application/x-www-form-urlencoded`. Another type is status 415. A body
   that is not a form is a bad query.
4. A configured provider must authenticate the owner.
5. A fresh passkey assertion in `x-terret-step-up` must approve this exact request. Missing,
   malformed, expired, replayed, or unenrolled assertions return 403 before steering.
6. The `csrf` field, or the `X-CSRF-Token` header, must be the token this process minted for
   that viewer. One token is kept per viewer, so a second tab reuses it. The compare does not
   stop at the first differing byte. A missing or wrong token is the generic denial.

The page sets `Content-Security-Policy` (`default-src 'self'`, `script-src 'self'`,
`style-src 'self'` plus the document nonce, `base-uri 'self'`, `form-action 'self'`,
`frame-ancestors 'none'`), `X-Content-Type-Options: nosniff`, `X-Frame-Options: DENY`,
`Referrer-Policy: strict-origin`, and `Cache-Control: no-store`. The tunnel listener also sets
`Strict-Transport-Security`. `Referrer-Policy` is `strict-origin` so a same-origin form POST
still sends `Origin`.
""",
    section("Session card")(
      md"""
`open` is the launch tool for the session MCP App. `tools/list` puts
`_meta.ui.resourceUri` of `ui://terret/session` on `open`, which is visible to the model, and on
`cancel`, which is visible only to the app. `resources/read` of that uri returns one
static document, `text/html;profile=mcp-app`. Heddle also publishes the document's script hash on
the resource. The card asks for no network origins and no browser permissions, and for an opaque
origin, a fresh one per mount.

The document is the same bytes for every session. Its script is the linked Scala.js view, rendered
with ascent's DOM and inlined so the resource carries that script's hash. That link is build
output and is not stored in the repository. It does not contain an
access key, an Access JWT, a workspace path, or a session id. The host paints the first view from
the `open` tool result (`ui/notifications/tool-result`). The card calls `cancel`.
Cancel does not ask for a passkey. The [Security](security.html) page covers passkey assertions and resource authorization.

A host that advertises `experimental.serverResources.subscribe` relays `resources/subscribe`
for `terret://session-states`. It must have a session-capable MCP connection and forward
`notifications/resources/updated`. The card reads once after subscribing, then after matching
notifications. A host that does not advertise the capability still proxies `resources/read`.
The card reads that resource once, then again each second and after any
`notifications/resources/updated` the host forwards. Either path updates the launch session's
phase, its workspace, and, while it is running, the latest activity line. A refused subscription
or a refused read keeps the initial result and shows `not live`.

The view attempts to unsubscribe on teardown. Heddle releases membership on disconnect, and a
reconnected host must subscribe again. A host that shares one MCP session across mounted views
must keep their subscriptions independently scoped or reference-count the shared resource.

The view posts only to its parent, with target origin `*`. It assumes an opaque origin (`null`)
and accepts messages only from that parent, by window identity. It does not learn the host's
origin, and it does not embed one. The host's CSP is the policy the card asks for: no network
origins, no browser permissions, and a script pinned by the published hash.
"""
    ),
    section("Models")(
      md"""
`GET /watch?view=models` is the alias editor. `GET /watch` is the session list and does not include that form.
`POST /watch/models` saves one alias. The profile, model, region, and host controls are combos: focusing the field opens the list, typing filters the suggestions, and a value that is not suggested is posted when the same parser accepts it. The watch editor leaves the worker unset, so the harness keeps its default.
xAI lists `GET https://api.x.ai/v1/models` with a key already stored for an xAI alias. Bedrock paints the profile and region from `~/.aws/config` before any AWS call. The model list then fills from the role allowlist intersected with the inference-profile catalog. A policy that allows every model is checked with `get-foundation-model-availability` after that list is on the page. A model the role is not authorized to invoke, or that the account cannot use in the region, is left out. If that check cannot be read, the page says so and keeps the regional catalog. `POST /watch/models/login` is Sign in or Refresh session. `openai.*` saves the mantle OpenAI base. `us.xai.*` and `us.amazon.*` save the runtime OpenAI base. An Anthropic Messages id is listed and is not saved. Any other OpenAI-compatible host is named in `host`, then listed at `GET <base>/models`. A loopback host is `http`. Any other host is `https`. A 401 uses a secret or env already stored for that base. The alias name is the model id when that id is one segment.
`POST /watch/models/delete` deletes one alias and leaves the credential it named. The login post is the same class of form. All three are
form posts. They use the same CSRF token as the other watch forms, and they do not ask for a
passkey. The page lists `sol`, `drive/sol`, and `drive/run/sol` for an alias named `sol`. It
shows whether a secret is saved. It does not echo the secret.

The editor and `ui://terret/models` write the same `models.json`. The form names a provider
that already exists. It does not record the token command. `register_alias` does, and only when
the registration is `Define`. `Existing` names a provider that is already stored and does not
change its command. The call stores no secret. See [Models](models.html).
"""
    ),
  )
