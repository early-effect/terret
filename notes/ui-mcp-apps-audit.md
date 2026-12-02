# UI MCP Apps security and test audit

| Category | Hit | Owning change | Closed |
| --- | --- | --- | --- |
| Authorization | HTTP job routes executed outside MCP step-up | HTTP security | [x] |
| Authorization | Watch POSTs mutated directly after Access and CSRF | HTTP security | [x] |
| Integrity | HTTP assertions bind canonical arguments and reject replay, expiry, substitution, malformed metadata, and unenrolled credentials | HTTP security | [x] |
| Read availability | Read-only POST jobs and GET routes retain their behavior | HTTP security | [x] |
| Test environment | Node provided no DOM for ClientSpec and SessionViewSpec | DOM tests | [x] |
| Resource safety | DOM windows and installed globals need cleanup; listeners need per-test scopes; browser sources stay free of Node dependencies | DOM tests | [x] |
| Test fixture | A two-row watch patch omitted the second elements field | DOM tests | [x] |
| Documentation | Security, jobs, watch, and contributor instructions need the HTTP contracts | HTTP documentation | [x] |
| Formatting | The repository-wide check reported 58 unformatted files | Format-only commit | [x] |
| Browser authorization | Watch forms need WebAuthn step-up before their approved retry | Watch client | [x] |
| Browser integrity | Freeze URL, query, successful controls, submitter, and encoded body; constrain requests and navigation to same-origin watch paths | Watch client | [x] |
| Browser interoperability | Sign UTF-8 challenge bytes and convert browser ES256 DER signatures to raw64 | Watch client | [x] |
| Browser denial | Unsupported WebAuthn, missing credentials, cancellation, malformed policy, and rejected assertions preserve inputs and show fixed messages | Watch client | [x] |
| Browser lifecycle | Single-flight submissions, aborts, late callbacks, failed installation cleanup, and cached-page restoration need scoped ownership | Watch client | [x] |
| Server metadata | Supply the configured relying party and verification policy without store paths, credentials, origins lists, or secrets | Watch client | [x] |
| HTTP responses | Explicit JSON negotiation avoids fetch redirects; challenge and mutation responses require no-store | Watch client | [x] |
| Test failures | WatchHttpSpec flattened typed workspace errors and defected on its key fixture | Watch client | [x] |
| Asset assembly | The served resource must match the final ignored linker product | Watch client | [x] |
| Documentation | Explain browser approval, clean denial, enrollment limits, asset assembly, verification commands, and the pinned runner limitation | Watch documentation | [x] |
| Totality | Existing StepUpSupport and StepUpSpec use String errors, and StepUpSupport.registered defects on fixture failures | Existing test fixture, follow-up outside this change | [ ] |
| Test contracts | SessionViewSpec preserves typed errors through its DOM fixture | Live cards | [x] |
| Legacy browser fixture | The opt-in WatchBrowserSpec embedded handwritten JavaScript and exercised routes outside the passkey gate. Scala.js DOM, signed route, and linked asset tests cover the supported flow. The old screenshot driver is retired. | Scala-only UI | [x] |
| Resource admission | Deny private state reads, subscriptions, and unsubscriptions without a verified Terret owner | Live cards | [x] |
| Lifecycle | Bind updates to that owner and clear membership on HTTP listener disconnect and stdio termination | Live cards | [x] |
| Update ordering | Buffers invalidations during the initial read and refreshes only on matching notifications | Live cards | [x] |
| Passkey config | Invalid credential file paths must fail in the configuration error channel | Main integration | [x] |
| Authorization | Main added `remove_worktree`, which must keep both its existing owner gate and the branch's passkey gate | Main integration | [x] |
| Host lifetime | An MCP Apps host sharing one server session across mounts must manage subscription references. Per-mount reference counting belongs to the relay. | Host integration | [ ] |
| Dependency verifier | Pinned Heddle ignores crossOrigin/topOrigin in client data; watch framing remains denied | Dependency follow-up outside this change | [ ] |
| Test runner | Previous Histos pin omitted inherited CI from suite environments, so a CI=true full run could launch live Grok cases | Histos snapshot pin, verified CI forwarding and full suite | [x] |
| Build bootstrap | Specular's published API binding differs from this snapshot; local loading uses its rebuild recipe, and cold recipe compilation remains unverified | Histos/plugin follow-up outside this pin | [ ] |

## Security and architecture

HTTP jobs derive their gate from endpoint read-only hints, so a new operation requires step-up by default. HTTP, MCP, and watch actions share Heddle's StepUp guard, ChallengeStore, and WebAuthnVerifier. Process derives the advertised watch policy and the verifier policy through the same configuration projection. Metadata grants no authority. Access and cross-site checks precede approval; CSRF and steering remain behind it.

Watch approval binds method, rendered path, rendered query, and UTF-8 body, including CSRF. A browser captures those values synchronously with the actual submitter and successful controls. The approved retry reuses that immutable request. Unsupported method, encoding, and target overrides are denied before native navigation. There is one ceremony and at most two POSTs per attempt. Refusal ends the attempt; uncertain approved outcomes are never automatically resent.

Fetch uses same-origin mode and credentials, no-store, and redirect:error. Explicit JSON negotiation returns the existing watch destination as data; the client validates it before navigation. Signed clients omitting JSON negotiation retain 303. All challenge refusals and watch mutation responses use no-store. Duplicate approval and watch security headers are refused.

Browser promises cross a small private native boundary and become typed ApprovalError effects. Scoped workers own fetch and WebAuthn abort controllers. Open-page guards suppress late work. Failed installation unwinds listeners already registered. A persisted pageshow reloads a cached document whose workers have closed. The root restoration listener remains scoped. The Node link entry explicitly exits when document is absent.

The browser has no enrollment or enumeration flow. It requests a discoverable credential for the configured RP. An unavailable credential or an empty server store keeps the mutation denied. The page shows fixed text, preserves inputs, and stores no assertion. Physical-authenticator behavior and browser-specific WebAuthn UX remain unverified.

## Evidence

- The original form-interception regression exited 1 before implementation and now passes.
- The failed-installation regression exited 1 with partial cleanup removed and passed after cleanup was restored.
- DOM tests exercise each mutation, submitter semantics, Unicode and repeated controls, fixed URL/body, native request options, UTF-8 challenge bytes, assertion fields, DER rejection, denial, duplicate suppression, aborts, late promises, restoration, and partial installation.
- The shared production signature parser runs on JVM and Scala.js. The JVM property signs generated payloads with JCA DER signatures and verifies the converted raw64 with the P1363 verifier.
- Real Heddle guard tests cover method/path/query/body/CSRF substitution, replay, expiry, unenrolled credentials, and concurrent single-use execution.
- Actual watch-route tests retain CSRF, ingress screening, and security headers after approval.
- The final browser main linked and exited 0 under Node. Its product was assembled into the ignored watch resource. WatchScriptSpec verified the served resource matches that asset, and WatchSpec verified the route.
- Targeted mcp, app, docs, card, watch JVM, and watch Scala.js checks exited 0 in the foreground with CI=true. Logs remain under target/.

## Watch client acceptance before the runner fix

Architecture/security source review confirmed the frozen implementation with no remaining source blockers. All final commands ran in the foreground and propagated pipeline exit codes.

| Check | Exit |
| --- | ---: |
| `./histos fmt --check` | 0 |
| `CI=true ./histos compile --tests` | 0 |
| `CI=true ./histos run dev.earlyeffect.specular/site` | 0 |
| `CI=true ./histos test` | 1 |
| `CI=true ./histos test card watch` | 0 |

| Module | Final test result |
| --- | --- |
| terret | Passed |
| grok | Failed in live Grok/refusal cases, protocol rejection -32603 |
| dsh | Passed |
| github | Passed |
| find | Passed |
| mcp | Passed |
| app | Passed |
| docs | Passed, including rendered-site assertions |
| card Scala.js | Passed |
| watch JVM and Scala.js | Passed |

The full run launched live cases despite CI=true on the parent command. A minimal compiled probe of the pinned runner's `TestCompile.suiteEnv(repo, Map.empty)` observed parent CI=true and no child CI. The same probe failed against an archived main at `39de7eb1323ec400e29e4a52031ae6b39687902f`. At that point, main and this branch had byte-identical build.properties (Histos 0.7.2) and LiveGate.scala. That acceptance pass left the runner dependency unchanged. The main comparison reproduces the environment-forwarding defect; main's live suites were deliberately not rerun.

The live-case failures do not provide a reliable feature acceptance result. All watch, crypto, route, resource, documentation, and explicit UI checks passed. Logs are `target/watch-passkey-final-*.log`, `target/watch-linked-resource.log`, `target/watch-ci-forwarding-probe.log`, and `target/watch-main-ci-forwarding-probe.log`. Session-local probe sources/classes and the archived baseline were removed.

## Histos snapshot acceptance before the solve-mode merge

The former Histos snapshot copied `CI` and `GITHUB_ACTIONS` into test suite environments. These results describe that earlier pin.

`CI=true ./histos test` completed in the foreground with exit 0: eight modules passed, zero failed, and zero test results were cached. The log records `SKIP live grok: CI`, with the cases in `LiveGrokSpec` and `LiveRefusalSpec` ignored. The existing nested macOS sandbox checks also skipped because `sandbox_apply` is unavailable in this session. No sandbox permissions were changed.

| Module | Passed | Failed | Ignored |
| --- | ---: | ---: | ---: |
| terret | 84 | 0 | 0 |
| grok | 202 | 0 | 21 |
| dsh | 19 | 0 | 1 |
| github | 55 | 0 | 0 |
| find | 23 | 0 | 1 |
| mcp | 65 | 0 | 0 |
| app | 87 | 0 | 0 |
| docs | 82 | 0 | 0 |

The explicit `CI=true ./histos test card watch` verification run also exited 0: `card` passed 3 Scala.js tests, and `watch` passed 35 Scala.js tests and 1 JVM test, with no failures or ignored tests. After correcting the runner documentation, `CI=true ./histos test docs` passed all 82 tests again. `CI=true ./histos fmt --check` exited 0.

Logs are `target/histos-0.8.0-ci-full-suite.log`, `target/histos-0.8.0-ui-test.log`, `target/histos-0.8.0-docs-test.log`, and `target/histos-0.8.0-fmt-check.log`. No remaining test failure required a main comparison.

## Live cards and Histos 0.7.3

- The HTTP resource gate checks the configured MCP key. Dedicated stdio binds its own trusted owner. Authorization and notification audience stay linked through the identity used to build the MCP surface.
- `Terret.sessionChanges` starts from current state. A process-scoped publisher sends invalidations when the projected phases change. Reads obtain current state directly. HTTP and stdio tests use ordered notifications to prove membership clears on disconnect.
- The Scala.js card subscribes only when its host offers the capability. It buffers invalidations during the first read and attempts unsubscribe when the view closes. Its shared decoder receives only session IDs and phases. The owner is server-wide; cross-mount reference counting remains a host concern.
- The first default test run on the existing daemon omitted the caller's CI flag and reached live Grok tests. `--ignore-tag live-grok` explicitly excludes those cases. The macOS TLS read test compares the direct and alias contents instead of assuming a header in the system file.
- `./histos fmt --check`, `./histos compile`, `./histos test --ignore-tag live-grok` (707 passed), `./histos test card watch` (39 passed), and the Specular site build exited 0. The default lane included 85 docs tests. Both Scala.js bundles linked, were assembled locally, and are ignored by Git. The hardware passkey ceremony is a separate manual check.
