# Watch approval audit

| Category | Hit | Owning unit | Closed |
| --- | --- | --- | --- |
| Authorization | Native mutation submission had no browser approval flow | Watch client | [x] |
| Integrity | URL, query, successful controls and actual submitter must be frozen before approval | Watch client | [x] |
| Interoperability | UUID challenges are UTF-8, browser ES256 signatures are DER, verifier signatures are raw scalars | Watch client | [x] |
| Navigation | Existing picker accepted traversal and prefix lookalikes; selected links reached assign without validation | Watch client | [x] |
| Denial | Unsupported browsers, absent discoverable credentials, cancellation, malformed input, expiry and server refusal must preserve inputs | Watch client | [x] |
| Resource safety | Listeners, both POSTs and WebAuthn require scoped ownership and cancellation; failed installation must unwind partial registration | Watch client | [x] |
| Page lifetime | A back-forward-cache restore resumes a closed document and must reload before another approval | Watch client | [x] |
| Policy decoding | Missing, unknown, and non-string verification metadata must deny the ceremony | Watch client | [x] |
| Form semantics | Unsupported submitter methods, encodings, and browsing targets must be intercepted before native navigation | Watch client | [x] |
| Concurrency | Duplicate submissions must not begin another ceremony or request sequence | Watch client | [x] |
| Totality | New production and test code contains no partial collection access, casts, explicit throws, returns, unsafe runtimes or Futures | Watch client | [x] |
| Boundary types | Nullable WebAuthn results, native SubmitEvent.submitter and Promise rejection values remain confined to browser FFI; application failures use ApprovalError | Watch client | [x] |
| Local mutation | Mutable inbox, lifecycle and test callback state stays inside factory or browser callback functions | Watch client | [x] |
| Test environment | Native form constructors must be installed and restored with the Node DOM window | Watch client | [x] |

`Client.install` constructs listeners and the approval inbox in a typed effect and unwinds partial installation on failure. Scoped `Client.start` supervises the worker until close or page unload. The application keeps a scoped restoration listener so a cached document reloads with fresh workers. Production Promise creation and rejection are mapped at the browser boundary. Test-only `ZIO.fromPromiseJS` calls map their throwable channel immediately into the same typed boundary error.

The DOM suites prove browser serialization, native ceremony options, wire fields, denials, duplicate suppression, and cancellation using deterministic deferred promises. The shared production `WebAuthnSignature` parser also runs on the JVM: generated payloads signed by JCA in DER format verify as P1363 after conversion. HTTP tests use the real Heddle verifier and single-use guard. Physical-authenticator behavior and browser-specific WebAuthn UX remain outside that automated proof.

## Enrollment audit

| Category | Hit | Owning unit | Closed |
| --- | --- | --- | --- |
| Authorization | Bootstrap and registration must keep the Access, origin, and CSRF guards; completion after bootstrap must bind a fresh assertion to the exact form | Enrollment routes | [x] |
| Concurrency | Concurrent first-key completions must share the same empty-store check and registration critical section | Enrollment service | [x] |
| Data integrity | Registration challenges must be spent once; the verifier must check the ceremony, origin, RP hash, flags, credential ID, and ES256 P-256 public point | Enrollment verifier | [x] |
| Persistence | The pinned Heddle store has no credential enumeration API; derive the initial IDs from the same decoded file used to open the store | Enrollment store adapter | [x] |
| Browser lifecycle | Enrollment shares the scoped watch worker, freezes the completion body, and aborts outstanding requests and ceremonies on page close | Enrollment control | [x] |
| Dependency boundary | The pinned Heddle snapshot's codec and store-open helpers are package-private; the app keeps the bridge in that package until Heddle exposes a public snapshot API | Heddle API follow-up | [ ] |
