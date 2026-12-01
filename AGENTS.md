# Terret

Do not run `terret restart`, `terret-off`, `terret-on`, `scripts/terret-restart` (except `--self-check`), or `launchctl bootout` / `kickstart` / `kill` against the live launchd jobs (`rocks.earlyeffect.terret` and `rocks.earlyeffect.terret-tunnel`). This session is served by that process. Restart is tested through stubs and `scripts/terret-restart --self-check`.

Run only the tests a change touches.

`./histos test <project> --only <suite>` selects suites by name. `--tag <name>` keeps a test that carries that exact tag. `--test <term>` keeps a test whose label contains the term. `--quick` skips a suite whose stamp still matches, and it is not a full proof.

Do not run `LiveGrokSpec` or `LiveRefusalSpec` as a whole, including before a push. A live case that must run alone carries a tag. The MCP opt-in smoke is `mcp-optin`. Those suites run at most 2 cases at a time. Each case owns its wire log and its probe files. `--only` and `--tag` still select.

`LiveGate` skips live cases when `CI` or `GITHUB_ACTIONS` reaches the test process. For a local full run use `./histos test --ignore-tag live-grok`: an existing Histos daemon can omit the caller’s `CI` environment.

`export` takes optional `after`, `milestones`, and `latest`. `after` is exclusive. `milestones` keeps the events the milestone classifier accepts. `latest` keeps the newest N of that selection. The response `cursor` is the tail of the whole log, and `state` is the session state.

Tee the log under `target/`. Do not pipe it away.

```text
set -o pipefail
./histos test grok --only terret.grok.PermissionChoiceSpec 2>&1 | tee target/permission-choice.log
./histos test grok --tag mcp-optin 2>&1 | tee target/mcp-optin.log
```
