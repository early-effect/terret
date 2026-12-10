# Terret

Serve with `./histos run app`. That process prints the watch URL. The launchd jobs `rocks.earlyeffect.terret` and `rocks.earlyeffect.terret-tunnel` are retired: do not bootstrap them, and do not run `terret restart`, `terret-off`, `terret-on`, or `scripts/terret-restart` (except `--self-check`). Restart is tested through stubs and `scripts/terret-restart --self-check`.

Run only the tests a change touches.

`./histos test <project> --only <suite>` selects suites by name. `--tag <name>` keeps a test that carries that exact tag. `--test <term>` keeps a test whose label contains the term. `--quick` skips a suite whose stamp still matches, and it is not a full proof.

`./histos test` is unit tests of terret's own logic. It does not launch Grok, dsh, or the embedding model.

`export` takes optional `after`, `milestones`, and `latest`. `after` is exclusive. `milestones` keeps the events the milestone classifier accepts. `latest` keeps the newest N of that selection. The response `cursor` is the tail of the whole log, and `state` is the session state.

Tee the log under `target/`. Do not pipe it away.

```text
set -o pipefail
./histos test grok --only terret.grok.PermissionChoiceSpec 2>&1 | tee target/permission-choice.log
```
