package terret.docs

import specular.*
import terret.permission.{Ceiling, Permission, PermissionPolicy}
import zio.test.*

/** The session cap. Closed is read-only. Inherit is the whole set. */
object CeilingPage extends DocSpec:
  def doc = page("Ceiling")(
    md"""
A **ceiling** is the most a session is allowed to do, no matter what the host asks for. Terret
intersects the request with that cap and records what it dropped.

```mermaid
flowchart LR
  request[Host asks for read and commands] --> cap[Ceiling is read only]
  cap --> kept[Session may read]
  cap --> dropped[Commands are dropped]
```

Nothing set is `Closed`. That cap is `ReadWorkspace` only. `Clamp` uses the ceiling it was given.
`Inherit` uses every permission: `ReadWorkspace`,
`WriteWorkspace`, `RunCommands`, `Network`, `SpawnSubagents`, `GitHubRead`, and `GitHubWrite`. An ordinary workspace outside
`terret.root` is rejected. With no project root, an ordinary workspace is its own root. A managed
worktree sits under the separate `terret.worktreeRoot` and still requires `terret.root` for
admission. The checkout root is not an extra read or write grant.

On Grok, `Ask` under `Closed` or `Clamp` is ACP stdio. The ceiling removes every tool it does not
grant, and terret answers `session/request_permission`. A file tool is allowed only when its path,
after `~` and `..` and symlink resolution, sits inside a granted root. With no extra config the only
root is the session workspace, plus a directory the harness created for that session when it
created one. `readRoots` adds read roots and `writeRoots` adds write roots. Both
default to empty. A write root is included in the read roots. A read root does not grant a write,
and `ReadWorkspace` never grants a write. The
check runs when the call arrives, against the real path. A path that is already outside every root
is refused without resolving it. A refusal names the missing grant, or `terret.readRoots` /
`terret.writeRoots`, and it is recorded as an activity message. When server policy removed the
grant, the refusal says it was clamped by server policy, and the turn continues.
A ceiling without `RunCommands` removes the shell, including both names Grok uses for it. When the
shell is granted, its cwd is the workspace. The scan refuses a write the command line shows unless
`WriteWorkspace` covers that path. A command terret starts is confined: it may write in the workspace,
`writeRoots`, and a directory that session's harness created, only when `WriteWorkspace` is granted,
it may read the workspace, `readRoots`, every write root, and that directory, and network follows
`Network`. On macOS, the shell's Seatbelt profile denies
reads and writes to [protected personal directories](security.html#protected-personal-directories)
by default. The workspace and explicitly configured roots can restore access to the paths they
cover, subject to the session's grants and macOS authorization.

The SDKMAN JDK is readable when `current` resolves to a directory strictly inside
`~/.sdkman/candidates/java/`. The link is only a literal, so lookup can lstat and
readlink it, and a symlink at `.sdkman` is not granted. A symlink inside that directory that
points outside it is denied. SDKMAN sbt is the same kind of grant: `candidates/sbt/current` and the
directory it resolves to, when that directory is real and strictly inside `candidates/sbt`, or
strictly inside `~/sdks`. `~/sdks` has to be a real directory, not a symlink, and `~/sdks` itself is
not granted. Nothing else under `~/sdks` is granted. The shell may read and execute
`~/.config/early-effect-githooks` when that directory is real and strictly inside the home directory.
That directory is never writable. `~/.config` is not granted, a sibling under it stays closed, and a
symlink at that path is not granted. The shell may read
`.histos`, `.cache/histos`, `.cache/coursier`, `Library/Caches/Coursier`, `.cache/sbt`, `.ivy2`,
and `.m2` when each is a real directory strictly inside the home directory. It may write them only
when `WriteWorkspace` is granted. A missing directory is skipped. A symlink to somewhere else is
not granted, and `Library` and `.cache` themselves are not granted. `~/.m2/settings.xml`,
`~/.m2/settings-security.xml`, and `~/.ivy2/.credentials` stay unreadable and unwritable. The rest of
a granted cache is readable, so a command with `Network` can still send other files in it. A command
with the cache write can change a cache that a later unsandboxed build trusts, and it can delete a
granted cache directory. Each session gets its own temp directory, created in one step at mode 0700,
and may read and write only that directory, even without `WriteWorkspace`. A symlink at that path is
not followed. `TMPDIR`, `TMP`, and `TEMP` are that directory. `JDK_JAVA_OPTIONS` appends
`-Djava.io.tmpdir` for it after any options already set. `JAVA_TOOL_OPTIONS` is removed. A
`-Djava.io.tmpdir` on the java command line is later and is accepted, because that other path is not
granted. The directory is removed when the harness scope closes. The agent process gets a different
directory, removed when that process is destroyed. `/tmp`, `/private/tmp`, and `/var/folders` are not
granted. A linked worktree keeps its
checkout in the workspace and its git data elsewhere. When the worktree admin directory and the
common git directory both resolve, symlinks included, strictly inside the project root, the profile
grants those paths and no other common-dir path. The project root is `terret.root` when it is set.
When it is unset, it is the nearest ancestor of the workspace that strictly contains both
directories, and `/` is never that ancestor. The admin directory is readable and writable. Under
the common directory, `objects`, `refs`, `logs`, `packed-refs`, and `packed-refs.lock` are readable and writable, and
the writes are present only when `WriteWorkspace` is granted. `config` and `hooks` are read-only.
`hooks` is never writable. The common `HEAD` is read-only, so the session cannot move the main
checkout. A `gitdir:` pointer or a symlink that leaves the project root adds no path. A normal
repository adds none, because its `.git` is already inside the workspace grant. The gh tools use
the same resolution: `GIT_DIR` is the admin directory, `GIT_COMMON_DIR` is the common directory,
and `GIT_WORK_TREE` is the workspace. A pointer that leaves the project root is refused.
`Network` is on only when the
ceiling grants it, which a command
needs when a cache is empty and it has to fetch. A host that cannot apply that profile refuses
the command. Grok's own process is not sandboxed.
`SpawnSubagents` is separate from `RunCommands`. Without it, `spawn_subagent` stays on
`--disallowed-tools` and a permission request for it is refused. With it, the request is
allowed only when it stays inside the parent session: the same workspace, the same read,
write, and exec roots, the same network grant, and the same temp directory. A worktree, another
cwd, an extra root, an unlisted host, or another temp directory is refused. Cancelling or
closing the session cancels those helpers. A helper start, a helper update, and a helper
cancel are milestones on that session.

`Network` covers `web_fetch` and `web_search`. A ceiling without `Network` removes both and
passes `--disable-web-search`. A `use_tool` request whose `tool_name` is one of those, or
another network tool, is `Network` too. A running command reports only new output.
""",
    exampleValue(PermissionPolicy.Closed.ceiling).assert { cap =>
      assertTrue(cap.allow == Set(Permission.ReadWorkspace))
    },
    exampleValue(PermissionPolicy.Inherit.ceiling).assert { cap =>
      assertTrue(cap == Ceiling.all)
    },
    exampleValue(Ceiling.all.clamp(Ceiling.closed)).assert { (kept, dropped) =>
      assertTrue(
        kept.allow == Set(Permission.ReadWorkspace),
        dropped == Set(
          Permission.WriteWorkspace,
          Permission.RunCommands,
          Permission.Network,
          Permission.SpawnSubagents,
          Permission.GitHubRead,
          Permission.GitHubWrite,
        ),
      )
    },
  )
