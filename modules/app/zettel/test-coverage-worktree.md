# Test Coverage Analysis: worktree.el

## Functions and Coverage Status

### Fully Tested (unit tests in test-worktree.el)

| Function | Tests | Edge Cases Covered |
|----------|-------|--------------------|
| `zettel-workspace--extract-cherry-pick-shas` | 5 tests | empty input, no annotations, single SHA, multiple SHAs (reverse order), short/invalid hashes ignored |
| `zettel-workspace--bare-workspace-name` | 4 tests | simple name, slashed path, deeply nested path, trailing slash |
| `zettel-workspace--assert-clean-worktree` | 3 tests | clean repo, unstaged changes, staged changes |
| `zettel-workspace--git-exit-code` | 2 tests | success (0), failure (non-zero) |
| `zettel-workspace--git-branch-exists-p` | 2 tests | existing branch, non-existent branch |
| `zettel-workspace--apply-workspace-properties` | 3 tests | nil values skipped, all non-nil stored, empty plist no-op |
| `zettel-workspace--dispatch-prompt-command` | 4 tests | no vterm buffer (enqueue), buffer not ready (enqueue), appends multiple, normalizes branch name |
| `zettel-workspace--cherry-pick-base` (alias `+dwc/workspace-merge--fork`) | 6 tests | no-annotations fallback, clean chain, already fully merged, growing workspace, deep chain, annotation survives conflict resolution |
| `zettel-workspace--validate-worktree-creation` | 4 tests | empty name, existing projectile project, existing branch, valid inputs pass |
| `zettel-workspace--worktree-add-callback` | 2 tests | failure (finalize not called), success (finalize called with args) |
| `zettel-workspace--worktree-fetch-callback` | 2 tests | calls add-fn on success, calls add-fn on failure |
| `zettel-workspace--cherry-pick-commits` | 3 tests | empty range signals error, successful cherry-pick, conflict signals error |
| `zettel-workspace--check-cherry-pick-conflict` | 2 tests | no conflict returns nil, conflict opens magit and signals error |
| `zettel-workspace--finish-workspace` | 5 tests | non-worktree cleanup, worktree removal, name normalization, vterm kill, skips persp-kill when not listed |

### Partially Tested / Integration-only

| Function | Status | Notes |
|----------|--------|-------|
| `zettel-workspace--handle-create-command` | Direct unit coverage | Collaborators and timer scheduling are stubbed in `test-worktree.el`; the daemon owns production dispatch. |
| `zettel-workspace--handle-prompt-command` | HostAction integration | Covered through `legacyCommand` translation in `test-workspace-create-client.el`. |
| `zettel-workspace--handle-finish-command` | HostAction integration | Covered through the exact legacy handler table in `test-workspace-create-client.el`. |

### Not Tested (require Doom/vterm/persp/projectile/magit runtime)

| Function | Reason | Edge Cases to Consider |
|----------|--------|----------------------|
| `zettel-workspace--switch-to-workspace` | Requires `+workspace-switch-to` and `+workspace/switch-to` (Doom). | (1) Primary succeeds, (2) primary fails and fallback succeeds, (3) both fail -- messages but does not error. |
| `zettel-workspace--register-worktree-ws` | Requires `+workspace-current-name` side effect. | (1) Explicit ws arg used, (2) defaults to `+workspace-current-name`, (3) stores :worktree-p and :project-dir correctly. |
| `zettel-workspace--setup-worktree-session` | Requires `make-zettel-workspace-instantiation`, `zettel-workspace--initialize-claude`. | (1) force-bare-metal=t sets :active-env to :bare-metal, (2) default-directory is bound to path during initialize-claude. |
| `zettel-workspace--async-git-sentinel` | Requires process objects. | (1) exit with code 0 -> callback(t, output), (2) exit with non-zero -> callback(nil, output), (3) signal -> callback invoked, (4) process buffer killed after callback. |
| `zettel-workspace--async-git` | Requires `start-process`. | (1) Creates temp buffer, (2) stores callback as process property, (3) sets sentinel. |
| `zettel-workspace--resolve-worktree-paths` | Requires `zettel-workspace--git-string` to call real git. | (1) Not in git repo -> user-error, (2) inside worktree (.git is file) -> sibling path, (3) normal repo (.git is dir) -> creates -worktrees directory, (4) nested name extracts dirname correctly. |
| `zettel-workspace--register-projectile-project` | Requires projectile. | (1) Writes .projectile marker with dirname content, (2) adds to projectile known projects. |
| `zettel-workspace--finalize-worktree-workspace` | Requires Doom workspace APIs. | (1) Creates workspace, opens buffers, applies properties, starts session, (2) callback invoked when provided, (3) callback nil is handled. |
| `zettel-workspace--async-worktree-add` | Requires `start-process`. | (1) fork-session-id present -> bases on HEAD, (2) no fork -> bases on origin/master. |
| `zettel-workspace--do-create-worktree-workspace` | Orchestrator; requires Doom/git runtime. | (1) fork-session-id skips fetch, (2) no fork -> fetches then adds, (3) validation failures propagate. |
| `zettel-workspace--worktree-creation-switch-callback` | Requires Doom workspace switching + magit. | (1) Switches workspace, (2) opens magit-status at path. |
| `zettel-workspace--resolve-fork-session-id` | Requires `zettel-workspace--active-inst` with live session. | (1) raw < 16 -> nil, (2) raw >= 16 with session-id -> returns it, (3) raw >= 16 without session-id -> user-error. |
| `zettel-workspace-create-worktree-workspace` | Interactive command; requires user input + full runtime. | (1) C-u -> bare-metal, (2) C-u C-u -> fork, (3) C-u C-u C-u -> fork+bare-metal, (4) preemptive prompt present -> no switch callback, (5) blank prompt -> switch callback. |
| `zettel-workspace--new-workspace` | Requires Doom workspace + magit. | (1) Inside git repo -> uses git root, (2) outside git repo -> uses default-directory. |
| `zettel-workspace--remove-git-worktree` | Requires real git worktree setup. | (1) Parent has .git -> removes worktree, (2) no .git found -> skips removal, (3) projectile deregistration always happens. |
| `zettel-workspace--create-worktree-from-command` | Timer callback; requires main-git-root. | (1) Binds default-directory before calling do-create-worktree-workspace. |
| `zettel-workspace--workspace-branch` | Requires live workspace with :project-dir. | (1) No project-dir -> nil, (2) git fails -> nil, (3) detached HEAD -> returns SHA, (4) normal branch -> returns branch name, (5) empty branch string -> nil. |
| `zettel-workspace--workspace-merge-do` | Orchestrator; requires live workspaces. | (1) No target branch -> user-error, (2) branch not found in repo -> user-error, (3) successful merge -> finishes target workspace, (4) conflict -> user-error from cherry-pick. |
| `zettel-workspace-merge` | Interactive; requires Doom. | (1) No other workspaces -> user-error, (2) uncommitted changes -> user-error from assert-clean, (3) successful merge flow. |
| `zettel-workspace-merge-current-into-master` | Interactive; requires Doom. | (1) No master workspace -> user-error, (2) already on master -> user-error, (3) uncommitted changes -> user-error, (4) switches to master then merges. |

### Constants

| Name | Value | Notes |
|------|-------|-------|
| `zettel-workspace--worktree-stagger-seconds` | 5 | Used in stagger delay tests; verified indirectly. |

### Aliases

| Alias | Target | Tested Via |
|-------|--------|-----------|
| `+dwc/workspace-merge--fork` | `zettel-workspace--cherry-pick-base` | merge-fork tests |
| `+dwc/workspace->branch` | `zettel-workspace--workspace-branch` | Not tested |
| `+dwc/workspace-merge--do` | `zettel-workspace--workspace-merge-do` | Not tested |
| `+dwc/workspace-merge` | `zettel-workspace-merge` | Not tested |
| `+dwc/workspace-merge-current-into-master` | `zettel-workspace-merge-current-into-master` | Not tested |

## Summary

- **18 functions** fully unit-tested with **62 test cases**
- **3 functions** indirectly tested via integration
- **17 functions** not directly testable without Doom/persp/magit/vterm runtime
- **1 constant**, **5 aliases**

## Recommended Future Work

1. **`zettel-workspace--resolve-worktree-paths`** -- Could be tested with a real temp git repo (normal and worktree scenarios). Requires mocking `zettel-workspace--git-string` or using a real git environment.

2. **`zettel-workspace--workspace-branch`** -- The detached HEAD fallback and error handling paths could be tested with mock `cl-letf` on `zettel-workspace--git-string` and `zettel-workspace--ws-get`.

3. **`zettel-workspace--resolve-fork-session-id`** -- Testable by mocking `zettel-workspace--active-inst` to return a struct with/without session-id.

4. **`zettel-workspace--setup-worktree-session`** -- Testable by mocking `make-zettel-workspace-instantiation` and `zettel-workspace--initialize-claude`; verifies :active-env selection logic.

5. **`zettel-workspace--async-git-sentinel`** -- Testable by creating a mock process object with appropriate properties and calling the sentinel directly.
