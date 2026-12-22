# Test Coverage Analysis: keybindings.el

## Functions and Edge Cases

### Section 1: Internal Helpers

#### `zettel-workspace--cons-name-state (name)`
| Edge Case | Covered | Test |
|---|---|---|
| Workspace with active state | Yes | `zettel-test-cons-name-state-with-state` |
| Workspace with no state (returns nil) | Yes | `zettel-test-cons-name-state-no-state` |

#### `zettel-workspace--format-workspace-state (pair)`
| Edge Case | Covered | Test |
|---|---|---|
| Pair with non-nil state (keyword) | Yes | `zettel-test-format-workspace-state-with-value` |
| Pair with nil state (falls back to "nil") | Yes | `zettel-test-format-workspace-state-nil-state` |

#### `zettel-workspace--format-buffer-info (buf)`
| Edge Case | Covered | Test |
|---|---|---|
| Buffer with owning workspace and persp workspace set | Yes | `zettel-test-format-buffer-info-with-values` |
| Buffer with both values nil | Yes | `zettel-test-format-buffer-info-nil-values` |
| Buffer with owning set but persp nil | No | -- (partially covered by nil test) |

#### `zettel-workspace--kill-before-workspace-delete (&rest _)`
| Edge Case | Covered | Test |
|---|---|---|
| vterm is running -> calls zettel-workspace-kill | Yes | `zettel-test-kill-before-workspace-delete-when-running` |
| vterm is not running -> no-op | Yes | `zettel-test-kill-before-workspace-delete-when-not-running` |
| Called with extra arguments (advice compatibility) | Yes | `zettel-test-kill-before-workspace-delete-ignores-args` |

#### `zettel-workspace--read-workspace (prompt)`
| Edge Case | Covered | Test |
|---|---|---|
| Returns completing-read result | Yes | `zettel-test-read-workspace-returns-match` |
| Requires exact match (REQUIRE-MATCH = t) | Partial | -- (verified via stub, not interactively) |

#### `zettel-workspace--read-workspace-with-default (prompt)`
| Edge Case | Covered | Test |
|---|---|---|
| Passes current workspace name as default | Yes | `zettel-test-read-workspace-with-default` |

#### `zettel-workspace--write-output-json (filename content)`
| Edge Case | Covered | Test |
|---|---|---|
| Creates file with correct JSON content | Yes | `zettel-test-write-output-json-creates-file` |
| Creates output directory if it does not exist | Yes | `zettel-test-write-output-json-creates-directory` |
| Returns full path of written file | Yes | `zettel-test-write-output-json-returns-full-path` |
| Content is a vector (array) | Yes | `zettel-test-write-output-json-returns-full-path` |
| Content is an alist (object) | Yes | `zettel-test-write-output-json-creates-file` |

#### `zettel-workspace--list-claude-vterm-buffers ()`
| Edge Case | Covered | Test |
|---|---|---|
| Filters only matching claude vterm buffers | Yes | `zettel-test-list-claude-vterm-buffers-filters` |
| Returns nil when no buffers match | Yes | `zettel-test-list-claude-vterm-buffers-empty` |
| Does not include input buffers (only vterm pattern) | No | -- |
| Does not include killed/dead buffers | No | -- (relies on `buffer-list` behavior) |

### Section 2: Utility Commands

#### `zettel-workspace--send-digit-char ()`
| Edge Case | Covered | Test |
|---|---|---|
| Extracts digit "3" from key sequence [SPC o 3] | Yes | `zettel-test-send-digit-char-extracts-last-key` |
| Extracts digit "0" (boundary) | Yes | `zettel-test-send-digit-char-zero` |
| Extracts digit "9" (boundary) | Yes | `zettel-test-send-digit-char-nine` |
| Non-digit last key (not expected in production) | No | -- |

#### `zettel-paste-to-vterm ()`
| Edge Case | Covered | Test |
|---|---|---|
| Forwards Ctrl-V when vterm is live | Yes | `zettel-test-paste-to-vterm-when-live` |
| Does nothing when vterm is not live | Yes | `zettel-test-paste-to-vterm-when-not-live` |

#### `zettel-workspace-set-priority (priority)`
| Edge Case | Covered | Test |
|---|---|---|
| Stores priority value in workspace state | Yes | `zettel-test-set-priority-stores-value` |
| Empty string clears priority (sets nil) | Yes | `zettel-test-set-priority-clears-on-empty` |
| Messages current priority or "cleared" | Yes | `zettel-test-set-priority-messages` |

#### `zettel-workspace-revert-and-eval-buffer ()`
| Edge Case | Covered | Test |
|---|---|---|
| Calls revert-buffer then eval-buffer in order | Yes | `zettel-test-revert-and-eval-buffer` |

### Section 3: Debug Helpers

#### `zettel-debug/mock-workspace-generation (&optional names)`
| Edge Case | Covered | Test |
|---|---|---|
| Default names (nil -> "DWC/mock-test") | Yes | `zettel-test-mock-workspace-generation-default` |
| Custom names list | Yes | `zettel-test-mock-workspace-generation-custom-names` |

#### `zettel-debug/mock-workspace-commands-with-priority ()`
| Edge Case | Covered | Test |
|---|---|---|
| Interactive-only (requires completing-read + read-string) | No | -- (requires interactive stubs) |

#### `zettel-debug/process-pending-commands ()`
| Edge Case | Covered | Test |
|---|---|---|
| No output directory exists | Yes | `zettel-test-process-pending-commands-no-dir` |
| Multiple matching files are all processed | Yes | `zettel-test-process-pending-commands-processes-files` |
| Non-matching files are ignored | Yes | `zettel-test-process-pending-commands-processes-files` |
| Empty directory (no matching files) | Partial | -- (covered by no-dir test) |

#### `zettel-debug/workspace-states ()`
| Edge Case | Covered | Test |
|---|---|---|
| Displays all workspace states | Yes | `zettel-test-debug-workspace-states` |
| Empty workspace list | No | -- |

#### `zettel-debug/buffer-info ()`
| Edge Case | Covered | Test |
|---|---|---|
| Displays info for existing claude buffers | Yes | `zettel-test-debug-buffer-info-with-buffers` |
| Shows "(none)" when no buffers exist | Yes | `zettel-test-debug-buffer-info-no-buffers` |

#### `zettel-debug/clear-state (ws)`
| Edge Case | Covered | Test |
|---|---|---|
| Clears all state types for a workspace | Yes | `zettel-test-debug-clear-state` |
| Workspace with no state (no-op) | No | -- |

#### `zettel-workspace--kill-owned-panel-buffers (ws)`
| Edge Case | Covered | Test |
|---|---|---|
| Kills panel buffers owned by target workspace | Yes | `zettel-test-kill-owned-panel-buffers-kills-matching` |
| Preserves buffers owned by other workspaces | Yes | `zettel-test-kill-owned-panel-buffers-kills-matching` |
| Ignores non-panel buffers | Yes | `zettel-test-kill-owned-panel-buffers-ignores-non-panel` |
| No matching buffers -> no-op | Yes | `zettel-test-kill-owned-panel-buffers-no-match` |
| Silences process query flag before kill | Yes | `zettel-test-kill-owned-panel-buffers-silences-process` |
| Buffer with window -> closes window first | Partial | -- (window deletion tested implicitly) |
| Buffer with no process (proc is nil) | Yes | `zettel-test-kill-owned-panel-buffers-kills-matching` |

#### `zettel-debug/obliterate (ws)`
| Edge Case | Covered | Test |
|---|---|---|
| Removes all workspace state from hash table | Yes | `zettel-test-obliterate-removes-state` |
| Calls kill-owned-panel-buffers | Yes | `zettel-test-obliterate-removes-state` (stubbed) |

#### `zettel-debug/set-owning-workspace ()`
| Edge Case | Covered | Test |
|---|---|---|
| Interactive-only (requires two completing-reads) | No | -- (requires interactive stubs) |

#### `zettel-debug/toggle-logging (&optional verbose)`
| Edge Case | Covered | Test |
|---|---|---|
| nil -> t (standard toggle on) | Yes | `zettel-test-toggle-logging-on-off` |
| t -> nil (standard toggle off) | Yes | `zettel-test-toggle-logging-on-off` |
| nil -> verbose (with prefix) | Yes | `zettel-test-toggle-logging-verbose` |
| verbose -> nil (with prefix) | Yes | `zettel-test-toggle-logging-verbose` |
| t -> verbose (prefix from t) | Yes | `zettel-test-toggle-logging-verbose-from-t` |

#### `zettel-debug/toggle-metaprompt ()`
| Edge Case | Covered | Test |
|---|---|---|
| nil -> t | Yes | `zettel-test-toggle-metaprompt` |
| t -> nil | Yes | `zettel-test-toggle-metaprompt` |

#### `zettel-debug/prefix-counter ()`
| Edge Case | Covered | Test |
|---|---|---|
| No counter set (defaults to 0) | Yes | `zettel-test-prefix-counter-message` |
| Counter with existing value, correct remainder calculation | Yes | `zettel-test-prefix-counter-with-existing-count` |

#### `zettel-debug/workspace-clean-p (ws-name)`
| Edge Case | Covered | Test |
|---|---|---|
| Clean workspace | Yes | `zettel-test-debug-workspace-clean-p` |
| Dirty workspace | Yes | `zettel-test-debug-workspace-dirty` |

#### `zettel-debug/--gather-ws-diagnostics (ws-name)`
| Edge Case | Covered | Test |
|---|---|---|
| All fields populated (vterm buffer, process, window) | No | -- (requires persp-mode stubs; tested indirectly via format-diagnostics) |
| No persp found (returns nil for all buffer-related fields) | No | -- |
| Persp is a symbol (edge guard `(not (symbolp persp))`) | No | -- |

#### `zettel-debug/--apply-state-refresh (ws-name claude-open)`
| Edge Case | Covered | Test |
|---|---|---|
| claude-open -> calls update-ws-state | Yes | `zettel-test-apply-state-refresh-claude-open` |
| Not open, state is :done -> clears state | Yes | `zettel-test-apply-state-refresh-not-open-clears-non-thinking` |
| Not open, state is :thinking -> preserves state | Yes | `zettel-test-apply-state-refresh-not-open-preserves-thinking` |
| Not open, no state -> no-op | Yes | `zettel-test-apply-state-refresh-not-open-no-state` |
| Not open, state is :permission -> clears state | No | -- (similar to :done case) |
| Not open, state is :inactive -> clears state | No | -- (similar to :done case) |

#### `zettel-debug/--format-diagnostics (ws-name diag before after)`
| Edge Case | Covered | Test |
|---|---|---|
| All fields populated | Yes | `zettel-test-format-diagnostics-full` |
| All nil values | Yes | `zettel-test-format-diagnostics-nil-values` |
| Dirty = t | Yes | `zettel-test-format-diagnostics-dirty` |
| No vterm-buf (buffer-name returns nil) | Yes | `zettel-test-format-diagnostics-nil-values` |

#### `zettel-debug/refresh-state (ws-name)`
| Edge Case | Covered | Test |
|---|---|---|
| Full integration (gather -> apply -> format -> message) | No | -- (requires many stubs; sub-functions tested individually) |

### Section 4: Keybinding Definitions (map! calls)
Not unit-testable in batch mode (declarative `map!` calls are no-ops under test stubs).

### Section 5: Advice Registration
| Edge Case | Covered | Test |
|---|---|---|
| `advice-add` for `+workspace/kill` | No | -- (side-effect at load time; verified manually) |

### Constant: `zettel-workspace--output-dir`
| Edge Case | Covered | Test |
|---|---|---|
| Is absolute path ending in output/ | Yes | `zettel-test-output-dir-is-absolute` |

---

## Summary

| Category | Functions | Fully Covered | Partially Covered | Not Covered |
|---|---|---|---|---|
| Internal helpers | 7 | 6 | 1 | 0 |
| Utility commands | 4 | 4 | 0 | 0 |
| Debug helpers | 15 | 9 | 2 | 4 |
| Keybinding declarations | N/A | -- | -- | -- |
| Advice registrations | 1 | 0 | 0 | 1 |
| **Total** | **27** | **19** | **3** | **5** |

### Not covered (with rationale)
1. **`zettel-debug/mock-workspace-commands-with-priority`** -- Heavily interactive (completing-read + read-string + format-time-string for filename). Would need extensive stubbing of interactive prompts.
2. **`zettel-debug/set-owning-workspace`** -- Interactive with two completing-reads.
3. **`zettel-debug/--gather-ws-diagnostics`** -- Requires persp-mode runtime with real perspective objects and buffer membership queries. Sub-functions it feeds into (format-diagnostics, apply-state-refresh) are tested individually.
4. **`zettel-debug/refresh-state`** -- Integration function orchestrating gather + apply + format. All sub-functions are tested; integration test would require full persp-mode stubs.
5. **Advice registration** -- Load-time side effect; `zettel-workspace--kill-before-workspace-delete` (the advised function) is tested directly.
