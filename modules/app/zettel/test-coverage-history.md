# Test Coverage Analysis: history.el

## Constant: `zettel-workspace--environment-keys`
### Existing tests:
- `zettel-workspace-test-environment-keys-value`: verifies `:bare-metal` is the sole member (the retired `:sandbox` env is gone)
### Missing edge cases:
- None; this is a constant.

## Macro: `zettel-workspace--with-error-logging`
### Existing tests:
- `zettel-workspace-test-with-error-logging-success`: confirms body value is returned on success
- `zettel-workspace-test-with-error-logging-catches-error`: confirms errors are caught and not propagated
### Missing edge cases:
- Body that returns nil (verify nil is returned, not confused with error case)
- Multiple forms in body (verify last value is returned)
- Verify that `zettel-workspace--log` is actually called with the label on error (would require mocking `zettel-workspace--log`)

## Function: `zettel-workspace--read-sexp-file`
### Existing tests:
- `zettel-workspace-test-write-and-read-sexp-file`: round-trip with write-sexp-file
### Missing edge cases:
- File with multiple sexps (only the first should be returned)
- File with complex nested data structures (alists, plists, vectors)
- Reading an empty file (should signal a read error)

## Function: `zettel-workspace--write-sexp-file`
### Existing tests:
- `zettel-workspace-test-write-and-read-sexp-file`: round-trip test
### Missing edge cases:
- Writing nil value
- Writing data with special characters (strings with quotes, newlines)
- Writing to a path where parent directory does not exist (should error)

## Function: `zettel-workspace--read-sexp-file-if-exists`
### Existing tests:
- `zettel-workspace-test-read-sexp-file-if-exists-present`: returns data when file exists
- `zettel-workspace-test-read-sexp-file-if-exists-absent`: returns nil for nonexistent file
### Missing edge cases:
- File exists but is empty (would error from `read`; should this be handled?)

## Function: `zettel-workspace--instantiation-to-plist`
### Existing tests:
- `zettel-workspace-test-instantiation-to-plist-nil`: returns nil for nil input
- `zettel-test-instantiation-to-plist-basic`: serializes session-id and had-session
- `zettel-workspace-test-instantiation-to-plist-empty-struct`: serializes struct with nil fields
### Missing edge cases:
- Struct with start-cmd set (verify start-cmd is intentionally NOT serialized)

## Function: `zettel-workspace--instantiation-from-plist`
### Existing tests:
- `zettel-test-instantiation-from-plist-restores`: restores session-id and had-session
- `zettel-test-instantiation-from-plist-nil-inst`: no-op when inst is nil
- `zettel-test-instantiation-from-plist-nil-saved`: no-op when saved is nil
- `zettel-test-instantiation-from-plist-both-nil`: no-op when both nil
### Missing edge cases:
- Saved plist with extra keys (verify they are silently ignored)
- Saved plist with partial keys (e.g., only :session-id, no :had-session)

## Function: `zettel-workspace--history-file`
### Existing tests:
- `zettel-workspace-test-history-file-path`: returns correct path under resolve-root
### Missing edge cases:
- None significant; it is a thin wrapper over expand-file-name.

## Function: `zettel-workspace--state-file`
### Existing tests:
- `zettel-workspace-test-state-file-with-root`: returns correct path under root
- `zettel-workspace-test-state-file-nil-root`: returns nil for nil root
### Missing edge cases:
- None significant; it is a thin wrapper with a nil guard.

## Function: `zettel-workspace--ws-live-input-buffer`
### Existing tests:
- `zettel-workspace-test-ws-live-input-buffer-returns-live`: returns live buffer
- `zettel-workspace-test-ws-live-input-buffer-returns-nil-for-dead`: returns nil for killed buffer
- `zettel-workspace-test-ws-live-input-buffer-nil-when-no-buffer`: returns nil when unset
- `zettel-workspace-test-ws-live-input-buffer-explicit-ws`: accepts explicit workspace name
### Missing edge cases:
- WS is nil and +workspace-current-name also returns nil (both fallbacks fail)

## Function: `zettel-workspace--history-save`
### Existing tests:
- `zettel-test-bug8-history-save-uses-input-buffer-root`: verifies file path uses input buffer's root
- `zettel-workspace-test-history-save-and-restore-round-trip`: full save and restore cycle
- `zettel-workspace-test-history-save-skips-nil-history`: does not write when history is nil
- `zettel-workspace-test-history-save-skips-dead-buffer`: does nothing for killed buffer
### Missing edge cases:
- History with a single entry (boundary case for list serialization)

## Function: `zettel-workspace--history-restore`
### Existing tests:
- `zettel-workspace-test-history-save-and-restore-round-trip`: restores after save
- `zettel-workspace-test-history-restore-no-file`: leaves history nil when no file
### Missing edge cases:
- File exists but contains non-list data (e.g., a string or number)
- Restoring into a buffer that already has history (verify it overwrites, not appends)

## Function: `zettel-workspace--collect-env-state`
### Existing tests:
- `zettel-workspace-test-collect-env-state`: returns plists for both environment keys
- `zettel-workspace-test-collect-env-state-nil-envs`: returns nil plists when no envs initialized
### Missing edge cases:
- Only one environment initialized (partial state)

## Function: `zettel-workspace--state-save`
### Existing tests:
- `zettel-workspace-test-state-save-writes-file`: writes state file with correct content
- `zettel-workspace-test-state-save-skips-when-no-project-dir`: no-op when :project-dir is nil
### Missing edge cases:
- :active-env is nil (verify it is serialized as nil)
- Write error (e.g., read-only directory; verify with-error-logging catches it)

## Function: `zettel-workspace--restore-env-state`
### Existing tests:
- `zettel-test-restore-env-state`: restores both environments from saved state
### Missing edge cases:
- Saved state has nil for one environment key
- Workspace struct is nil for one environment (instantiation-from-plist handles it)

## Function: `zettel-workspace--apply-restored-state`
### Existing tests:
- `zettel-test-apply-restored-state-sets-project-dir`: sets :project-dir from state
- `zettel-test-apply-restored-state-nil-project-dir`: does not set when nil
### Missing edge cases:
- Completely empty state plist (should not error)

## Function: `zettel-workspace--state-restore`
### Existing tests:
- `zettel-test-state-restore-reads-file`: reads file and applies state
- `zettel-test-state-restore-no-file`: graceful no-op when file missing
- `zettel-test-state-restore-fallback-to-git-root`: falls back to git-root for root resolution
### Missing edge cases:
- Both :project-dir and git-root return nil (state-file returns nil, no read attempted)
- State file exists but contains corrupt data (should be caught by with-error-logging)

## Variable: `zettel-workspace--input-history`
### Existing tests:
- Covered indirectly by all history-push/prev/next tests
### Missing edge cases:
- None; it is a buffer-local variable.

## Variable: `zettel-workspace--history-index`
### Existing tests:
- Covered indirectly by navigation and reset tests
### Missing edge cases:
- None; it is a buffer-local variable.

## Variable: `zettel-workspace--history-stash`
### Existing tests:
- Covered indirectly by prev/next tests
### Missing edge cases:
- None; it is a buffer-local variable.

## Variable: `zettel-workspace--history-navigating`
### Existing tests:
- Covered indirectly by on-change and replace-buffer-text tests
### Missing edge cases:
- None; it is a buffer-local variable.

## Function: `zettel-workspace--history-push`
### Existing tests:
- `zettel-workspace-test-history-push`: push, skip empty, skip duplicate
- `zettel-workspace-test-history-push-explicit-text`: explicit text argument
- `zettel-workspace-test-history-push-trims-whitespace`: trims leading/trailing whitespace
- `zettel-workspace-test-history-push-duplicate-after-trim`: skip duplicate after trimming
### Missing edge cases:
- Push a non-duplicate that differs only in internal whitespace (should be added)
- Push to a non-empty history where the new entry matches a non-first entry (should still push since only head is checked)

## Function: `zettel-workspace--history-reset`
### Existing tests:
- `zettel-workspace-test-history-reset`: sets index to -1
### Missing edge cases:
- Calling reset when already at -1 (idempotent; trivial)

## Function: `zettel-workspace--history-replace-buffer-text`
### Existing tests:
- `zettel-workspace-test-history-replace-buffer-text`: replaces text, suppresses on-change
### Missing edge cases:
- Replacing with empty string
- Replacing in an already-empty buffer

## Function: `zettel-workspace--history-show-entry`
### Existing tests:
- `zettel-workspace-test-history-show-entry-from-history`: shows entry at given index
- `zettel-workspace-test-history-show-entry-restores-stash`: restores stash at negative index
- `zettel-workspace-test-history-show-entry-nil-stash`: inserts empty string when stash is nil
### Missing edge cases:
- Index at exact boundary (last valid index in history list)

## Function: `zettel-workspace--history-prev`
### Existing tests:
- `zettel-workspace-test-history-prev-next`: full navigation cycle
- `zettel-workspace-test-history-prev-empty-list`: no-op with empty history
- `zettel-workspace-test-history-prev-at-oldest`: no-op when already at oldest
- `zettel-workspace-test-history-prev-stashes-only-on-first-nav`: stash set only on first prev
### Missing edge cases:
- Single-entry history: prev from -1 goes to 0, second prev stays at 0

## Function: `zettel-workspace--history-next`
### Existing tests:
- `zettel-workspace-test-history-prev-next`: full navigation cycle including next
- `zettel-workspace-test-history-next-at-start`: no-op when index is -1
### Missing edge cases:
- Calling next from index 0 (should go to -1 and restore stash)

## Function: `zettel-workspace--history-on-change`
### Existing tests:
- `zettel-workspace-test-history-on-change-resets`: resets index when editing during browsing
- `zettel-workspace-test-history-on-change-noop-during-navigation`: no-op when navigating flag set
- `zettel-workspace-test-history-on-change-noop-when-not-browsing`: no-op when index is -1
### Missing edge cases:
- Called with extra arguments (the &rest _args should be ignored)
