# Test Coverage Analysis: autosave.el

## Functions

### `zettel-workspace--save-buffer-if-modified (buf)`

Saves BUF silently if it is a live, modified, file-visiting buffer. Returns non-nil (t) if saved.

#### Branch conditions

The function has a single `when` with three conjuncts:
1. `(buffer-live-p buf)` -- buffer must be live
2. `(buffer-file-name buf)` -- buffer must visit a file
3. `(buffer-modified-p buf)` -- buffer must have unsaved modifications

All three must be true for the save path to execute.

#### Edge cases and test mapping

| # | Edge case | Test |
|---|-----------|------|
| 1 | buf is nil | `zettel-workspace-test-autosave-nil-buffer` |
| 2 | buf is a dead (killed) buffer | `zettel-workspace-test-autosave-dead-buffer` |
| 3 | buf is live but not visiting a file | `zettel-workspace-test-autosave-non-file-buffer` |
| 4 | buf is live + file-visiting but not modified | `zettel-workspace-test-autosave-unmodified-file-buffer` |
| 5 | buf is live + file-visiting + modified (happy path) | `zettel-workspace-test-autosave-modified-file-buffer-saves` |
| 6 | Save runs with `inhibit-message` set to t (silent) | `zettel-workspace-test-autosave-save-is-silent` |

**Coverage: 6/6 edge cases tested.**

---

### `zettel-workspace--autosave-workspace-buffers`

Iterates all perspectives when `persp-mode` is active, saves modified file-visiting buffers, and logs a summary when any buffers were saved.

#### Branch conditions

1. `(bound-and-true-p persp-mode)` -- early exit when persp-mode is nil/unbound
2. `(and persp (not (symbolp persp)))` -- distinguishes real perspective objects from symbol/nil entries
3. `(zettel-workspace--save-buffer-if-modified buf)` -- delegates per-buffer save decision
4. `(> saved 0)` -- only logs when at least one buffer was saved

#### Edge cases and test mapping

| # | Edge case | Test |
|---|-----------|------|
| 1 | `persp-mode` is nil -- function should be a no-op | `zettel-workspace-test-autosave-workspace-noop-when-persp-disabled` |
| 2 | `persp-persps` returns empty list | `zettel-workspace-test-autosave-workspace-no-perspectives` |
| 3 | Perspective entry is nil (symbol) -- should warn | `zettel-test-autosave-workspace-symbol-persp-warns` |
| 4 | Perspective entry is a non-nil symbol -- should warn | `zettel-workspace-test-autosave-workspace-symbol-persp-non-nil` |
| 5 | Perspective has buffers, all modified and file-visiting | `zettel-workspace-test-autosave-workspace-saves-modified-buffers` |
| 6 | Perspective has only unmodified buffers (saved=0, no log) | `zettel-workspace-test-autosave-workspace-skips-unmodified` |
| 7 | Mixed buffers: some file-visiting+modified, some not | `zettel-workspace-test-autosave-workspace-mixed-buffers` |
| 8 | Multiple perspectives each with saveable buffers | `zettel-workspace-test-autosave-workspace-multiple-perspectives` |
| 9 | Dead buffer within a perspective's buffer list | `zettel-workspace-test-autosave-workspace-dead-buffer-in-persp` |
| 10 | Perspective with empty buffer list | `zettel-workspace-test-autosave-workspace-empty-persp-buffers` |

**Coverage: 10/10 edge cases tested.**

---

### Timer registration (top-level side effect, line 31-32)

```elisp
(push (run-with-timer 300 300 #'zettel-workspace--autosave-workspace-buffers)
      zettel-workspace--timers)
```

This is a load-time side effect, not a callable function. The test-helpers infrastructure already suppresses `run-with-timer` during module loading (via advice override), preventing timer creation in tests. No dedicated test is needed for the timer push itself; the timer mechanism is an integration concern.

---

## Summary

| Function | Edge cases | Tests | Coverage |
|----------|-----------|-------|----------|
| `zettel-workspace--save-buffer-if-modified` | 6 | 6 | 100% |
| `zettel-workspace--autosave-workspace-buffers` | 10 | 10 | 100% |
| **Total** | **16** | **16** | **100%** |

All branches and edge cases in autosave.el are covered by test-autosave.el.
