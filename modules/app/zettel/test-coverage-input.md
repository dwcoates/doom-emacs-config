# Test Coverage Analysis: input.el

## Functions and Their Test Coverage

### Constants and Variables

| Symbol | Type | Covered | Notes |
|--------|------|---------|-------|
| `zettel-workspace-send-postfix` | defcustom | Indirect | Used via `zettel-workspace-send-with-postfix` |
| `zettel-paste-delay` | defvar | Not tested | Tested in old `bug9-paste-delay-configurable` (in test-zettel.el) |
| `zettel-header-line` | defface | Not tested | Visual only |
| `zettel-workspace--backspace-commands` | defconst | Tested | Via `slash-intercept-backspace` tests |
| `zettel-workspace--bracketed-paste-threshold` | defconst | Tested | Dedicated constant test + routing tests |
| `zettel-workspace-metaprompt-exempt-strings` | defvar | Tested | Via `skip-metaprompt-p` tests |
| `zettel-workspace-send-posthooks` | defvar | Tested | Via `run-send-posthooks` tests |

### Backspace and Editing

| Function | Tested | Tests | Edge Cases Covered | Edge Cases Missing |
|----------|--------|-------|--------------------|--------------------|
| `zettel-workspace--slash-intercept-backspace` | YES | 4 tests | Slash mode redirect; empty buffer vterm forward; non-empty no-op; non-backspace command ignored | Leading whitespace in buffer (buffer-size=0 vs blank-p) |

### Input Mode

| Function | Tested | Tests | Edge Cases Covered | Edge Cases Missing |
|----------|--------|-------|--------------------|--------------------|
| `claude-input-mode` | NO | - | - | Mode setup: header-line, face remap, visual-line, hooks added |

### Discard Functions

| Function | Tested | Tests | Edge Cases Covered | Edge Cases Missing |
|----------|--------|-------|--------------------|--------------------|
| `zettel-workspace-discard-input` | YES | 1 test | Push history, clear buffer, evil-insert-state | When `claude-slash-input-mode` is active (should exit slash mode first); empty buffer discard |
| `zettel-discard-or-send-interrupt` | YES | 2 tests | Empty buffer sends C-c; non-empty discards | Whitespace-only buffer (string-blank-p returns t) |

### Arrow Key Forwarding

| Function | Tested | Tests | Edge Cases Covered | Edge Cases Missing |
|----------|--------|-------|--------------------|--------------------|
| `zettel-workspace--send-vterm-key` | YES | 1 test | Forwards key to vterm | When vterm buffer is dead (macro returns nil) |
| `zettel-workspace--send-up-arrow` | YES | 1 test | Sends `<up>` | - |
| `zettel-workspace--send-down-arrow` | YES | 1 test | Sends `<down>` | - |

### Vterm History Scrolling

| Function | Tested | Tests | Edge Cases Covered | Edge Cases Missing |
|----------|--------|-------|--------------------|--------------------|
| `zettel-workspace--send-vterm-down` / `zettel-scroll-down` | YES | 1 test | Calls `vterm-send-down` | Dead vterm buffer |
| `zettel-workspace--send-vterm-up` / `zettel-scroll-up` | YES | 1 test | Calls `vterm-send-up` | Dead vterm buffer |

### Vterm Output Scrolling

| Function | Tested | Tests | Edge Cases Covered | Edge Cases Missing |
|----------|--------|-------|--------------------|--------------------|
| `zettel-workspace--scroll-vterm-output` | NO | - | - | Scrolls by 3 lines; no vterm window (returns nil); window visible |
| `zettel-scroll-output-up` | NO | - | - | Calls `scroll-down` (not `scroll-up` -- counterintuitive naming) |
| `zettel-scroll-output-down` | NO | - | - | Calls `scroll-up` |

### Single-Character Confirmations

| Function | Tested | Tests | Edge Cases Covered | Edge Cases Missing |
|----------|--------|-------|--------------------|--------------------|
| `zettel-send-char` | YES | 1 test | Sends char + return | Dead vterm buffer |
| `zettel-workspace--send-y` (macro-generated) | NO | - | - | Calls `send-char "y"` |
| `zettel-workspace--send-n` (macro-generated) | NO | - | - | Calls `send-char "n"` |
| `zettel-workspace--define-send-char-command` | Indirect | via `send-char` | - | Macro expansion correctness |

### Digit Key Handlers

| Function | Tested | Tests | Edge Cases Covered | Edge Cases Missing |
|----------|--------|-------|--------------------|--------------------|
| `zettel-workspace--input-send-digit-char` | NO | - | - | Extracts digit from `last-command-event`; sends via `send-char` |
| `zettel-workspace--insert-digit-or-passthrough` | NO | - | - | Empty buffer -> passthrough; non-empty -> self-insert |

### Metaprompt Logic

| Function | Tested | Tests | Edge Cases Covered | Edge Cases Missing |
|----------|--------|-------|--------------------|--------------------|
| `zettel-workspace--skip-metaprompt-p` | YES | 4 tests | Exempt strings; bare numerals; trailing whitespace; normal input | Leading whitespace; empty string; mixed numeral+whitespace |
| `zettel-workspace--should-prepend-metaprompt-p` | YES | 5 tests | Full condition matrix; force flag; skip-permissions off; nil command-prefix; exempt strings; bare numerals | Empty string command-prefix (truthy but empty) |
| `zettel-workspace--prepare-input` | YES | 5 tests | No prefix when disabled; counter alignment; force flag; nil counter; exempt input | Empty raw input |

### Posthooks

| Function | Tested | Tests | Edge Cases Covered | Edge Cases Missing |
|----------|--------|-------|--------------------|--------------------|
| `zettel-workspace--posthook-reset-prefix-counter` | YES | 1 test | Resets counter to 1 | - |
| `zettel-workspace--run-send-posthooks` | YES | 3 tests | Matching pattern; no match; trailing whitespace | Multiple hooks matching same input; empty input |

### Send Pipeline

| Function | Tested | Tests | Edge Cases Covered | Edge Cases Missing |
|----------|--------|-------|--------------------|--------------------|
| `zettel-workspace--send-input-direct` | YES | 1 test | Sends string, return, refresh in order | - |
| `zettel-workspace--send-input-bracketed` | YES | 1 test | Uses paste flag, defers return | - |
| `zettel-workspace--send-input-to-vterm` | YES | 4 tests | Direct mode (<=200); paste mode (>200); exact threshold; empty string | - |
| `zettel-workspace--mark-ws-thinking` | YES | 1 test | Sets :thinking state | - |
| `zettel-workspace--increment-prefix-counter` | YES | 2 tests | From nil (0->1); from existing value | - |
| `zettel-workspace--pin-owning-workspace` | YES | 2 tests | Sets buffer-local; nil buffer no-op | - |
| `zettel-workspace--do-send` | YES | 4 tests | Increments counter; sets thinking; pins workspace; runs posthooks | Dead vterm buffer (ws-get returns nil buffer) |
| `zettel-workspace--commit-input-buffer` | YES | 4 tests | With clear; without clear; nil buffer; dead buffer | - |
| `zettel-workspace--read-input-buffer` | YES | 3 tests | Live buffer; no buffer; dead buffer | - |

### Send Entry Points

| Function | Tested | Tests | Edge Cases Covered | Edge Cases Missing |
|----------|--------|-------|--------------------|--------------------|
| `zettel-workspace--send` | YES | 4 tests | No workspace error; reads from buffer; explicit prompt; nil raw no-op | Force-metaprompt path; dead vterm buffer |
| `zettel-workspace-send-and-hide` | NO | - | - | Calls send then hide-panels |
| `zettel-workspace-send-with-metaprompt` | NO | - | - | Calls send with force=t |
| `zettel-workspace-send-with-postfix` | NO | - | - | Appends postfix then sends |
| `zettel-workspace--append-to-input-buffer` | YES | 2 tests | Appends text; no buffer registered | Dead buffer for workspace |

### Deferred Action Helpers

| Function | Tested | Tests | Edge Cases Covered | Edge Cases Missing |
|----------|--------|-------|--------------------|--------------------|
| `zettel-workspace--run-deferred-action` | YES | 2 tests | Live buffer runs action; dead buffer skips | - |
| `zettel-workspace--vterm-deferred-action` | YES | 1 test | Schedules via run-at-time with correct delay | Dead buffer at schedule time |
| `zettel-workspace--bracketed-finalize` | NO | - | - | Sends return + refreshes vterm |
| `zettel-workspace--bracketed-send-return` | NO | - | - | Sends return + schedules finalize |

### Slash Pass-Through Mode

| Function | Tested | Tests | Edge Cases Covered | Edge Cases Missing |
|----------|--------|-------|--------------------|--------------------|
| `claude-slash-input-mode` | YES | Indirect | Enabled/disabled via other tests | - |
| `zettel-workspace--exit-slash-mode` | YES | 1 test | Clears stack, disables mode | Already disabled (idempotent) |
| `zettel-workspace--slash-vterm-send` | YES | Indirect | Via slash-send-and-push | Dead vterm |
| `zettel-workspace--slash-send-and-push` | YES | 1 test | Sends char, pushes to stack | - |
| `zettel-workspace--slash-forward-char` | NO | - | - | Uses `last-command-event` to get char |
| `zettel-workspace--slash-backspace` | YES | 2 tests | Pops stack + sends backspace; exits when empty | Already empty stack (edge) |
| `zettel-workspace--slash-return` | YES | 1 test | Sends return, exits mode | - |
| `zettel-workspace--slash-tab` | YES | 1 test | Sends tab, pushes to stack | - |
| `zettel-workspace--passthrough-start` | YES | 2 tests | Empty buffer enters mode; non-empty inserts | - |
| `zettel-workspace--slash-start` | NO | - | - | Thin wrapper over passthrough-start with "/" |

## Coverage Summary

| Category | Functions | Tested | Coverage |
|----------|-----------|--------|----------|
| Backspace/editing | 1 | 1 | 100% |
| Mode setup | 1 | 0 | 0% |
| Discard | 2 | 2 | 100% |
| Arrow forwarding | 3 | 3 | 100% |
| History scrolling | 2 | 2 | 100% |
| Output scrolling | 3 | 0 | 0% |
| Send char | 4 | 1 | 25% |
| Digit handlers | 2 | 0 | 0% |
| Metaprompt logic | 3 | 3 | 100% |
| Posthooks | 2 | 2 | 100% |
| Send pipeline | 8 | 8 | 100% |
| Send entry points | 5 | 3 | 60% |
| Deferred actions | 4 | 2 | 50% |
| Slash mode | 10 | 7 | 70% |
| **TOTAL** | **50** | **34** | **68%** |

## Priority Gaps (recommended new tests)

### High Priority
1. **`zettel-workspace-discard-input` with active slash mode** -- Verifies the `when claude-slash-input-mode (exit-slash-mode)` branch.
2. **`zettel-discard-or-send-interrupt` with whitespace-only buffer** -- `string-blank-p` returns t for whitespace, so this sends C-c rather than discarding.
3. **`zettel-workspace--scroll-vterm-output`** -- Tests the window-lookup + `with-selected-window` + `funcall` pipeline. Important because a nil window should be a no-op.
4. **`zettel-workspace-send-with-postfix`** -- Verifies the append+send composition.
5. **`zettel-workspace-send-with-metaprompt`** -- Verifies the force=t delegation.
6. **`zettel-workspace--skip-metaprompt-p` with empty string** -- Edge case: `""` does not match numerals or exemptions, so it should return nil.

### Medium Priority
7. **`zettel-workspace--slash-forward-char`** -- Depends on `last-command-event`; can be tested by let-binding it.
8. **`zettel-workspace--input-send-digit-char`** -- Depends on `last-command-event` for digit extraction.
9. **`zettel-workspace--insert-digit-or-passthrough`** -- Both branches (empty vs non-empty buffer).
10. **`zettel-workspace--bracketed-finalize`** -- Unit test for return+refresh.
11. **`zettel-workspace--bracketed-send-return`** -- Unit test for return+schedule-finalize.

### Low Priority
12. **`claude-input-mode`** -- Mode setup is mostly declarative; testing hooks are added correctly.
13. **`zettel-workspace-send-and-hide`** -- Thin composition of send + hide-panels.
14. **`zettel-workspace--slash-start`** -- Trivial wrapper.
15. **`zettel-workspace--send-y` / `zettel-workspace--send-n`** -- Macro-generated, trivially delegate to `send-char`.
