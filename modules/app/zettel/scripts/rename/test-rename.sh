#!/usr/bin/env bash
# Hermetic tests for scripts/rename/rename.mjs, the Zettel rename's transform.
#
# The cases are test-rename.mjs's: each builds its own tree in a temporary
# directory and moves paths with the filesystem, so no git runs. This script
# turns each case's line into the harness's pass or fail, and adds the cases
# of the command line itself.

# Tests run only at background priority: re-exec once through bin/background.sh.
[[ -n ${ZETTEL_BACKGROUND_PRIORITY:-} ]] || exec "$(dirname "${BASH_SOURCE[0]}")/../../bin/background.sh" bash "${BASH_SOURCE[0]}" "$@"

set -euo pipefail

THIS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
# shellcheck source=../../bin/lib-harness-report.sh
. "$THIS_DIR/../../bin/lib-harness-report.sh"

set +e
CASES="$(node "$THIS_DIR/test-rename.mjs" 2>&1)"
CASES_RC=$?
set -e

SEEN=0
while IFS= read -r line; do
    case "$line" in
        "ok "*) pass "${line#ok }"; SEEN=$((SEEN + 1)) ;;
        "not ok "*) fail "${line#not ok }"; SEEN=$((SEEN + 1)) ;;
        *) printf '%s\n' "$line" >&2 ;;
    esac
done <<<"$CASES"

if [ "$SEEN" -gt 0 ] && { [ "$CASES_RC" -eq 0 ] || [ "$CASES_RC" -eq 1 ]; }; then
    pass "the cases ran to their end"
else
    fail "the cases did not run to their end (exit $CASES_RC, $SEEN cases seen)"
fi

# An unknown pass is refused before anything is read.
set +e
OUT="$(node "$THIS_DIR/rename.mjs" no-such-pass --root "$THIS_DIR" 2>&1)"
RC=$?
set -e
if [ "$RC" -eq 2 ] && grep -q 'unknown pass "no-such-pass"' <<<"$OUT"; then
    pass "an unknown pass is refused, naming it"
else
    fail "an unknown pass is refused, naming it (exit $RC: $OUT)"
fi

# A run with no pass is a usage error.
set +e
OUT="$(node "$THIS_DIR/rename.mjs" 2>&1)"
RC=$?
set -e
if [ "$RC" -eq 2 ] && grep -q 'usage: rename.mjs PASS' <<<"$OUT"; then
    pass "a run naming no pass prints the usage"
else
    fail "a run naming no pass prints the usage (exit $RC: $OUT)"
fi

# apply.sh refuses every tree it cannot rename, before it changes anything.
TMP="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
trap 'rm -rf "$TMP"' EXIT
mkdir -p "$TMP/none" "$TMP/done/modules/app/zettel/daemon"
refuses() { # NAME WANT [ARG...]
    local name="$1" want="$2" out rc=0
    shift 2
    out="$("$THIS_DIR/apply.sh" "$@" 2>&1)" || rc=$?
    if [ "$rc" -eq 2 ] && grep -q "$want" <<<"$out"; then pass "$name"; else fail "$name" "exit $rc: $out"; fi
}
refuses "apply: a run naming no worktree prints the usage" "usage: apply.sh WORKTREE"
refuses "apply: a missing worktree is refused" "is no directory" "$TMP/missing"
refuses "apply: a tree with nothing to rename is refused" "holds no modules/app/agent-repl" "$TMP/none"
refuses "apply: a tree already renamed is refused" "is already renamed" "$TMP/done"

# The docstring rewrap's own cases.
if OUT="$(emacs -batch -Q -l "$THIS_DIR/reflow-docstrings.el" -l "$THIS_DIR/test-reflow-docstrings.el" -f ert-run-tests-batch-and-exit 2>&1)"; then
    pass "the docstring rewrap's cases"
else
    fail "the docstring rewrap's cases" "$OUT"
fi

harness_finish
