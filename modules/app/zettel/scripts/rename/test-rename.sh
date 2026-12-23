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

# bring-branch.sh, with a git that answers each case and records its calls.
mkdir -p "$TMP/bin" "$TMP/branch"
cat >"$TMP/bin/git" <<'STUB'
#!/usr/bin/env bash
echo "$*" >>"$GIT_CALLS"
case "$1 ${2:-}" in
    "rev-parse -q") [ -z "${NO_BASE:-}" ] ;;
    "merge-base --is-ancestor") [ -z "${NOT_MERGED:-}" ] ;;
    "merge-tree --write-tree") echo TREE; [ -z "${CONFLICTS:-}" ] || echo "$CONFLICTS"; exit "${MERGE_RC:-0}" ;;
    "rev-parse --git-path") echo "$GIT_CALLS.message" ;;
    "symbolic-ref --short") [ -z "${DETACHED:-}" ] && echo topic ;;
    "log --no-merges") echo "- the topic's change" ;;
esac
STUB
printf '#!/bin/sh\necho "applied $1" >>"$GIT_CALLS"\n' >"$TMP/bin/apply"
chmod +x "$TMP/bin/git" "$TMP/bin/apply"
# brings NAME WANT_RC WANT_OUTPUT WANT_LAST_CALL [VAR=VALUE...]
brings() {
    local name="$1" want_rc="$2" want="$3" last="$4" out rc=0
    shift 4
    : >"$TMP/calls"
    out="$(env "$@" GIT_CALLS="$TMP/calls" ZETTEL_RENAME_APPLY="$TMP/bin/apply" PATH="$TMP/bin:$PATH" \
        "$THIS_DIR/bring-branch.sh" "$TMP/branch" 2>&1)" || rc=$?
    if [ "$rc" -eq "$want_rc" ] && grep -q "$want" <<<"$out" && [[ $(tail -n 1 "$TMP/calls") == $last* ]]; then
        pass "$name"
    else
        fail "$name" "exit $rc: $out" "$(cat "$TMP/calls")"
    fi
}
brings "bring-branch: a repository without the renamed base is refused" 2 "rename-base does not exist" "rev-parse -q" NO_BASE=1
brings "bring-branch: a branch without the last old commit is refused before it is renamed" 2 "does not contain" "merge-base --is-ancestor" NOT_MERGED=1
brings "bring-branch: a worktree on no branch is refused before it is renamed" 2 "is on no branch" "symbolic-ref" DETACHED=1
brings "bring-branch: a clean merge is committed" 0 "topic is renamed and is one commit on master" "commit -q -F"
if [ "$(cat "$TMP/calls.message")" = $'topic, brought through the Zettel rename\n\n- the topic\'s change' ]; then
    pass "bring-branch: the one commit names the branch's own commits"
else
    fail "bring-branch: the one commit names the branch's own commits" "$(cat "$TMP/calls.message")"
fi
if grep -qxF 'update-ref refs/zettel/before-rename/topic HEAD' "$TMP/calls"; then
    pass "bring-branch: the branch as it was is kept"
else
    fail "bring-branch: the branch as it was is kept" "$(cat "$TMP/calls")"
fi
# Nothing new under the old path is ever staged: what stays there was ignored.
if grep -qxF 'add -u -- :/' "$TMP/calls" && [ "$(grep '^add -A' "$TMP/calls")" = 'add -A -- :/ :(top,exclude)modules/app/agent-repl' ]; then
    pass "bring-branch: build output left at the old path is not committed"
else
    fail "bring-branch: build output left at the old path is not committed" "$(cat "$TMP/calls")"
fi
brings "bring-branch: conflicts are named and left for the author" 1 "lisp/a.el" "update-ref refs/heads/topic master" CONFLICTS=lisp/a.el MERGE_RC=1
brings "bring-branch: a merge git could not make changes nothing more" 128 "merge-tree failed (exit 128)" "merge-tree --write-tree" MERGE_RC=128

# The docstring rewrap's own cases.
if OUT="$(emacs -batch -Q -l "$THIS_DIR/reflow-docstrings.el" -l "$THIS_DIR/test-reflow-docstrings.el" -f ert-run-tests-batch-and-exit 2>&1)"; then
    pass "the docstring rewrap's cases"
else
    fail "the docstring rewrap's cases" "$OUT"
fi

harness_finish
