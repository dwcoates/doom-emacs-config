#!/usr/bin/env bash
# test-land-direct.sh — hermetic tests for bin/land-direct.sh and the gate it
# lands through, bin/lib-land-gate.sh.
#
# Each fixture is a throwaway repository with a branch checked out in a linked
# worktree, either rebased onto master's head or left behind it. The full
# suite is a stub `agent-repld` on PATH that records how it was run and exits
# as the case asks.
#
# NO REAL GIT (owner rule: no test of any form runs real git). The fixtures are
# bin/fake-git.sh repositories, and the fake is the only `git` on PATH.

# shellcheck disable=SC2329
# SC2329: the tests are found and run by name (declare -F), so shellcheck sees
# no caller for them.

# Tests run only at background priority: re-exec once through bin/background.sh.
[[ -n ${AGENT_REPL_BACKGROUND_PRIORITY:-} ]] || exec "$(dirname "${BASH_SOURCE[0]}")/background.sh" bash "${BASH_SOURCE[0]}" "$@"

set -euo pipefail
# shellcheck source=/dev/null
. "$(dirname "${BASH_SOURCE[0]}")/lib-grep-in.sh"
# shellcheck source=/dev/null
. "$(dirname "${BASH_SOURCE[0]}")/lib-fake-git-fixture.sh"
clear_live_git_bindings

THIS_DIR="$(cd "$(dirname "$0")" && pwd)"
SCRIPT="$THIS_DIR/land-direct.sh"
# shellcheck source=lib-harness-report.sh
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)/lib-harness-report.sh"

TMP="$(mktemp -d "${TMPDIR:-/tmp}/agent-repl-land-direct-test.XXXXXX")"
trap 'rm -rf "$TMP"' EXIT

# The only `git` and `agent-repld` any fixture or the script can reach.
FAKE_BIN="$TMP/bin"
mkdir -p "$FAKE_BIN"
"$THIS_DIR/fake-git.sh" --install "$FAKE_BIN/git"
cat >"$FAKE_BIN/agent-repld" <<'EOF'
#!/usr/bin/env bash
# The stub full suite: records its working directory and arguments, moves the
# branch when asked, and exits FAKE_SUITE_RC.
printf '%s|%s\n' "$PWD" "$*" >>"$FAKE_SUITE_CALLS"
# A landing's report (lib-land-record.sh) exits FAKE_RECORD_RC instead.
if [ "${1:-}" = merge-queue ]; then
  exit "${FAKE_RECORD_RC:-0}"
fi
if [ -n "${FAKE_SUITE_MOVES:-}" ]; then
  git -C "$FAKE_SUITE_REPO" update-ref "refs/heads/$FAKE_SUITE_MOVES" "$FAKE_SUITE_MOVE_TO"
fi
exit "${FAKE_SUITE_RC:-0}"
EOF
chmod +x "$FAKE_BIN/agent-repld"
export PATH="$FAKE_BIN:$PATH"
[ "$(command -v git)" = "$FAKE_BIN/git" ] || { echo "test-land-direct.sh: the fake git is not the git on PATH; refusing to run real git" >&2; exit 2; }

# shellcheck source=lib-land-gate.sh
. "$THIS_DIR/lib-land-gate.sh"
# shellcheck source=lib-land-record.sh
. "$THIS_DIR/lib-land-record.sh"

# mkrepo — a fake repository with a versioned lifecycle config, `fresh`
# checked out at master's head in REPO/fresh-wt, and `stale` checked out in
# REPO/stale-wt one commit behind it, at two_commit_repo's SECOND commit;
# THIRD is master's head.
mkrepo() {
  two_commit_repo "$TMP" pre-push
  REPO="$FIXTURE_REPO" SECOND="$FIXTURE_SECOND"
  # PHYS is REPO as git's worktree list names it: its physical path.
  PHYS="$(cd "$REPO" && pwd -P)"
  git -C "$REPO" worktree add -q -b stale "$REPO/stale-wt"
  mkdir -p "$REPO/.agent-repl"
  printf 'pre_deploy:\n  local_merge:\n    version_tag: {}\n' >"$REPO/.agent-repl/lifecycle.yaml"
  (cd "$REPO" && git add -A && git commit -qm three)
  THIRD="$(git -C "$REPO" rev-parse HEAD)"
  git -C "$REPO" worktree add -q -b fresh "$REPO/fresh-wt"
  export FAKE_SUITE_CALLS="$TMP/suite-calls.$RANDOM" FAKE_SUITE_REPO="$REPO" FAKE_GIT_LOG="$TMP/git-log.$RANDOM"
  unset FAKE_SUITE_RC FAKE_SUITE_MOVES FAKE_SUITE_MOVE_TO FAKE_RECORD_RC
  : >"$FAKE_SUITE_CALLS"
  : >"$FAKE_GIT_LOG"
}

# gate BRANCH — run land_gate on BRANCH. RUN_RC and RUN_OUT hold its outcome.
gate() {
  set +e
  RUN_OUT="$(land_gate "$REPO" "$1" 2>/dev/null)"
  RUN_RC=$?
  set -e
}

# land ARGS... — run the script. RUN_RC and RUN_OUT hold its outcome.
land() {
  set +e
  RUN_OUT="$("$SCRIPT" "$@" 2>&1)"
  RUN_RC=$?
  set -e
}

suite_calls() { cat "$FAKE_SUITE_CALLS"; }
merged() { grep -qF "merge --no-ff" "$FAKE_GIT_LOG"; }

# expect_refused NAME WHY — the gate refused naming WHY, before any merge.
expect_refused() {
  local name="$1" why="$2"
  if [ "$RUN_RC" -eq "$LAND_GATE_REFUSED" ] && grep_in "$RUN_OUT" -qF "$why" && ! merged; then
    pass "$name"
  else
    fail "$name" "exit=$RUN_RC" "$RUN_OUT"
  fi
}

test_a_rebased_clean_branch_passes_after_the_full_suite_in_its_worktree() {
  mkrepo
  gate fresh
  if [ "$RUN_RC" -eq 0 ] && [ "$(suite_calls)" = "$PHYS/fresh-wt|test run -workspace $PHYS/fresh-wt -every-suite" ]; then
    pass "a rebased, clean branch passes once the full suite passed in its own worktree"
  else
    fail "a rebased, clean branch passes once the full suite passed in its own worktree" "exit=$RUN_RC" "$RUN_OUT" "suite: $(suite_calls)"
  fi
}

test_a_branch_gated_at_its_tip_passes_without_running_the_suite_again() {
  mkrepo
  set +e
  RUN_OUT="$(land_gate "$REPO" fresh "$THIRD" 2>/dev/null)"
  RUN_RC=$?
  set -e
  if [ "$RUN_RC" -eq 0 ] && [ -z "$(suite_calls)" ]; then
    pass "a branch its caller gated at its tip passes without running the suite again"
  else
    fail "a branch its caller gated at its tip passes without running the suite again" "exit=$RUN_RC" "$RUN_OUT" "suite: $(suite_calls)"
  fi
}

test_a_branch_whose_tip_is_not_the_gated_commit_is_refused() {
  mkrepo
  set +e
  RUN_OUT="$(land_gate "$REPO" fresh "$SECOND" 2>/dev/null)"
  RUN_RC=$?
  set -e
  expect_refused "a branch whose tip is not the commit its gate passed on is refused" "is not the commit $SECOND its gate passed on"
  if [ -z "$(suite_calls)" ]; then pass "a mismatched gated landing runs no suite"; else fail "a mismatched gated landing runs no suite" "$(suite_calls)"; fi
}

test_a_gated_at_that_is_no_full_commit_is_a_usage_error() {
  mkrepo
  land --gated-at abc123 "$REPO" patch "line" fresh
  if [ "$RUN_RC" -eq 2 ] && grep_in "$RUN_OUT" -qF "names the full commit the caller's suite passed on"; then
    pass "a --gated-at that is no full commit is a usage error"
  else
    fail "a --gated-at that is no full commit is a usage error" "exit=$RUN_RC" "$RUN_OUT"
  fi
}

test_a_branch_behind_the_main_head_is_refused_before_the_suite() {
  mkrepo
  gate stale
  expect_refused "a branch not rebased onto the main branch's head is refused" "stale is not rebased onto the main branch's head $THIRD"
  if [ -z "$(suite_calls)" ]; then pass "a branch not rebased runs no suite"; else fail "a branch not rebased runs no suite" "$(suite_calls)"; fi
}

test_a_branch_with_uncommitted_changes_is_refused() {
  mkrepo
  echo dirt >"$REPO/fresh-wt/file"
  gate fresh
  expect_refused "a branch whose worktree holds uncommitted changes is refused" "$PHYS/fresh-wt has uncommitted changes"
}

test_a_branch_in_no_worktree_is_refused() {
  mkrepo
  git -C "$REPO" update-ref refs/heads/loose "$THIRD"
  gate loose
  expect_refused "a branch checked out in no worktree is refused" "loose is checked out in no worktree of $REPO"
}

test_a_failing_suite_is_refused() {
  mkrepo
  export FAKE_SUITE_RC=1
  gate fresh
  expect_refused "a branch the full suite fails on is refused" "the full suite failed on fresh (exit 1"
}

test_a_branch_that_moved_during_the_suite_is_refused() {
  mkrepo
  export FAKE_SUITE_MOVES=fresh FAKE_SUITE_MOVE_TO="$SECOND"
  gate fresh
  expect_refused "a branch that moved while the suite ran is refused" "moved while the full suite ran"
}

test_the_script_refuses_a_gated_branch_with_exit_4_and_merges_nothing() {
  mkrepo
  land "$REPO" patch "a line" stale
  if [ "$RUN_RC" -eq 4 ] && grep_in "$RUN_OUT" -qF "stale is not rebased" && ! merged; then
    pass "land-direct.sh exits 4 naming the gate's refusal, merging nothing"
  else
    fail "land-direct.sh exits 4 naming the gate's refusal, merging nothing" "exit=$RUN_RC" "$RUN_OUT"
  fi
}

test_the_script_lands_one_branch_only() {
  mkrepo
  land "$REPO" patch "a line" fresh stale
  if [ "$RUN_RC" -eq 2 ] && grep_in "$RUN_OUT" -qF "name exactly one branch to land, not 2" && [ -z "$(suite_calls)" ]; then
    pass "land-direct.sh refuses more than one branch before gating any"
  else
    fail "land-direct.sh refuses more than one branch before gating any" "exit=$RUN_RC" "$RUN_OUT"
  fi
}

test_the_script_reads_the_version_from_the_lifecycle_config() {
  mkrepo
  land "$REPO" none "a line" fresh
  if [ "$RUN_RC" -eq 3 ] && grep_in "$RUN_OUT" -qF "the lifecycle config of $PHYS versions every landing on main" && [ -z "$(suite_calls)" ]; then
    pass "land-direct.sh reads whether main is versioned from .agent-repl/lifecycle.yaml"
  else
    fail "land-direct.sh reads whether main is versioned from .agent-repl/lifecycle.yaml" "exit=$RUN_RC" "$RUN_OUT"
  fi
}

# The script's one merge runs only behind the gate: a merge the script makes
# before land_gate answers, or a second merge site, fails here.
test_the_script_gates_before_its_only_merge() {
  local gate_line merge_lines
  # shellcheck disable=SC2016 # the pattern names the script's own variables
  gate_line="$(grep -n 'land_gate "\$main" "\$branch"' "$SCRIPT" | cut -d: -f1)"
  merge_lines="$(grep -n 'merge --no-ff' "$SCRIPT" | cut -d: -f1)"
  if [ -n "$gate_line" ] && [ "$(wc -l <<<"$merge_lines")" -eq 1 ] && [ "$merge_lines" -gt "$gate_line" ]; then
    pass "land-direct.sh's one merge comes after its gate"
  else
    fail "land-direct.sh's one merge comes after its gate" "gate at: ${gate_line:-none}" "merges at: $merge_lines"
  fi
}

# mklanded — mkrepo, plus a remediation changelog committed on master as
# FOURTH, the version tag 0.1.0 at THIRD, and `fix` landed as a landing
# lands it: its own commit FIX on top of FOURTH, merged --no-ff into master
# as MERGED, so FIX is in master's history but off its first-parent chain,
# as a landing cut after its merge leaves it. ENTRY is the changelog line a
# landing of `fix` with "the fix" writes.
mklanded() {
  mkrepo
  git -C "$REPO" tag 0.1.0 "$THIRD"
  mkdir -p "$REPO/docs"
  printf '# Remediation changelog\n' >"$REPO/docs/REMEDIATION-CHANGELOG.md"
  (cd "$REPO" && git add -A && git commit -qm changelog)
  FOURTH="$(git -C "$REPO" rev-parse HEAD)"
  echo fixed >"$REPO/fixed"
  (cd "$REPO" && git add -A && git commit -qm fix)
  FIX="$(git -C "$REPO" rev-parse HEAD)"
  git -C "$REPO" update-ref refs/heads/fix "$FIX"
  git -C "$REPO" reset -q --keep "$FOURTH"
  git -C "$REPO" merge --no-ff -q -m "merge(master): fix" fix
  MERGED="$(git -C "$REPO" rev-parse HEAD)"
  CHANGELOG="$REPO/docs/REMEDIATION-CHANGELOG.md"
  ENTRY="fix (landed in queue bypass mode): the fix"
  : >"$FAKE_GIT_LOG"
}

entries() { grep -cF -- "$ENTRY" "$CHANGELOG" || true; }
main_clean() { [ -z "$(git -C "$REPO" status --porcelain)" ]; }
tags_at_head() { git -C "$REPO" tag --points-at HEAD | tr '\n' ' '; }

test_an_already_merged_branch_completes_without_the_gate_or_a_merge() {
  local name="a branch master already holds completes its landing without the gate or a merge"
  mklanded
  land "$REPO" patch "the fix" fix
  if [ "$RUN_RC" -eq 0 ] && grep_in "$RUN_OUT" -qF "fix's tip is already merged into master; completing its landing" &&
    ! grep -qF "test run" "$FAKE_SUITE_CALLS" && ! merged; then
    pass "$name"
  else
    fail "$name" "exit=$RUN_RC" "$RUN_OUT" "calls: $(suite_calls)"
  fi
}

test_an_already_merged_branch_gated_at_its_tip_completes() {
  local name="a branch master already holds, gated at its tip, completes its landing"
  mklanded
  land --gated-at "$FIX" "$REPO" patch "the fix" fix
  if [ "$RUN_RC" -eq 0 ] && grep_in "$RUN_OUT" -qF "completing its landing" && ! merged; then
    pass "$name"
  else
    fail "$name" "exit=$RUN_RC" "$RUN_OUT"
  fi
}

test_an_already_merged_branch_not_at_its_gated_commit_is_refused() {
  local name="a branch master already holds whose tip is not its gated commit is refused at exit 4, completing nothing"
  mklanded
  land --gated-at "$SECOND" "$REPO" patch "the fix" fix
  if [ "$RUN_RC" -eq 4 ] && grep_in "$RUN_OUT" -qF "fix's tip $FIX is not the commit $SECOND its gate passed on" &&
    [ "$(entries)" -eq 0 ] && [ "$(git -C "$REPO" rev-parse HEAD)" = "$MERGED" ] && [ -z "$(tags_at_head)" ]; then
    pass "$name"
  else
    fail "$name" "exit=$RUN_RC" "$RUN_OUT" "entries: $(entries)" "tags at head: $(tags_at_head)"
  fi
}

test_a_completed_landing_appends_and_commits_its_missing_changelog_line() {
  local name="a completed landing appends its missing changelog line once and commits it"
  mklanded
  land "$REPO" patch "the fix" fix
  if [ "$RUN_RC" -eq 0 ] && [ "$(entries)" -eq 1 ] && main_clean && [ "$(git -C "$REPO" rev-parse HEAD)" != "$MERGED" ]; then
    pass "$name"
  else
    fail "$name" "exit=$RUN_RC" "$RUN_OUT" "entries: $(entries)" "status: $(git -C "$REPO" status --porcelain)"
  fi
}

test_a_completed_landing_leaves_a_standing_changelog_line() {
  local name="a landing completed again leaves its standing changelog line, appending none"
  mklanded
  land "$REPO" patch "the fix" fix
  land "$REPO" patch "the fix" fix
  if [ "$RUN_RC" -eq 0 ] && [ "$(entries)" -eq 1 ] && grep_in "$RUN_OUT" -qF "the changelog line stands in docs/REMEDIATION-CHANGELOG.md" && main_clean; then
    pass "$name"
  else
    fail "$name" "exit=$RUN_RC" "$RUN_OUT" "entries: $(entries)"
  fi
}

test_a_completed_landing_commits_the_line_a_cut_run_appended() {
  local name="a completed landing commits the changelog line a cut run appended but never committed"
  mklanded
  printf -- '- 2026-11-27 %s\n' "$ENTRY" >>"$CHANGELOG"
  land "$REPO" patch "the fix" fix
  if [ "$RUN_RC" -eq 0 ] && [ "$(entries)" -eq 1 ] && main_clean &&
    grep_in "$RUN_OUT" -qF "committed the changelog line a cut landing appended to docs/REMEDIATION-CHANGELOG.md"; then
    pass "$name"
  else
    fail "$name" "exit=$RUN_RC" "$RUN_OUT" "entries: $(entries)" "status: $(git -C "$REPO" status --porcelain)"
  fi
}

test_a_completed_landing_tags_its_untagged_head() {
  local name="a completed landing tags its untagged head with the next version"
  mklanded
  land "$REPO" patch "the fix" fix
  if [ "$RUN_RC" -eq 0 ] && [ "$(tags_at_head)" = "0.1.1 " ] && [[ "$RUN_OUT" == *" 0.1.1" ]]; then
    pass "$name"
  else
    fail "$name" "exit=$RUN_RC" "$RUN_OUT" "tags at head: $(tags_at_head)"
  fi
}

test_a_completed_landing_keeps_the_tag_standing_at_its_head() {
  local name="a landing completed again keeps the version tag at its head and prints it, tagging none"
  mklanded
  land "$REPO" patch "the fix" fix
  land "$REPO" patch "the fix" fix
  if [ "$RUN_RC" -eq 0 ] && grep_in "$RUN_OUT" -qF "master's head is tagged 0.1.1 already; the landing keeps it" &&
    [ "$(tags_at_head)" = "0.1.1 " ] && [[ "$RUN_OUT" == *" 0.1.1" ]] &&
    ! git -C "$REPO" rev-parse --verify --quiet refs/tags/0.1.2 >/dev/null; then
    pass "$name"
  else
    fail "$name" "exit=$RUN_RC" "$RUN_OUT" "tags at head: $(tags_at_head)"
  fi
}

test_a_landed_branch_brought_to_the_main_head_completes() {
  local name="a landed branch brought to master's head (its mediator finishing again) completes, appending and tagging nothing new"
  mklanded
  land "$REPO" patch "the fix" fix
  git -C "$REPO" update-ref refs/heads/fix "$(git -C "$REPO" rev-parse HEAD)"
  land "$REPO" patch "the fix" fix
  if [ "$RUN_RC" -eq 0 ] && grep_in "$RUN_OUT" -qF "fix's tip is already merged into master; completing its landing" &&
    [ "$(entries)" -eq 1 ] && [ "$(tags_at_head)" = "0.1.1 " ] && ! merged; then
    pass "$name"
  else
    fail "$name" "exit=$RUN_RC" "$RUN_OUT" "entries: $(entries)" "tags at head: $(tags_at_head)"
  fi
}

test_a_stale_branch_is_refused_not_completed() {
  local name="a branch that is an older commit of master with none of its own is refused at exit 4, landing no changelog line and no tag"
  mklanded
  land "$REPO" patch "the fix" stale
  if [ "$RUN_RC" -eq 4 ] && grep_in "$RUN_OUT" -qF "stale is not rebased onto the main branch's head $MERGED" && ! merged &&
    ! grep -qF "stale (landed in queue bypass mode)" "$CHANGELOG" && [ -z "$(tags_at_head)" ] &&
    [ "$(git -C "$REPO" rev-parse HEAD)" = "$MERGED" ]; then
    pass "$name"
  else
    fail "$name" "exit=$RUN_RC" "$RUN_OUT" "tags at head: $(tags_at_head)"
  fi
}

# record BRANCH — run land_record on BRANCH's landing in REPO, from the
# fresh worktree as a bypass holder's agent runs land-direct.sh. RUN_RC and
# RUN_OUT hold its outcome.
record() {
  set +e
  RUN_OUT="$(cd "$REPO/fresh-wt" && land_record "$REPO" "$1" 2>/dev/null)"
  RUN_RC=$?
  set -e
}

test_a_landing_is_reported_from_the_callers_worktree_at_main_s_head() {
  mkrepo
  record fresh
  if [ "$RUN_RC" -eq 0 ] && [ "$(suite_calls)" = "$REPO/fresh-wt|merge-queue record-landing -repository $REPO -branch fresh -head $THIRD" ]; then
    pass "a landing is reported to the daemon from the caller's worktree, naming the branch and main's head"
  else
    fail "a landing is reported to the daemon from the caller's worktree, naming the branch and main's head" "exit=$RUN_RC" "$RUN_OUT" "calls: $(suite_calls)"
  fi
}

test_a_landing_the_daemon_did_not_record_is_answered_with_its_command() {
  mkrepo
  export FAKE_RECORD_RC=1
  record fresh
  if [ "$RUN_RC" -eq "$LAND_RECORD_UNRECORDED" ] && grep_in "$RUN_OUT" -qF "fresh landed as $THIRD, but the daemon did not record the landing" &&
    grep_in "$RUN_OUT" -qF "agent-repld merge-queue record-landing -repository $REPO -branch fresh -head $THIRD"; then
    pass "a landing the daemon did not record answers 5, naming the head and the command that records it"
  else
    fail "a landing the daemon did not record answers 5, naming the head and the command that records it" "exit=$RUN_RC" "$RUN_OUT"
  fi
}

# The script reports its landing once, after its one merge and before its
# tag, from the directory it was started in: a report before the merge, a
# second report, or one after a cd fails here.
test_the_script_reports_its_landing_once_after_its_merge() {
  local merge_line record_lines tag_line
  merge_line="$(grep -n 'merge --no-ff' "$SCRIPT" | cut -d: -f1)"
  # shellcheck disable=SC2016 # the pattern names the script's own variables
  record_lines="$(grep -n 'land_record "\$main" "\$branch"' "$SCRIPT" | cut -d: -f1)"
  tag_line="$(grep -n 'tag -a' "$SCRIPT" | cut -d: -f1)"
  if [ -n "$record_lines" ] && [ "$(wc -l <<<"$record_lines")" -eq 1 ] && [ "$record_lines" -gt "$merge_line" ] &&
    [ "$record_lines" -lt "$tag_line" ] && ! grep -qE '^[^#]*\bcd ' "$SCRIPT"; then
    pass "land-direct.sh reports its landing once, after its merge and before its tag, without changing directory"
  else
    fail "land-direct.sh reports its landing once, after its merge and before its tag, without changing directory" "merge at: $merge_line" "reports at: ${record_lines:-none}" "tag at: $tag_line"
  fi
}

# 2026-11-28: a landing under concurrent test load outlived the daemon's bound
# with no step's time in its kept log. Every step line is stamped with the
# seconds since the script began, and reports once each step is done.
test_every_step_line_is_stamped_with_its_elapsed_seconds() {
  local stamped unstamped steps
  # shellcheck disable=SC2016 # the pattern names the script's own variables
  stamped="$(grep -c '^log() { echo "\[land-direct\] (+${SECONDS}s) \$\*" >&2; }$' "$SCRIPT")"
  unstamped="$(grep -n 'echo "\[land-direct\]' "$SCRIPT" | grep -v '^[0-9]*:log() ' || true)"
  steps="$(grep -c '^ *log "\(merged\|appended the changelog line\|reported the landing\|tagged\)' "$SCRIPT")"
  if [ "$stamped" -eq 1 ] && [ -z "$unstamped" ] && [ "$steps" -eq 4 ]; then
    pass "land-direct.sh stamps each step's line (merge, changelog, report, tag) with its elapsed seconds"
  else
    fail "land-direct.sh stamps each step's line (merge, changelog, report, tag) with its elapsed seconds" "stamped log(): $stamped" "unstamped: $unstamped" "steps: $steps"
  fi
}

echo "test-land-direct.sh"
for t in $(declare -F | awk '{print $3}' | grep '^test_'); do
  "$t"
done
harness_finish
