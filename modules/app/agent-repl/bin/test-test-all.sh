#!/usr/bin/env bash
#
# Hermetic tests for test-all.sh, the entry point that builds the test runner
# (../testrun) and runs it under the git-state net.
#
# Everything test-all.sh used to do itself -- the roster, --suites, --record,
# the summaries, the regression report -- now lives in testrun and is tested
# there (testrun/internal/cli). What remains here is the wrapper's own
# contract, exercised against stubs: a fake `go` that "builds" a recording
# testrun, and a recording stand-in for safe-test-run.sh.

# Tests run only at background priority: re-exec once through bin/background.sh.
[[ -n ${AGENT_REPL_BACKGROUND_PRIORITY:-} ]] || exec "$(dirname "${BASH_SOURCE[0]}")/background.sh" bash "${BASH_SOURCE[0]}" "$@"

set -euo pipefail

THIS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
SCRIPT_SRC="$THIS_DIR/test-all.sh"
REAL_SAFE_TEST_RUN="$(cd "$THIS_DIR/../../../.." && pwd)/.claude/safe-test-run.sh"
CSVHeader="run_id,recorded_at_utc,commit,branch,suite,duration_seconds,measure"
# shellcheck source=/dev/null
. "$THIS_DIR/lib-fake-git-fixture.sh"

# shellcheck source=lib-harness-report.sh
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)/lib-harness-report.sh"

# make_tree lays out a fake repository: the real test-all.sh, recording
# stand-ins for the two wrappers, and a stub `go` whose `build -o OUT` writes a
# testrun that logs its arguments and exits with $STUB_TESTRUN_EXIT.
make_tree() {
    local tree="$1"
    local module="$tree/modules/app/agent-repl"
    mkdir -p "$module/bin" "$module/testrun" "$tree/.claude" "$tree/stubs"
    cp "$SCRIPT_SRC" "$module/bin/test-all.sh"

    cat >"$tree/.claude/safe-test-run.sh" <<'EOF'
#!/usr/bin/env bash
printf 'safe %s\n' "$1" >>"$STUB_LOG"
[ "$1" = "--" ] || exit 99
shift
exec "$@"
EOF
    cat >"$tree/stubs/go" <<'EOF'
#!/usr/bin/env bash
printf 'go %s (in %s)\n' "$*" "$PWD" >>"$STUB_LOG"
[ "${STUB_GO_FAIL:-0}" = 1 ] && { printf '%s\n' "${STUB_GO_ERRORS:-stub go: compile error}" >&2; exit 1; }
[ "$1" = build ] && [ "$2" = -o ] || exit 98
cat >"$3" <<'INNER'
#!/usr/bin/env bash
printf 'testrun %s\n' "$*" >>"$STUB_LOG"
printf 'marker=%s\n' "${AGENT_REPL_TEST_ALL_LOGGED:-}" >>"$STUB_LOG"
printf 'runlog=%s\n' "${AGENT_REPL_TEST_RUN_LOG:-}" >>"$STUB_LOG"
printf 'eventsenv=%s\n' "${AGENT_REPL_TEST_EVENTS_FILE:-}" >>"$STUB_LOG"
echo "stub testrun output"
# A recording run stages its rows where --record-out says, as testrun does;
# any other run leaves the path unwritten.
recording=0 prev="" out=""
for a in "$@"; do
    [ "$a" = --record ] && recording=1
    [ "$prev" = --record-out ] && out="$a"
    prev="$a"
done
[ "$recording" = 1 ] && [ -n "$out" ] && : >"$out"
prev=""
for a in "$@"; do
    [ "$prev" = --events-fd ] && printf 'stub events\n' >&"$a"
    prev="$a"
done
exit "${STUB_TESTRUN_EXIT:-0}"
INNER
chmod +x "$3"
EOF
    chmod +x "$module/bin/test-all.sh" \
        "$tree/.claude/safe-test-run.sh" "$tree/stubs/go"
}

run_test_all() {
    local tree="$1" path="$2"
    shift 2
    STUB_LOG="$tree/stub.log"
    : >"$STUB_LOG"
    set +e
    PATH="$path" STUB_LOG="$STUB_LOG" AGENT_REPL_TEST_LOG_ROOT="$tree/test-runs" \
        STUB_GO_FAIL="${STUB_GO_FAIL:-0}" STUB_GO_ERRORS="${STUB_GO_ERRORS:-}" STUB_TESTRUN_EXIT="${STUB_TESTRUN_EXIT:-0}" \
        "$tree/modules/app/agent-repl/bin/test-all.sh" "$@" \
        >"$tree/stdout" 2>"$tree/stderr"
    RUN_RC=$?
    set -e
}

stub_path() { printf '%s:/usr/bin:/bin' "$1/stubs"; }

# ---- Integration: the real git-state net around a --record run -----------
#
# The defect this guards: `testrun run --record` used to append its own row
# to test_time.csv from INSIDE .claude/safe-test-run.sh's net, so the net's
# post-run snapshot saw a tracked file it hadn't seen before the run --
# DRIFT DETECTED, a checkpoint tag preserved, exit 2, forever, for a run that
# did exactly what --record is documented to do.
#
# These cases run the REAL safe-test-run.sh (never stubbed) against a fake
# `git` (bin/fake-git.sh, with the real reference-transaction hook), plus a stub testrun
# that models the staging/finishing split precisely enough to prove the
# timing: its `run` subcommand writes ONLY to --record-out (a path outside
# the checkout), and can simulate a suite failure or a HEAD moving mid-run;
# its `finish-record` subcommand is the only thing that ever appends to the
# module's test_time.csv, and test-all.sh never calls it from inside "safe
# --". NO REAL GIT RUNS, and nothing here touches the real test_time.csv.

make_real_net_tree() {
    local tree="$1"
    local repo="$tree/repo"
    local module="$repo/modules/app/agent-repl"
    mkdir -p "$module/bin" "$module/testrun" "$module/lisp" "$repo/.claude" "$tree/stubs"
    cp "$SCRIPT_SRC" "$module/bin/test-all.sh"
    cp "$REAL_SAFE_TEST_RUN" "$repo/.claude/safe-test-run.sh"
    # safe-test-run.sh checks this file exists even in `--` command mode.
    : >"$module/lisp/test-agent-repl.el"
    printf '%s\n' "$CSVHeader" >"$module/test_time.csv"

    # The checkout is a bin/fake-git.sh repository with the real
    # reference-transaction hook installed, as .claude/test-safe-test-run.sh's
    # are: the net journals the run's refs through the hook itself.
    "$THIS_DIR/fake-git.sh" --install "$tree/stubs/git"
    PATH="$tree/stubs:/usr/bin:/bin" git -C "$repo" init
    PATH="$tree/stubs:/usr/bin:/bin" git -C "$repo" add -A
    PATH="$tree/stubs:/usr/bin:/bin" git -C "$repo" commit -m base
    install_checked_in_hook "$repo" reference-transaction

    # The stub testrun: `run` stages to --record-out only (and can simulate a
    # suite failure or HEAD moving); `finish-record` is the only thing that
    # appends to the real test_time.csv.
    cat >"$tree/stubs/go" <<'EOF'
#!/usr/bin/env bash
[ "$1" = build ] && [ "$2" = -o ] || exit 98
cat >"$3" <<'INNER'
#!/usr/bin/env bash
set -euo pipefail
printf 'testrun %s\n' "$*" >>"$STUB_LOG"
sub="$1"; shift
RECORD_OUT="" MODULE="" RECORDING=0
prev=""
for a in "$@"; do
    [ "$a" = "--record" ] && RECORDING=1
    [ "$prev" = "--record-out" ] && RECORD_OUT="$a"
    [ "$prev" = "--module" ] && MODULE="$a"
    prev="$a"
done
case "$sub" in
    run)
        if [ "${STUB_MOVE_HEAD:-0}" = 1 ]; then
            (cd "$MODULE" && echo moved >moved && git add -A && git commit -m moved)
        fi
        [ "${STUB_RUN_EXIT:-0}" != 0 ] && exit "$STUB_RUN_EXIT"
        [ "$RECORDING" = 1 ] && [ -n "$RECORD_OUT" ] && printf '{"RunID":"run1","Branch":"main","Commit":"1111111111111111111111111111111111111111","Rows":[{"RunID":"run1","RecordedAt":"t","Commit":"1111111111111111111111111111111111111111","Branch":"main","Suite":"ert","Seconds":1.000,"Measure":"unit-wall-sum"}]}' >"$RECORD_OUT"
        exit 0
        ;;
    finish-record)
        printf 'run1,t,1111111111111111111111111111111111111111,main,ert,1.000,unit-wall-sum\n' >>"$MODULE/test_time.csv"
        exit 0
        ;;
esac
INNER
chmod +x "$3"
EOF
    chmod +x "$module/bin/test-all.sh" \
        "$repo/.claude/safe-test-run.sh" "$tree/stubs/go"
}

# run_test_all_real_net runs test-all.sh through the REAL safe-test-run.sh
# and the fake git above; the checkout's refs are in REFS, RC/OUT in
# RUN_RC/RUN_OUT.
run_test_all_real_net() {
    local tree="$1"
    shift
    REFS="$tree/repo/.fakegit/refs"
    STUB_LOG="$tree/stub.log"
    : >"$STUB_LOG"
    set +e
    RUN_OUT="$(cd "$tree/repo" && PATH="$tree/stubs:/usr/bin:/bin" STUB_LOG="$STUB_LOG" \
        AGENT_REPL_TEST_LOG_ROOT="$tree/test-runs" \
        STUB_RUN_EXIT="${STUB_RUN_EXIT:-0}" STUB_MOVE_HEAD="${STUB_MOVE_HEAD:-0}" \
        bash "$tree/repo/modules/app/agent-repl/bin/test-all.sh" "$@" 2>&1)"
    RUN_RC=$?
    set -e
}

test_integration_clean_record_run_exits_0_with_no_tag() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_real_net_tree "$tree"
    run_test_all_real_net "$tree" --record
    if [ "$RUN_RC" -eq 0 ] \
        && [ "$(cat "$tree/repo/modules/app/agent-repl/test_time.csv")" = "$(printf '%s\nrun1,t,1111111111111111111111111111111111111111,main,ert,1.000,unit-wall-sum' "$CSVHeader")" ] \
        && [ -z "$(grep '^refs/tags/agent-repl-test-checkpoint-' "$REFS" 2>/dev/null || true)" ]; then
        pass "a clean --record run exits 0, records the row, and leaves no checkpoint tag"
    else
        fail "a clean --record run exits 0, records the row, and leaves no checkpoint tag" \
            "rc=$RUN_RC refs=$(cat "$REFS" 2>/dev/null) csv=$(cat "$tree/repo/modules/app/agent-repl/test_time.csv") out=$RUN_OUT"
    fi
    rm -rf "$tree"
}

test_integration_real_drift_during_record_run_is_still_caught() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_real_net_tree "$tree"
    STUB_MOVE_HEAD=1 run_test_all_real_net "$tree" --record
    if [ "$RUN_RC" -eq 2 ] \
        && [[ "$RUN_OUT" == *"DRIFT DETECTED"* ]] \
        && [[ "$RUN_OUT" == *"refs this run's own git moved"* ]] \
        && [ -n "$(grep '^refs/tags/agent-repl-test-checkpoint-' "$REFS" 2>/dev/null || true)" ] \
        && [ "$(cat "$tree/repo/modules/app/agent-repl/test_time.csv")" = "$CSVHeader" ]; then
        pass "a HEAD moved by something other than the record write is still caught, and nothing is recorded"
    else
        fail "real drift during a --record run is still caught" \
            "rc=$RUN_RC refs=$(cat "$REFS" 2>/dev/null) csv=$(cat "$tree/repo/modules/app/agent-repl/test_time.csv") out=$RUN_OUT"
    fi
    rm -rf "$tree"
}

test_integration_failed_suite_records_nothing() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_real_net_tree "$tree"
    STUB_RUN_EXIT=1 run_test_all_real_net "$tree" --record
    if [ "$RUN_RC" -eq 1 ] \
        && ! grep -q '^testrun finish-record ' "$STUB_LOG" \
        && [ "$(cat "$tree/repo/modules/app/agent-repl/test_time.csv")" = "$CSVHeader" ] \
        && [ -z "$(grep '^refs/tags/agent-repl-test-checkpoint-' "$REFS" 2>/dev/null || true)" ]; then
        pass "a failed suite under the real net records nothing and leaves no checkpoint"
    else
        fail "a failed suite under the real net records nothing" \
            "rc=$RUN_RC csv=$(cat "$tree/repo/modules/app/agent-repl/test_time.csv") out=$RUN_OUT"
    fi
    rm -rf "$tree"
}

test_integration_moved_commit_during_record_run_records_nothing() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_real_net_tree "$tree"
    # The commit moves mid-run (simulated by the stub testrun moving the fake
    # git HEAD): the net's ref journal attributes the move to the run's own
    # git and catches it, and finish-record never runs.
    STUB_MOVE_HEAD=1 run_test_all_real_net "$tree" --record
    if [ "$RUN_RC" -eq 2 ] \
        && ! grep -q '^testrun finish-record ' "$STUB_LOG" \
        && [ "$(cat "$tree/repo/modules/app/agent-repl/test_time.csv")" = "$CSVHeader" ]; then
        pass "a commit that moves during a --record run records nothing"
    else
        fail "a commit that moves during a --record run records nothing" \
            "rc=$RUN_RC csv=$(cat "$tree/repo/modules/app/agent-repl/test_time.csv") out=$RUN_OUT"
    fi
    rm -rf "$tree"
}

test_runs_testrun_inside_the_git_net() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    run_test_all "$tree" "$(stub_path "$tree")" --suites ert,daemon
    local module want record_out
    module="$(cd "$tree/modules/app/agent-repl" && pwd)"
    record_out="$(sed -n 's/^testrun run .*--record-out \(.*\)$/\1/p' "$STUB_LOG")"
    want="$(printf 'safe --\ntestrun run --module %s --suites ert,daemon --record-out %s' "$module" "$record_out")"
    if [ "$RUN_RC" -eq 0 ] && [ -n "$record_out" ] && [ "$(grep -v -e '^go ' -e '^marker=' -e '^runlog=' -e '^eventsenv=' "$STUB_LOG")" = "$want" ]; then
        pass "testrun runs under the git net, with every argument"
    else
        fail "wrapper order or arguments (rc=$RUN_RC): $(cat "$STUB_LOG")"
    fi
    rm -rf "$tree"
}

test_record_stages_inside_the_net_then_finishes_outside_it() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    run_test_all "$tree" "$(stub_path "$tree")" --suites ert,daemon --record
    local module
    module="$(cd "$tree/modules/app/agent-repl" && pwd)"
    # finish-record is a SEPARATE testrun invocation, outside "safe --": the
    # whole point of the split is that committing this run's own history
    # never happens from inside the git-state net. Both calls share one
    # --record-out path.
    local run_line finish_line record_out
    run_line="$(grep '^testrun run ' "$STUB_LOG")"
    finish_line="$(grep '^testrun finish-record ' "$STUB_LOG")"
    record_out="$(printf '%s' "$run_line" | sed -n 's/.*--record-out \(.*\)$/\1/p')"
    if [ "$RUN_RC" -eq 0 ] \
        && [ "$run_line" = "testrun run --module $module --suites ert,daemon --record --record-out $record_out" ] \
        && [ "$finish_line" = "testrun finish-record --module $module --record-out $record_out" ] \
        && [[ "$(grep -c '^safe --$' "$STUB_LOG")" -eq 1 ]]; then
        pass "a --record run stages inside the net and finishes in a separate call outside it"
    else
        fail "record staging/finishing split (rc=$RUN_RC)" "$(cat "$STUB_LOG")"
    fi
    rm -rf "$tree"
}

test_an_events_file_is_the_runners_events_stream() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    AGENT_REPL_TEST_EVENTS_FILE="$tree/events.pb" run_test_all "$tree" "$(stub_path "$tree")" --suites daemon
    local run_line
    run_line="$(grep '^testrun run ' "$STUB_LOG")"
    if [ "$RUN_RC" -eq 0 ] && [[ "$run_line" == *"--suites daemon --events-fd 9 --record-out "* ]] \
        && [ "$(cat "$tree/events.pb")" = "stub events" ] && grep -qx 'eventsenv=' "$STUB_LOG"; then
        pass "AGENT_REPL_TEST_EVENTS_FILE hands the runner its events stream as --events-fd, written to the file, and the runner does not inherit it"
    else
        fail "an events file (rc=$RUN_RC)" "$run_line / $(cat "$tree/events.pb" 2>&1) / $(cat "$STUB_LOG")"
    fi
    rm -rf "$tree"
}

test_a_run_with_no_events_file_writes_no_events() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    run_test_all "$tree" "$(stub_path "$tree")" --suites daemon
    if [ "$RUN_RC" -eq 0 ] && ! grep -q -- '--events-fd' "$STUB_LOG"; then
        pass "a run with no events file hands the runner no events stream"
    else
        fail "a run with no events file (rc=$RUN_RC)" "$(cat "$STUB_LOG")"
    fi
    rm -rf "$tree"
}

test_a_run_that_records_nothing_never_finishes() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    run_test_all "$tree" "$(stub_path "$tree")" --suites ert
    if [ "$RUN_RC" -eq 0 ] && grep -q '^testrun run .*--record-out ' "$STUB_LOG" && ! grep -q '^testrun finish-record ' "$STUB_LOG"; then
        pass "every run is offered the staging path, and one that staged nothing never calls finish-record"
    else
        fail "a run that records nothing (rc=$RUN_RC)" "$(cat "$STUB_LOG")"
    fi
    rm -rf "$tree"
}

test_a_redundancy_request_runs_the_measurement_inside_the_net() {
    local tree module repo
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    run_test_all "$tree" "$(stub_path "$tree")" --redundancy /req.pb
    module="$(cd "$tree/modules/app/agent-repl" && pwd)"
    repo="$(cd "$tree" && pwd)"
    if [ "$RUN_RC" -eq 0 ] && [ "$(grep -e '^safe ' -e '^testrun ' "$STUB_LOG")" = "$(printf 'safe --\ntestrun redundancy --request /req.pb --repo %s' "$repo")" ] \
        && grep -q "^go build .* (in $module/testrun)$" "$STUB_LOG"; then
        pass "--redundancy builds the runner and runs the request's measurement inside the net"
    else
        fail "--redundancy (rc=$RUN_RC)" "$(cat "$STUB_LOG")"
    fi
    rm -rf "$tree"
}

test_a_redundancy_request_names_exactly_one_file() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    run_test_all "$tree" "$(stub_path "$tree")" --redundancy
    if [ "$RUN_RC" -eq 2 ] && grep -q 'ERROR: --redundancy takes exactly one request file' "$tree/stdout" && ! grep -q '^testrun ' "$STUB_LOG"; then
        pass "--redundancy without its request file is refused before anything runs"
    else
        fail "--redundancy without a file (rc=$RUN_RC)" "$(cat "$STUB_LOG")"
    fi
    rm -rf "$tree"
}

test_a_failed_record_run_never_finishes() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    STUB_TESTRUN_EXIT=1 run_test_all "$tree" "$(stub_path "$tree")" --record
    if [ "$RUN_RC" -eq 1 ] && ! grep -q '^testrun finish-record ' "$STUB_LOG"; then
        pass "a failed --record run never calls finish-record"
    else
        fail "a failed --record run never calls finish-record (rc=$RUN_RC)" "$(cat "$STUB_LOG")"
    fi
    rm -rf "$tree"
}

test_builds_the_runner_from_its_own_tree() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    run_test_all "$tree" "$(stub_path "$tree")"
    if grep -q "^go build -o .*/testrun \. (in $(cd "$tree/modules/app/agent-repl/testrun" && pwd))$" "$STUB_LOG"; then
        pass "the runner is built from the checkout test-all.sh lives in"
    else
        fail "runner build: $(cat "$STUB_LOG")"
    fi
    rm -rf "$tree"
}

test_the_runners_exit_status_is_the_runs() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    STUB_TESTRUN_EXIT=3 run_test_all "$tree" "$(stub_path "$tree")"
    if [ "$RUN_RC" -eq 3 ]; then
        pass "a failing runner fails test-all with its own status"
    else
        fail "runner exit 3 became $RUN_RC"
    fi
    rm -rf "$tree"
}

test_a_failed_build_fails_before_anything_runs() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    STUB_GO_FAIL=1 run_test_all "$tree" "$(stub_path "$tree")"
    if [ "$RUN_RC" -eq 75 ] &&
        grep -q 'ERROR: building the test runner in .*/testrun failed' "$tree/stdout" &&
        ! grep -qE '^(safe|testrun)' "$STUB_LOG"; then
        pass "a runner that does not build fails the run before any suite, as the runner unavailable (75)"
    else
        fail "build failure (rc=$RUN_RC): $(cat "$tree/stdout") / $(cat "$STUB_LOG")"
    fi
    rm -rf "$tree"
}

# failed_build runs test-all.sh in a fresh tree whose `go build` fails
# printing ERRORS, the tree holding the source file testrun/internal/reuse/reuse.go,
# and leaves the run's status in RUN_RC and its tree in FAILED_BUILD_TREE.
failed_build() {
    FAILED_BUILD_TREE="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$FAILED_BUILD_TREE"
    mkdir -p "$FAILED_BUILD_TREE/modules/app/agent-repl/testrun/internal/reuse"
    : >"$FAILED_BUILD_TREE/modules/app/agent-repl/testrun/internal/reuse/reuse.go"
    STUB_GO_FAIL=1 STUB_GO_ERRORS="$1" run_test_all "$FAILED_BUILD_TREE" "$(stub_path "$FAILED_BUILD_TREE")"
}

# A build the compiler rejected at the tree's own source is the tree's
# failure (exit 1, a fixing attempt), never the runner unavailable (75).
test_a_build_the_compiler_rejected_at_the_trees_source_is_the_trees_failure() {
    local name errors
    while IFS='|' read -r name errors; do
        failed_build "$(printf '%b' "$errors")"
        if [ "$RUN_RC" -eq 1 ] &&
            grep -q 'ERROR: the test runner in .*/testrun does not compile' "$FAILED_BUILD_TREE/stdout" &&
            grep -qF 'internal/reuse/reuse.go:252:37' "$FAILED_BUILD_TREE/stdout" &&
            ! grep -qE '^(safe|testrun)' "$STUB_LOG"; then
            pass "$name is the tree's failure (1), with the compiler's report in the run's output"
        else
            fail "$name (rc=$RUN_RC): $(cat "$FAILED_BUILD_TREE/stdout")"
        fi
        rm -rf "$FAILED_BUILD_TREE"
    done <<'CASES'
a call with too few arguments|# agentrepl/testrun/internal/reuse\ninternal/reuse/reuse.go:252:37: not enough arguments in call to addProgramGraphs\n\thave (Deps, *InputSet, roster.Suite, []string)\n\twant (Deps, *InputSet, roster.Suite, []string, placeGo)
a report cut at the compiler's cap|# agentrepl/testrun/internal/reuse\ninternal/reuse/reuse.go:252:37: undefined: placeGo\ninternal/reuse/reuse.go:260:2: undefined: placeGo\ntoo many errors
CASES
}

# Any other failed build is the runner unavailable (75): the host's fault.
test_a_build_that_failed_for_anything_else_is_the_runner_unavailable() {
    local name errors
    while IFS='|' read -r name errors; do
        failed_build "$(printf '%b' "$errors")"
        if [ "$RUN_RC" -eq 75 ] &&
            grep -q 'ERROR: building the test runner in .*/testrun failed' "$FAILED_BUILD_TREE/stdout" &&
            ! grep -q 'does not compile' "$FAILED_BUILD_TREE/stdout" &&
            ! grep -qE '^(safe|testrun)' "$STUB_LOG"; then
            pass "$name is the runner unavailable (75)"
        else
            fail "$name (rc=$RUN_RC): $(cat "$FAILED_BUILD_TREE/stdout")"
        fi
        rm -rf "$FAILED_BUILD_TREE"
    done <<'CASES'
a package that could not be loaded for a full descriptor table|go/src/crypto/tls/handshake_client.go:14:2: open go/src/crypto/internal/fips140/tls13/cast.go: too many open files in system
a positioned line under no package header|internal/reuse/reuse.go:252:37: open internal/reuse/reuse.go: too many open files in system
a diagnostic in a file the tree does not hold|# agentrepl/testrun/internal/reuse\ninternal/elsewhere/gone.go:3:1: undefined: x
a diagnostic at an absolute path|# crypto/tls\n/usr/local/go/src/crypto/tls/conn.go:3:1: undefined: x
an import the compiler could not read|# agentrepl/testrun/internal/reuse\ninternal/reuse/reuse.go:5:2: could not import os (open /cache/os.a: too many open files in system)
a compiler that could not write its output|# agentrepl/testrun/internal/reuse\ncompile: writing output: no space left on device
a header with no diagnostic|# agentrepl/testrun/internal/reuse
a continuation line before any diagnostic|# agentrepl/testrun/internal/reuse\n\thave (Deps)
CASES
}

test_no_go_toolchain_fails_loudly() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    run_test_all "$tree" "/usr/bin:/bin"
    if [ "$RUN_RC" -eq 75 ] && grep -q 'ERROR: go is not on PATH' "$tree/stdout" && [ ! -s "$STUB_LOG" ]; then
        pass "a host without go fails loudly before anything runs, as the runner unavailable (75)"
    else
        fail "missing go (rc=$RUN_RC): $(cat "$tree/stdout")"
    fi
    rm -rf "$tree"
}

# ---- Every run writes its own full log and names it ----------------------

# run_log_of answers the log path the run printed on its first stdout line.
run_log_of() {
    sed -n "1s/^\[agent-repl-tests\] this run's full log: //p" "$1/stdout"
}

test_the_run_names_its_own_log_first() {
    local tree log
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    run_test_all "$tree" "$(stub_path "$tree")"
    log="$(run_log_of "$tree")"
    if [ -n "$log" ] && [[ "$log" == "$tree/test-runs/"*"/test-all.log" ]] && [ -f "$log" ]; then
        pass "the run's first line names its own log, under the log root"
    else
        fail "first line names the run's log" "$(cat "$tree/stdout")"
    fi
    rm -rf "$tree"
}

test_the_run_names_its_log_and_exit_last() {
    local tree log last
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    STUB_TESTRUN_EXIT=3 run_test_all "$tree" "$(stub_path "$tree")"
    log="$(run_log_of "$tree")"
    last="$(sed -n '$p' "$tree/stdout")"
    if [ "$last" = "[agent-repl-tests] exit 3; this run's full log: $log" ]; then
        pass "the run's last line names its exit status and its log"
    else
        fail "last line names exit and log" "last=$last"
    fi
    rm -rf "$tree"
}

test_the_log_holds_the_runners_output() {
    local tree log
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    run_test_all "$tree" "$(stub_path "$tree")"
    log="$(run_log_of "$tree")"
    if grep -qx 'stub testrun output' "$log"; then
        pass "the run's log holds what the runner printed"
    else
        fail "the log holds the runner's output" "$(cat "$log")"
    fi
    rm -rf "$tree"
}

test_the_log_holds_the_scripts_own_errors() {
    local tree log
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    STUB_GO_FAIL=1 run_test_all "$tree" "$(stub_path "$tree")"
    log="$(run_log_of "$tree")"
    if grep -q 'ERROR: building the test runner' "$log"; then
        pass "the run's log holds the script's own error lines"
    else
        fail "the log holds the script's errors" "$(cat "$log")"
    fi
    rm -rf "$tree"
}

test_two_runs_write_two_logs() {
    local tree first second
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    run_test_all "$tree" "$(stub_path "$tree")"
    first="$(run_log_of "$tree")"
    run_test_all "$tree" "$(stub_path "$tree")"
    second="$(run_log_of "$tree")"
    if [ -n "$first" ] && [ -n "$second" ] && [ "$first" != "$second" ] && [ -f "$first" ] && [ -f "$second" ]; then
        pass "two runs write two logs, neither overwriting the other"
    else
        fail "two runs, two logs" "first=$first second=$second"
    fi
    rm -rf "$tree"
}

test_old_run_logs_past_the_keep_are_removed() {
    local tree i kept
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    for ((i = 0; i < 100; i++)); do
        mkdir -p "$tree/test-runs/19700101T0000$(printf '%02d' $((i / 60)))$(printf '%02d' $((i % 60)))Z-1"
    done
    run_test_all "$tree" "$(stub_path "$tree")"
    kept=("$tree/test-runs"/*/)
    if [ "${#kept[@]}" -eq 100 ] && [ ! -d "$tree/test-runs/19700101T000000Z-1" ] && [ -f "$(run_log_of "$tree")" ]; then
        pass "the newest 100 run logs are kept and the oldest past them removed"
    else
        fail "run-log retention" "kept=${#kept[@]}"
    fi
    rm -rf "$tree"
}

test_the_runner_does_not_inherit_the_logging_marker() {
    local tree
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    run_test_all "$tree" "$(stub_path "$tree")"
    if grep -qx 'marker=' "$STUB_LOG"; then
        pass "nothing the run starts inherits the logged-run marker"
    else
        fail "the marker leaked into the runner" "$(cat "$STUB_LOG")"
    fi
    rm -rf "$tree"
}

test_the_runner_is_told_its_log() {
    local tree log
    tree="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$tree"
    run_test_all "$tree" "$(stub_path "$tree")"
    log="$(run_log_of "$tree")"
    if [ -n "$log" ] && grep -qxF "runlog=$log" "$STUB_LOG"; then
        pass "the runner is told the run's log in AGENT_REPL_TEST_RUN_LOG"
    else
        fail "the runner is told its log" "log=$log stub=$(cat "$STUB_LOG")"
    fi
    rm -rf "$tree"
}

test_runs_testrun_inside_the_git_net
test_record_stages_inside_the_net_then_finishes_outside_it
test_an_events_file_is_the_runners_events_stream
test_a_run_with_no_events_file_writes_no_events
test_a_run_that_records_nothing_never_finishes
test_a_redundancy_request_runs_the_measurement_inside_the_net
test_a_redundancy_request_names_exactly_one_file
test_a_failed_record_run_never_finishes
test_builds_the_runner_from_its_own_tree
test_the_runners_exit_status_is_the_runs
test_a_failed_build_fails_before_anything_runs
test_a_build_the_compiler_rejected_at_the_trees_source_is_the_trees_failure
test_a_build_that_failed_for_anything_else_is_the_runner_unavailable
test_no_go_toolchain_fails_loudly
test_integration_clean_record_run_exits_0_with_no_tag
test_integration_real_drift_during_record_run_is_still_caught
test_integration_failed_suite_records_nothing
test_integration_moved_commit_during_record_run_records_nothing
test_the_run_names_its_own_log_first
test_the_run_names_its_log_and_exit_last
test_the_log_holds_the_runners_output
test_the_log_holds_the_scripts_own_errors
test_two_runs_write_two_logs
test_old_run_logs_past_the_keep_are_removed
test_the_runner_does_not_inherit_the_logging_marker
test_the_runner_is_told_its_log

harness_finish
