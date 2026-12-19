#!/usr/bin/env bash
# Hermetic fixture tests for bin/agent-repl-runtime.
#
# NOTHING REAL RUNS. Every implementation a verb dispatches to, emacsclient and
# `open` are stubs on the AGENT_REPL_RUNTIME_* environment that append what
# they were asked to do to one transcript, so a test reads the exact order of
# the hard bounce's steps. The emacsclient stub keeps "Emacs is running" as a
# file, so a `(kill-emacs)` makes it stop answering exactly as a real quit does.

# Tests run only at background priority: re-exec once through bin/background.sh.
[[ -n ${AGENT_REPL_BACKGROUND_PRIORITY:-} ]] || exec "$(dirname "${BASH_SOURCE[0]}")/background.sh" bash "${BASH_SOURCE[0]}" "$@"

set -euo pipefail
# shellcheck source=/dev/null
. "$(dirname "${BASH_SOURCE[0]}")/lib-grep-in.sh"

THIS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
RUNTIME="$THIS_DIR/agent-repl-runtime"
# The hard bounce asks the running Emacs to hot-load its stale elisp with this form.
MODULE="$(cd "$THIS_DIR/.." && pwd -P)"
RELOAD="emacsclient (progn (unless (fboundp (quote agent-repl-elisp-reload-if-stale)) (load \"$MODULE/lisp/elisp-build.el\" nil t)) (agent-repl-elisp-reload-if-stale \"$MODULE\"))"
TMP="$(cd "$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")" && pwd -P)"
trap 'rm -rf "$TMP"' EXIT
# shellcheck source=lib-harness-report.sh
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)/lib-harness-report.sh"


TRANSCRIPT="$TMP/transcript"
STATE="$TMP/state"
mkdir -p "$STATE"

# An implementation stub: records its name and arguments, exits STUB_EXIT_<NAME>.
make_impl() {
    local name="$1"
    cat >"$TMP/$name" <<EOF
#!/usr/bin/env bash
printf '%s\n' "$name\${*:+ \$*}" >>"$TRANSCRIPT"
code_var="STUB_EXIT_${name//-/_}"
exit "\${!code_var:-0}"
EOF
    chmod +x "$TMP/$name"
}
for impl in build byte-compile bounce doctor readiness logs agent-repld contract-check; do
    make_impl "$impl"
done
# The open stub records itself and exits STUB_EXIT_open, but fails while a
# quit Emacs's process still lingers, as Launch Services answers -600 then.
cat >"$TMP/open" <<EOF
#!/usr/bin/env bash
printf '%s\n' "open\${*:+ \$*}" >>"$TRANSCRIPT"
linger="\$(cat "$STATE/linger" 2>/dev/null || echo 0)"
[ "\$linger" -gt 0 ] && exit 1
exit "\${STUB_EXIT_open:-0}"
EOF
chmod +x "$TMP/open"
cat >"$TMP/pgrep" <<EOF
#!/usr/bin/env bash
# pgrep stub: a quit Emacs's process lingers for \$STATE/linger more looks
# (each look spends one); after that, Emacs's process is up exactly when
# STUB_EMACS_PROCESS is set and the app has been launched.
linger="\$(cat "$STATE/linger" 2>/dev/null || echo 0)"
if [ "\$linger" -gt 0 ]; then
    echo \$((linger - 1)) >"$STATE/linger"
    exit 0
fi
[ -n "\${STUB_EMACS_PROCESS:-}" ] && grep -q '^open' "$TRANSCRIPT"
EOF
chmod +x "$TMP/pgrep"

cat >"$TMP/emacsclient" <<EOF
#!/usr/bin/env bash
# emacsclient stub: answers only while \$STATE/running exists.
[ -f "$STATE/running" ] || exit 1
form="\${2:-}"
case "\$form" in
    t) exit 0 ;;
    "(kill-emacs)")
        printf 'emacsclient kill-emacs\n' >>"$TRANSCRIPT"
        [ -n "\${STUB_NEVER_EXITS:-}" ] || rm -f "$STATE/running"
        exit 0 ;;
    *mapconcat*) printf '"%s"\n' "\${STUB_UNSAVED:-}" ;;
    *agent-repl-elisp-hot-load*) printf 'emacsclient %s\n' "\$form" >>"$TRANSCRIPT"; printf 't\n' ;;
    *reload-if-stale*)
        printf 'emacsclient %s\n' "\$form" >>"$TRANSCRIPT"
        printf '"%s"\n' "\${STUB_RELOAD:-current}" ;;
esac
EOF
chmod +x "$TMP/emacsclient"

export AGENT_REPL_RUNTIME_BUILD="$TMP/build"
export AGENT_REPL_RUNTIME_BYTE_COMPILE="$TMP/byte-compile"
export AGENT_REPL_RUNTIME_BOUNCE="$TMP/bounce"
export AGENT_REPL_RUNTIME_DOCTOR="$TMP/doctor"
export AGENT_REPL_RUNTIME_READINESS="$TMP/readiness"
export AGENT_REPL_RUNTIME_CONTRACT_CHECK="$TMP/contract-check"
export AGENT_REPL_RUNTIME_LOGS="$TMP/logs"
export AGENT_REPL_RUNTIME_AGENT_REPLD="$TMP/agent-repld"
export AGENT_REPL_RUNTIME_EMACSCLIENT="$TMP/emacsclient"
export AGENT_REPL_RUNTIME_OPEN="$TMP/open"
export AGENT_REPL_RUNTIME_EMACS_APP="/Applications/Zettel Emacs.app"
export AGENT_REPL_RUNTIME_QUIT_WAIT=2
export AGENT_REPL_RUNTIME_LAUNCH_ATTEMPTS=2
export AGENT_REPL_RUNTIME_PGREP="$TMP/pgrep"

# reset puts the fixture back to "Emacs is running, nothing has run yet".
reset() {
    : >"$TRANSCRIPT"
    touch "$STATE/running"
    rm -f "$STATE/linger"
    unset STUB_RELOAD STUB_UNSAVED STUB_NEVER_EXITS STUB_EXIT_byte_compile STUB_EXIT_bounce STUB_EXIT_open STUB_EMACS_PROCESS STUB_EXIT_contract_check
}

# expect_transcript NAME EXPECTED compares the whole transcript.
expect_transcript() {
    local got
    got="$(cat "$TRANSCRIPT")"
    if [ "$got" = "$2" ]; then pass "$1"; else fail "$1 (got: $(printf '%s' "$got" | tr '\n' '|'))"; fi
}

echo "agent-repl-runtime: pass-through verbs"
for pair in "build:build --force daemon" "byte-compile:byte-compile" "doctor:doctor --json" \
            "readiness:readiness" "logs:logs --tally" "call:agent-repld call DaemonHealth"; do
    reset
    verb="${pair%%:*}"
    want="${pair#*:}"
    # shellcheck disable=SC2086
    args=""
    [[ "$want" == *" "* ]] && args="${want#* }"
    [ "$verb" = "call" ] && args="DaemonHealth"
    # shellcheck disable=SC2086
    "$RUNTIME" "$verb" $args >/dev/null 2>&1
    expect_transcript "$verb dispatches to its implementation with its arguments" "$want"
done

echo "agent-repl-runtime: bounce"
reset
"$RUNTIME" bounce >/dev/null 2>&1
expect_transcript "bounce runs the bounce and touches no Emacs" "bounce"

reset
if "$RUNTIME" bounce --soft >/dev/null 2>&1; then fail "bounce refuses an unknown argument"; else pass "bounce refuses an unknown argument"; fi

echo "agent-repl-runtime: bounce --hard"
reset
"$RUNTIME" bounce --hard >/dev/null 2>&1
expect_transcript "a hard bounce byte-compiles, hot-loads stale elisp, bounces, quits Emacs and relaunches it, in order" \
"byte-compile
contract-check
$RELOAD
bounce
emacsclient kill-emacs
open -a /Applications/Zettel Emacs.app"

reset
export STUB_RELOAD=failed
if "$RUNTIME" bounce --hard >/dev/null 2>&1; then fail "a failed elisp hot load fails the hard bounce"; else pass "a failed elisp hot load fails the hard bounce"; fi
expect_transcript "a failed elisp hot load stops before the bounce" "byte-compile
contract-check
$RELOAD"

reset
export STUB_RELOAD=reloaded
"$RUNTIME" bounce --hard >/dev/null 2>&1
expect_transcript "a hot-loaded Emacs goes on to the bounce" "byte-compile
contract-check
$RELOAD
bounce
emacsclient kill-emacs
open -a /Applications/Zettel Emacs.app"

reset
export STUB_RELOAD=other-root
"$RUNTIME" bounce --hard >/dev/null 2>&1
expect_transcript "an Emacs on another checkout's elisp is bounced as it is" "byte-compile
contract-check
$RELOAD
bounce
emacsclient kill-emacs
open -a /Applications/Zettel Emacs.app"

reset
export STUB_EXIT_contract_check=1
"$RUNTIME" bounce --hard >/dev/null 2>&1
expect_transcript "a moved wire contract skips the early hot load and still bounces" "byte-compile
contract-check
bounce
emacsclient kill-emacs
open -a /Applications/Zettel Emacs.app"

reset
export STUB_EXIT_contract_check=2
"$RUNTIME" bounce --hard >/dev/null 2>&1
expect_transcript "an unknown contract is treated as moved" "byte-compile
contract-check
bounce
emacsclient kill-emacs
open -a /Applications/Zettel Emacs.app"

reset
export STUB_UNSAVED="notes.org"
if "$RUNTIME" bounce --hard >/dev/null 2>&1; then fail "a hard bounce refuses while Emacs holds unsaved files"; else pass "a hard bounce refuses while Emacs holds unsaved files"; fi
expect_transcript "a refused hard bounce runs nothing" ""

reset
export STUB_EXIT_byte_compile=1
if "$RUNTIME" bounce --hard >/dev/null 2>&1; then fail "a byte-compile failure fails the hard bounce"; else pass "a byte-compile failure fails the hard bounce"; fi
expect_transcript "a byte-compile failure stops before the bounce" "byte-compile"

reset
export STUB_EXIT_bounce=1
if "$RUNTIME" bounce --hard >/dev/null 2>&1; then fail "a bounce failure fails the hard bounce"; else pass "a bounce failure fails the hard bounce"; fi
expect_transcript "a bounce failure leaves Emacs running" "byte-compile
contract-check
$RELOAD
bounce"

reset
rm -f "$STATE/running"
"$RUNTIME" bounce --hard >/dev/null 2>&1
expect_transcript "with no Emacs running, a hard bounce only launches it" "byte-compile
bounce
open -a /Applications/Zettel Emacs.app"

reset
export STUB_NEVER_EXITS=1
if "$RUNTIME" bounce --hard >/dev/null 2>&1; then fail "an Emacs that will not exit fails the hard bounce"; else pass "an Emacs that will not exit fails the hard bounce"; fi
expect_transcript "an Emacs that will not exit is not relaunched beside itself" "byte-compile
contract-check
$RELOAD
bounce
emacsclient kill-emacs"

reset
export STUB_EXIT_open=1 STUB_EMACS_PROCESS=1
if "$RUNTIME" bounce --hard >/dev/null 2>&1; then pass "a launch the launcher misreports, with Emacs up, is a launch"; else fail "a launch the launcher misreports, with Emacs up, is a launch"; fi
expect_transcript "a misreported launch is not retried" "byte-compile
contract-check
$RELOAD
bounce
emacsclient kill-emacs
open -a /Applications/Zettel Emacs.app"

reset
export STUB_EXIT_open=1
if "$RUNTIME" bounce --hard >/dev/null 2>&1; then fail "a launch that never brings Emacs up fails the hard bounce"; else pass "a launch that never brings Emacs up fails the hard bounce"; fi
expect_transcript "a failed launch is retried up to its bound" "byte-compile
contract-check
$RELOAD
bounce
emacsclient kill-emacs
open -a /Applications/Zettel Emacs.app
open -a /Applications/Zettel Emacs.app"

reset
echo 2 >"$STATE/linger"
if "$RUNTIME" bounce --hard >/dev/null 2>&1; then pass "a hard bounce relaunches once the quit Emacs's process has left"; else fail "a hard bounce relaunches once the quit Emacs's process has left"; fi
expect_transcript "a launch waits out the quit Emacs's lingering process instead of retrying into it" "byte-compile
contract-check
$RELOAD
bounce
emacsclient kill-emacs
open -a /Applications/Zettel Emacs.app"

reset
echo 99 >"$STATE/linger"
if "$RUNTIME" bounce --hard >/dev/null 2>&1; then fail "an Emacs process that never leaves fails the hard bounce"; else pass "an Emacs process that never leaves fails the hard bounce"; fi
expect_transcript "an Emacs process that never leaves is not relaunched beside itself" "byte-compile
contract-check
$RELOAD
bounce
emacsclient kill-emacs"

echo "agent-repl-runtime: deploy and hot-reload"
reset
"$RUNTIME" deploy -force >/dev/null 2>&1
expect_transcript "deploy dispatches to the daemon's deploy verb" "agent-repld deploy -force"

reset
mkdir -p "$TMP/lisp"
: >"$TMP/lisp/panels.el"
"$RUNTIME" hot-reload "$TMP/lisp/panels.el" >/dev/null 2>&1
expect_transcript "hot-reload loads the file into the running Emacs, applying its changed defaults" "emacsclient (progn (unless (fboundp (quote agent-repl-elisp-hot-load)) (load \"$MODULE/lisp/elisp-build.el\" nil t)) (agent-repl-elisp-hot-load (list \"$TMP/lisp/panels.el\")))"

reset
: >"$TMP/lisp/input.el"
"$RUNTIME" hot-reload "$TMP/lisp/panels.el" "$TMP/lisp/input.el" >/dev/null 2>&1
expect_transcript "hot-reload loads every file in one form, in order" "emacsclient (progn (unless (fboundp (quote agent-repl-elisp-hot-load)) (load \"$MODULE/lisp/elisp-build.el\" nil t)) (agent-repl-elisp-hot-load (list \"$TMP/lisp/panels.el\" \"$TMP/lisp/input.el\")))"

reset
: >"$TMP/lisp/test-panels.el"
if "$RUNTIME" hot-reload "$TMP/lisp/panels.el" "$TMP/lisp/test-panels.el" >/dev/null 2>&1; then
    fail "hot-reload refuses a test file"
else
    pass "hot-reload refuses a test file"
fi
expect_transcript "a refused hot-reload loads nothing, not even the files before the test file" ""

reset
if "$RUNTIME" hot-reload "$TMP/lisp/missing.el" >/dev/null 2>&1; then fail "hot-reload refuses a missing file"; else pass "hot-reload refuses a missing file"; fi

reset
rm -f "$STATE/running"
if "$RUNTIME" hot-reload "$TMP/lisp/panels.el" >/dev/null 2>&1; then fail "hot-reload refuses with no running Emacs"; else pass "hot-reload refuses with no running Emacs"; fi

echo "agent-repl-runtime: refusals"
reset
if "$RUNTIME" no-such-verb >/dev/null 2>&1; then fail "an unknown verb is refused"; else pass "an unknown verb is refused"; fi

reset
if AGENT_REPL_RUNTIME_AGENT_REPLD="$TMP/missing" "$RUNTIME" call DaemonHealth >/dev/null 2>&1; then
    fail "call without a daemon binary is refused"
else
    pass "call without a daemon binary is refused"
fi

reset
if grep_in "$("$RUNTIME" help)" -q 'bounce --hard'; then pass "help lists the verbs"; else fail "help lists the verbs"; fi
if [ "$(grep -c 'lisp/elisp-build.el' "$RUNTIME")" -eq 1 ]; then
    pass "every elisp-build call is built by the one form"
else
    fail "every elisp-build call is built by the one form"
fi

harness_finish
