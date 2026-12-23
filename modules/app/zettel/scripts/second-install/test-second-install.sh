#!/usr/bin/env bash
# Hermetic tests for scripts/second-install/lib.sh. The service manager and
# Emacs are never reached.

# shellcheck disable=SC2329
# SC2329: the tests are found and run by name (declare -F), so shellcheck sees
# no caller for them or their helpers.

[[ -n ${ZETTEL_BACKGROUND_PRIORITY:-} ]] || exec "$(dirname "${BASH_SOURCE[0]}")/../../bin/background.sh" bash "${BASH_SOURCE[0]}" "$@"
set -euo pipefail
THIS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
TMP="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
trap 'rm -rf "$TMP"' EXIT
export HOME="$TMP/user"
unset ZETTEL_HOME ZETTEL_STATE_DIR
# shellcheck source=lib.sh
. "$THIS_DIR/lib.sh"

test_a_wait_ends_at_its_limit() {
    local began="$SECONDS"
    if wait_until 1 "never" false; then return 1; fi
    [ $((SECONDS - began)) -le 3 ]
}
test_an_unanswered_request_is_ended() {
    # The alarm's own bound is shortened, so the case takes a second.
    local body; body="$(declare -f ask)"
    eval "${body/alarm 10/alarm 1}"
    if ask sleep 30 2>/dev/null; then return 1; fi
}
test_every_zettel_service_is_named_by_its_label() {
    SERVICE_LAUNCH_AGENTS_DIR="$TMP/agents"
    mkdir -p "$SERVICE_LAUNCH_AGENTS_DIR"
    touch "$SERVICE_LAUNCH_AGENTS_DIR"/{com.zettel.learn.0a1b2c3d,app.zettel.launcher,com.example.other}.plist
    [ "$(installed_labels | tr '\n' ' ')" = "com.zettel.learn.0a1b2c3d app.zettel.launcher " ]
}

failed=0
for t in $(declare -F | awk '$3 ~ /^test_/ {print $3}'); do
    if (set -e; "$t"); then echo "  PASS: ${t#test_}"; else echo "  FAIL: ${t#test_}"; failed=1; fi
done
exit "$failed"
