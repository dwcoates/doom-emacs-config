#!/usr/bin/env bash
# Hermetic tests for scripts/storage-move/lib.sh: what is cloned, and the paths
# the cloned database holds. The service manager and Emacs are never reached.

# shellcheck disable=SC2329
# SC2329: the tests are found and run by name (declare -F), so shellcheck sees
# no caller for them or their helpers.

[[ -n ${ZETTEL_BACKGROUND_PRIORITY:-} ]] || exec "$(dirname "${BASH_SOURCE[0]}")/../../bin/background.sh" bash "${BASH_SOURCE[0]}" "$@"
set -euo pipefail
THIS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
if [ "$(uname -s)" != Darwin ]; then echo "SKIP: the move is macOS's own (cp -c)"; exit 0; fi
TMP="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
trap 'rm -rf "$TMP"' EXIT
export HOME="$TMP/user"
unset ZETTEL_HOME ZETTEL_STATE_DIR
# shellcheck source=lib.sh
. "$THIS_DIR/lib.sh"

setup() {
    rm -rf "$HOME"
    NEW="$HOME/Library/Application Support/Zettel"
    mkdir -p "$OLD_CACHE/log" "$OLD_STATE/logs" "$OLD_STATE/merge-logs"
    echo one > "$OLD_STATE/logs/daemon.log"
    echo two > "$OLD_CACHE/log/store.log"
    touch "$OLD_CACHE/run.lock"
}
identity() { stat -f '%d:%i:%FB' "$1"; }
rows() { sqlite3 "$NEW/state/wsm.db" "$1"; }
clone_all() {
    clone_entries "$OLD_CACHE" "$NEW" '*.lock'
    clone_entries "$OLD_STATE" "$NEW/state"
}
database() {
    sqlite3 "$OLD_STATE/wsm.db" "CREATE TABLE log_site_cursors(file TEXT PRIMARY KEY, path TEXT, offset INTEGER);
        CREATE TABLE queue_gate_failures(artifacts TEXT); CREATE TABLE queue_race_findings(artifacts TEXT);
        INSERT INTO log_site_cursors VALUES('$(identity "$OLD_STATE/logs/daemon.log")', '$OLD_STATE/logs/daemon.log', 4);
        INSERT INTO log_site_cursors VALUES('$(identity "$OLD_CACHE/log/store.log")', '$OLD_CACHE/log/before-its-rotation.log', 7);
        INSERT INTO log_site_cursors VALUES('gone', '/elsewhere.log', 9);
        INSERT INTO queue_gate_failures VALUES('$OLD_STATE/merge-logs/a.log');
        INSERT INTO queue_race_findings VALUES('~/.claude-emacs/merge-logs/b.log');"
}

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
test_a_daemon_is_known_by_the_module_it_was_built_from() {
    ps() { printf '%s\n' "  11 /m a/daemon/bin/zettel --state-dir /x" "  12 /other/daemon/bin/zettel --state-dir /m a/daemon/bin/zettel --" "  13 /m a/daemon/bin/zettel workspace list"; }
    [ "$(daemon_processes "/m a")" = 11 ]
}
test_a_clone_carries_the_files_and_leaves_the_old_directory() {
    clone_all
    [ "$(cat "$NEW/log/store.log")$(cat "$NEW/state/logs/daemon.log")$(cat "$OLD_CACHE/log/store.log")" = twoonetwo ]
}
test_a_clone_leaves_out_what_a_pattern_names() {
    clone_all
    [ ! -e "$NEW/run.lock" ]
}
test_a_nested_socket_is_refused_by_name() {
    mkdir "$OLD_CACHE/n"
    (cd "$OLD_CACHE/n" && python3 -c 'import socket; socket.socket(socket.AF_UNIX).bind("s")')
    local said
    if said="$( (clone_all) 2>&1)"; then return 1; fi
    [[ $said == *"$OLD_CACHE/n holds a socket"* ]]
}
test_a_cursor_follows_its_log_to_the_clone() {
    database; clone_all
    rewrite_paths "$NEW/state/wsm.db" "$OLD_CACHE" "$OLD_STATE" "$NEW"
    [ "$(rows "SELECT file, path FROM log_site_cursors WHERE offset = 4")" = "$(identity "$NEW/state/logs/daemon.log")|$NEW/state/logs/daemon.log" ]
}
test_a_rotated_logs_cursor_follows_the_file_not_the_name() {
    database; clone_all
    rewrite_paths "$NEW/state/wsm.db" "$OLD_CACHE" "$OLD_STATE" "$NEW"
    [ "$(rows "SELECT path FROM log_site_cursors WHERE offset = 7")" = "$NEW/log/store.log" ]
}
test_a_cursor_of_no_cloned_log_is_left_alone() {
    database; clone_all
    rewrite_paths "$NEW/state/wsm.db" "$OLD_CACHE" "$OLD_STATE" "$NEW"
    [ "$(rows "SELECT file, path FROM log_site_cursors WHERE offset = 9")" = "gone|/elsewhere.log" ]
}
test_kept_artifacts_are_named_in_the_new_home() {
    database; clone_all
    rewrite_paths "$NEW/state/wsm.db" "$OLD_CACHE" "$OLD_STATE" "$NEW"
    [ "$(rows "SELECT artifacts FROM queue_gate_failures UNION ALL SELECT artifacts FROM queue_race_findings")" \
        = "$NEW/state/merge-logs/a.log"$'\n'"~/Library/Application Support/Zettel/state/merge-logs/b.log" ]
}
test_a_database_that_cannot_be_rewritten_stops_the_move() {
    clone_all
    sqlite3 "$NEW/state/wsm.db" "CREATE TABLE other(x)"
    local said
    if said="$( (rewrite_paths "$NEW/state/wsm.db" "$OLD_CACHE" "$OLD_STATE" "$NEW") 2>&1)"; then return 1; fi
    [[ $said == *"could not rewrite the paths"* ]]
}
test_only_the_installs_own_programs_are_its_processes() {
    ps() {
        printf '%s\n' "  1 $OLD_CACHE/bin/zettel-login --socket s" "  2 vim $OLD_CACHE/bin/x" "  3 $MODULE/daemon/bin/zettel --default-config-dir ~" \
            "  4 $HOME/.config/doom-worktrees/w/modules/app/zettel/daemon/bin/zettel --x" "  5 node $MODULE/agent-shim/claude/shim/dist/main.js" \
            "  6 $OLD_CACHE/node-store/s/claude --chrome-native-host" "  7 victoria-metrics -storageDataPath=$OLD_CACHE/metrics/data"
    }
    [ "$(app_processes "$OLD_CACHE" | tr '\n' ' ')" = "1 3 5 7 " ]
}

failed=0
for t in $(declare -F | awk '$3 ~ /^test_/ {print $3}'); do
    setup
    if (set -e; "$t"); then echo "  PASS: ${t#test_}"; else echo "  FAIL: ${t#test_}"; failed=1; fi
done
exit "$failed"
