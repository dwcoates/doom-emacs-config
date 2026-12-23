# lib.sh: what move.sh and rollback.sh share. Sourced, never run.
# shellcheck shell=bash
# shellcheck disable=SC2034  # the scripts that source this read what it sets
OLD_CACHE="$HOME/.cache/zettel"
OLD_STATE="$HOME/.claude-emacs"
OLD_LIBRARY="$HOME/zettel"
BACKUP="$HOME/.cache/zettel-move-backup"
CHECKOUT="$HOME/.config/doom"
MODULE="$CHECKOUT/modules/app/zettel"
EMACS_APP="/Applications/Zettel Emacs.app"
EMACSCLIENT="$EMACS_APP/Contents/MacOS/bin/emacsclient"
SERVICE_PLATFORM=darwin
HERE_MODULE="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd -P)"
# shellcheck source=../../bin/lib-home.sh
. "$HERE_MODULE/bin/lib-home.sh"
# shellcheck source=../../bin/lib-service.sh
. "$HERE_MODULE/bin/lib-service.sh"

say() { printf '[move %s] %s\n' "$(date +%H:%M:%S)" "$*"; }
die() { printf '[move %s] FAILED: %s\n' "$(date +%H:%M:%S)" "$*" >&2; exit 1; }

# wait_until LIMIT WHAT CMD...: run CMD once a second until it succeeds, for
# LIMIT seconds. CMD bounds its own calls (ask).
wait_until() {
    local limit="$1" what="$2" began="$SECONDS"
    shift 2
    until "$@"; do
        [ $((SECONDS - began)) -lt "$limit" ] || return 1
        sleep 1
    done
    say "$what (after $((SECONDS - began))s)"
}

# ask CMD...: run a request to the daemon, ended after 10 seconds. A daemon's
# socket holder accepts connections while no daemon serves, so an unbounded
# request then waits forever. One answers in well under 3s, measured 2026-12-23.
ask() { perl -e 'alarm 10; exec @ARGV or die "$ARGV[0]: $!\n"' "$@"; }

# daemon_processes MODULE_DIR: the pids of the daemons built from MODULE_DIR.
daemon_processes() {
    ps -axo pid=,command= | MODULE_DIR="$1" awk '{ pid = $1; sub(/^ *[0-9]+ /, "") } index($0, ENVIRON["MODULE_DIR"] "/daemon/bin/zettel --") == 1 { print pid }'
}

# installed_labels: the labels of every Zettel service this user has.
installed_labels() {
    local plist
    for plist in "$SERVICE_LAUNCH_AGENTS_DIR"/com.zettel.*.plist "$SERVICE_LAUNCH_AGENTS_DIR"/app.zettel.*.plist; do
        [ -f "$plist" ] && basename "$plist" .plist
    done
    return 0
}

# app_processes HOME_DIR: the pids of the install whose files are in HOME_DIR
# and whose code is the main checkout, chosen by the program each one runs and
# never by an argument that merely names a path of it. What a worktree or a
# person runs is not the install's.
app_processes() {
    ps -axo pid=,command= | awk -v cache="$1" -v module="$MODULE" -v apps="$HOME/Applications/Zettel.app/" '
        { pid = $1; sub(/^ *[0-9]+ /, "") }
        /--chrome-native-host/ { next }
        index($0, cache "/bin/") == 1 || index($0, cache "/node-store/") == 1 || index($0, cache "/ZettelWifi.app/") == 1 ||
        index($0, module "/daemon/bin/zettel --") == 1 || index($0, module "/agent-shim/") == 1 ||
        index($0, "node " module "/agent-shim/") == 1 ||
        index($0, "victoria-metrics -storageDataPath=" cache "/") == 1 ||
        index($0, apps) == 1 { print pid }'
}
no_processes() { [ -z "$(app_processes "$1")" ]; }

# stop_processes HOME_DIR: end what is left of an install, asking first.
stop_processes() {
    local pids
    pids="$(app_processes "$1")"
    [ -n "$pids" ] || return 0
    say "ending: $(tr '\n' ' ' <<<"$pids")"
    # shellcheck disable=SC2086
    kill -TERM $pids 2>/dev/null || true
    if ! wait_until 20 "every process ended" no_processes "$1"; then
        pids="$(app_processes "$1")"
        say "killing what outlived the request: $(tr '\n' ' ' <<<"$pids")"
        # shellcheck disable=SC2086
        kill -KILL $pids 2>/dev/null || true
        wait_until 10 "every process ended" no_processes "$1" || die "processes of $1 are still running"
    fi
}

# unload_services: stop every service, keeping its definition where it is.
unload_services() {
    local label
    while IFS= read -r label; do
        [ -n "$label" ] || continue
        service_held "$label" || continue
        service_stop "$label" || die "launchd did not let go of $label"
        say "unloaded $label"
    done <<<"$(installed_labels)"
}

emacs_down() { ! pgrep -xf "$EMACS_APP/Contents/MacOS/Emacs.*" >/dev/null; }
no_unsaved_files() {
    local unsaved
    emacs_down && return 0
    unsaved="$("$EMACSCLIENT" --eval '(mapconcat (function buffer-name) (seq-filter (lambda (b) (and (buffer-file-name b) (buffer-modified-p b))) (buffer-list)) ", ")')" \
        || die "Emacs does not answer, so its unsaved files cannot be read"
    [ "$unsaved" = '""' ] || die "Emacs holds unsaved files: $unsaved"
}
quit_emacs() {
    if emacs_down; then say "Emacs is not running"; return 0; fi
    no_unsaved_files
    "$EMACSCLIENT" --eval '(kill-emacs)' >/dev/null 2>&1 || true
    wait_until 60 "Emacs quit" emacs_down || die "Emacs did not quit"
}

# clone_entries FROM TO NAME-PATTERN...: clone every entry of FROM into TO but
# those whose name matches a pattern. FROM is left as it stands. A socket is
# no state, and cp has nothing to clone of one.
clone_entries() {
    local from="$1" to="$2" entry name pattern sockets
    shift 2
    mkdir -p "$to"
    while IFS= read -r -d '' entry; do
        name="$(basename "$entry")"
        for pattern in "$@"; do
            # shellcheck disable=SC2053  # the pattern is a glob
            [[ $name == $pattern ]] && continue 2
        done
        sockets="$(find "$entry" -type s -print)"
        [ -z "$sockets" ] || die "$entry holds a socket, which cannot be cloned: $sockets"
        cp -c -R "$entry" "$to/$name" || die "could not clone $entry"
    done < <(find "$from" -mindepth 1 -maxdepth 1 ! -type s -print0)
}

# file_identities ROOT DIR: "relative path TAB identity" of each file under
# ROOT/DIR, the identity spelled as daemon/internal/logsites spells it.
file_identities() {
    (cd "$1" && [ -d "$2" ] && find "$2" -type f -exec stat -f "%N%t%d:%i:%FB" {} +)
}

# rewrite_paths DB OLD_CACHE OLD_STATE NEW_HOME: point the cloned wsm.db DB at
# the cloned files: each log's tally cursor by its clone's identity, so no
# record is counted twice, and each kept run's artifacts by their new path.
rewrite_paths() {
    local db="$1" cache="$2" state="$3" new="$4" map
    map="$(mktemp -d "${TMPDIR:-/tmp}/zettel-move.XXXXXX")"
    file_identities "$cache" log | awk -F'\t' -v r="$cache/" '{print r $1 "\t" $2}' > "$map/old"
    file_identities "$state" logs | awk -F'\t' -v r="$state/" '{print r $1 "\t" $2}' >> "$map/old"
    file_identities "$new" log | awk -F'\t' -v r="$new/" -v o="$cache/" '{print o $1 "\t" r $1 "\t" $2}' > "$map/new"
    file_identities "$new/state" logs | awk -F'\t' -v r="$new/state/" -v o="$state/" '{print o $1 "\t" r $1 "\t" $2}' >> "$map/new"
    sqlite3 -bail "$db" \
        "CREATE TEMP TABLE was(path TEXT PRIMARY KEY, file TEXT);" \
        "CREATE TEMP TABLE now(was_path TEXT PRIMARY KEY, path TEXT, file TEXT);" \
        ".mode ascii" '.separator "\t" "\n"' \
        ".import '$map/old' was" ".import '$map/new' now" \
        "BEGIN;
         UPDATE log_site_cursors SET (file, path) = (SELECT now.file, now.path FROM was JOIN now ON now.was_path = was.path WHERE was.file = log_site_cursors.file)
           WHERE file IN (SELECT was.file FROM was JOIN now ON now.was_path = was.path);
         UPDATE queue_gate_failures SET artifacts = replace(replace(artifacts, '$state/', '$new/state/'), '~/.claude-emacs/', '~' || substr('$new', length('$HOME') + 1) || '/state/');
         UPDATE queue_race_findings SET artifacts = replace(replace(artifacts, '$state/', '$new/state/'), '~/.claude-emacs/', '~' || substr('$new', length('$HOME') + 1) || '/state/');
         COMMIT;" || die "could not rewrite the paths $db holds"
    rm -r "$map"
}
