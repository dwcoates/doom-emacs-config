#!/usr/bin/env bash
# Hermetic fixture tests for bin/store-reset.sh.
#
# NO REAL LAUNCHD AND NO REAL STORE. Every service action goes through a
# launchctl stub on ZETTEL_LAUNCHCTL that records what it was asked to do
# in a transcript file and keeps its own view of which labels are "running" as
# files in a state directory. HOME points the script at a fixture
# store directory, so the live Zettel home is never touched.

# Tests run only at background priority: re-exec once through bin/background.sh.
[[ -n ${ZETTEL_BACKGROUND_PRIORITY:-} ]] || exec "$(dirname "${BASH_SOURCE[0]}")/background.sh" bash "${BASH_SOURCE[0]}" "$@"

set -euo pipefail

THIS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
RESET="$THIS_DIR/store-reset.sh"
TMP="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
trap 'rm -rf "$TMP"' EXIT
# shellcheck source=lib-harness-report.sh
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)/lib-harness-report.sh"


STUB="$TMP/launchctl"
cat >"$STUB" <<'STUB_EOF'
#!/usr/bin/env bash
# launchctl stub. STATE holds one file per label launchd KNOWS, containing that
# service's pid; TRANSCRIPT records every call as "<verb> <label-or-plist>".
#
# IT MODELS KeepAlive, because both real plists set it and that is the whole
# reason this script boots services out rather than killing them: a `kill` here
# is answered by a NEW PID, never by the label going away. Only `bootout`
# removes a label, and only `bootstrap` (of a plist file) brings one back.
#
# STUB_STORE_SOCK, when set, is bound by a bootstrap of the store label unless
# STUB_STORE_DIES_ON_BOOT says the boot fails instead, and STUB_IGNORES_BOOTOUT
# models a service launchd will not let go of.
set -euo pipefail
state="${STUB_STATE:?}"
verb="$1"
last="${!#}"
case "$verb" in
    bootstrap) label="$(basename "$last" .plist)" ;;
    *)         label="${last##*/}" ;;
esac
printf '%s %s\n' "$verb" "$last" >>"${STUB_TRANSCRIPT:?}"
case "$verb" in
    print)
        [ -f "$state/$label" ] || exit 1
        printf '\tpid = %s\n' "$(cat "$state/$label")"
        ;;
    kill)
        # KeepAlive: the process dies and launchd relaunches it at once, so the
        # label is still loaded and its pid has merely changed.
        [ -f "$state/$label" ] || exit 1
        echo $(( $(cat "$state/$label") + 1 )) >"$state/$label"
        ;;
    bootout)
        [ "${STUB_IGNORES_BOOTOUT:-0}" = 1 ] || rm -f "$state/$label"
        ;;
    bootstrap)
        [ -f "$last" ] || exit 1
        echo 4242 >"$state/$label"
        if [ "$label" = com.zettel.shim-store ]; then
            if [ "${STUB_STORE_DIES_ON_BOOT:-0}" = 1 ]; then
                rm -f "$state/$label"
            elif [ -n "${STUB_STORE_SOCK:-}" ]; then
                # BOUND FROM ITS OWN DIRECTORY, BY BASENAME. macOS caps
                # sun_path at ~104 bytes and a mktemp fixture root already
                # spends most of that, so an absolute bind fails where a
                # relative one -- which the kernel measures on its own length
                # -- succeeds.
                mkdir -p "$(dirname "$STUB_STORE_SOCK")"
                rm -f "$STUB_STORE_SOCK"
                ( cd "$(dirname "$STUB_STORE_SOCK")" &&
                  python3 -c 'import socket,sys; s=socket.socket(socket.AF_UNIX); s.bind(sys.argv[1])' \
                      "$(basename "$STUB_STORE_SOCK")" )
            fi
        fi
        ;;
esac
STUB_EOF
chmod +x "$STUB"

SYSTEMCTL_STUB="$TMP/systemctl"
cat >"$SYSTEMCTL_STUB" <<'STUB_EOF'
#!/usr/bin/env bash
# systemctl --user stub. STATE holds one file per ACTIVE unit's label,
# containing its pid; TRANSCRIPT records every call as "<verb> <unit>".
# STUB_IGNORES_STOP models a unit that will not stop, STUB_STORE_DIES_ON_BOOT a
# store that dies as it starts; STUB_STORE_SOCK is bound by a store start.
set -euo pipefail
state="${STUB_STATE:?}"
[ "$1" = --user ] && shift
verb="$1"
unit="${!#}"
label="${unit%.service}"
printf '%s %s\n' "$verb" "$unit" >>"${STUB_TRANSCRIPT:?}"
case "$verb" in
    is-active) [ -f "$state/$label" ] ;;
    show) if [ -f "$state/$label" ]; then cat "$state/$label"; else echo 0; fi ;;
    stop) [ "${STUB_IGNORES_STOP:-0}" = 1 ] || rm -f "$state/$label" ;;
    start)
        echo 4242 >"$state/$label"
        if [ "$label" = com.zettel.shim-store ]; then
            if [ "${STUB_STORE_DIES_ON_BOOT:-0}" = 1 ]; then
                rm -f "$state/$label"
            elif [ -n "${STUB_STORE_SOCK:-}" ]; then
                mkdir -p "$(dirname "$STUB_STORE_SOCK")"
                rm -f "$STUB_STORE_SOCK"
                ( cd "$(dirname "$STUB_STORE_SOCK")" &&
                  python3 -c 'import socket,sys; s=socket.socket(socket.AF_UNIX); s.bind(sys.argv[1])' \
                      "$(basename "$STUB_STORE_SOCK")" )
            fi
        fi
        ;;
esac
STUB_EOF
chmod +x "$SYSTEMCTL_STUB"

# arrange builds one case's world: a fixture cache home with a populated store
# directory and both labels running. It echoes the case root.
arrange() { # CASE-NAME
    local root="$TMP/$1"
    local home platform
    mkdir -p "$root/cache/zettel/store" "$root/cache/zettel/sock" "$root/state" \
             "$root/LaunchAgents"
    # The fixture is the default home of a user of its own, on either platform,
    # so the services carry their plain labels.
    for platform in darwin linux; do
        home="$(. "$THIS_DIR/lib-home.sh"; HOME="$root/home" ZETTEL_SERVICE_PLATFORM="$platform" zettel_home_default)"
        mkdir -p "$(dirname "$home")"
        ln -s "$root/cache/zettel" "$home"
    done
    # The installed plists a bootstrap needs, named exactly as
    # .claude/install.sh installs them.
    printf 'plist\n' >"$root/LaunchAgents/com.zettel.shim-store.plist"
    printf 'plist\n' >"$root/LaunchAgents/com.zettel.shim-claude-sidecar.plist"
    printf 'db\n'  >"$root/cache/zettel/store/events.db"
    printf 'wal\n' >"$root/cache/zettel/store/events.db-wal"
    printf 'shm\n' >"$root/cache/zettel/store/events.db-shm"
    echo 111 >"$root/state/com.zettel.shim-store"
    echo 222 >"$root/state/com.zettel.shim-claude-sidecar"
    : >"$root/transcript"
    echo "$root"
}

# act runs the script against one case root. Extra environment assignments are
# passed as NAME=VALUE arguments before the script's own flags.
act() { # CASE-ROOT [ENV=VAL...] [-- FLAGS...]
    local root="$1"; shift
    local envs=() flags=()
    while [ $# -gt 0 ]; do
        case "$1" in
            --) shift; flags=("$@"); break ;;
            *) envs+=("$1") ;;
        esac
        shift
    done
    env \
        HOME="$root/home" ZETTEL_HOME="" ZETTEL_STATE_DIR="" \
        ZETTEL_SERVICE_PLATFORM=darwin \
        ZETTEL_LAUNCHCTL="$STUB" \
        ZETTEL_LAUNCH_AGENTS_DIR="$root/LaunchAgents" \
        STUB_STATE="$root/state" \
        STUB_TRANSCRIPT="$root/transcript" \
        STUB_STORE_SOCK="$root/cache/zettel/sock/store.sock" \
        ZETTEL_STORE_SOCK_MAX=2 \
        ${envs[@]+"${envs[@]}"} \
        "$RESET" ${flags[@]+"${flags[@]}"} >"$root/out" 2>"$root/err"
}

echo "store-reset.sh: the guard"

# The unset environment refuses and removes nothing.
root="$(arrange guard-unset)"
if act "$root"; then
    fail "an unset ZETTEL_STORE_RESET should refuse"
elif ! grep -q "ZETTEL_STORE_RESET=1" "$root/err"; then
    fail "the refusal should name the variable that lifts it"
elif [ ! -f "$root/cache/zettel/store/events.db" ]; then
    fail "a refused run must remove nothing"
else
    pass "an unset ZETTEL_STORE_RESET refuses and removes nothing"
fi

# An explicit no is a no: the guard is an exact match, not a truthiness test.
root="$(arrange guard-zero)"
if act "$root" ZETTEL_STORE_RESET=0; then
    fail "ZETTEL_STORE_RESET=0 should refuse"
elif [ ! -f "$root/cache/zettel/store/events.db" ]; then
    fail "a refused run must remove nothing"
else
    pass "ZETTEL_STORE_RESET=0 refuses rather than reading as truthy"
fi

echo "store-reset.sh: the reset"

# The whole happy path: the three files go, both services come back.
root="$(arrange reset-happy)"
if ! act "$root" ZETTEL_STORE_RESET=1; then
    fail "the reset should succeed ($(cat "$root/err"))"
elif [ -f "$root/cache/zettel/store/events.db" ] ||
     [ -f "$root/cache/zettel/store/events.db-wal" ] ||
     [ -f "$root/cache/zettel/store/events.db-shm" ]; then
    fail "the database and its -wal/-shm siblings should all be gone"
else
    pass "the database and its -wal/-shm siblings are removed"
fi

# The recorded safe order: the sidecar stops first and starts last, with the
# store's socket in between.
root="$(arrange reset-order)"
act "$root" ZETTEL_STORE_RESET=1 || true
order="$(grep -E '^(bootout|bootstrap) ' "$root/transcript" | awk -F/ '{print $NF}' | tr '\n' '|')"
expected='com.zettel.shim-claude-sidecar|com.zettel.shim-store|com.zettel.shim-store.plist|com.zettel.shim-claude-sidecar.plist|'
if [ "$order" != "$expected" ]; then
    fail "expected the recorded safe order, got: $order"
else
    pass "the sidecar stops first and starts last, the store in between"
fi

# An absent database is the reset's postcondition already holding.
root="$(arrange reset-absent)"
rm -f "$root/cache/zettel/store/events.db" \
      "$root/cache/zettel/store/events.db-wal" \
      "$root/cache/zettel/store/events.db-shm"
if ! act "$root" ZETTEL_STORE_RESET=1; then
    fail "an absent database should not be an error ($(cat "$root/err"))"
elif ! grep -q "removed 0 database file(s)" "$root/out"; then
    fail "an absent database should be reported as nothing removed"
else
    pass "an absent database is not an error"
fi

# --keep-down removes the files and starts nothing.
root="$(arrange reset-keep-down)"
if ! act "$root" ZETTEL_STORE_RESET=1 -- --keep-down; then
    fail "--keep-down should succeed ($(cat "$root/err"))"
elif [ -f "$root/cache/zettel/store/events.db" ]; then
    fail "--keep-down should still remove the database"
elif grep -q '^bootstrap ' "$root/transcript"; then
    fail "--keep-down must start nothing"
else
    pass "--keep-down removes the database and leaves both services stopped"
fi

echo "store-reset.sh: the refusals that protect data"

# A directory at the database path is reported, never removed.
root="$(arrange reset-directory)"
rm -f "$root/cache/zettel/store/events.db"
mkdir -p "$root/cache/zettel/store/events.db/somebody-elses-data"
if act "$root" ZETTEL_STORE_RESET=1; then
    fail "a directory at the database path should be refused"
elif [ ! -d "$root/cache/zettel/store/events.db/somebody-elses-data" ]; then
    fail "a directory at the database path must survive the refusal"
else
    pass "a directory at the database path is reported, never removed"
fi

# A service that will not leave the domain fails loudly, before anything is
# removed.
root="$(arrange reset-wont-stop)"
if act "$root" ZETTEL_STORE_RESET=1 STUB_IGNORES_BOOTOUT=1; then
    fail "a service that never exits should fail the reset"
elif [ ! -f "$root/cache/zettel/store/events.db" ]; then
    fail "nothing may be removed while a service is still running"
else
    pass "a service that will not exit fails the reset with the database intact"
fi

# A store that dies on boot fails, and the sidecar is never started.
root="$(arrange reset-store-dies)"
if act "$root" ZETTEL_STORE_RESET=1 STUB_STORE_DIES_ON_BOOT=1; then
    fail "a store that dies on boot should fail the reset"
elif grep -q '^bootstrap .*com.zettel.shim-claude-sidecar' "$root/transcript"; then
    fail "the sidecar must not be started after the store died"
else
    pass "a store that dies on boot fails and the sidecar is never started"
fi

# A KEPT-ALIVE SERVICE IS NEVER KILLED. `launchctl kill` cannot stop a service
# whose plist sets KeepAlive -- launchd relaunches it with a new pid -- so the
# reset must not reach for one at all.
root="$(arrange reset-no-kill)"
act "$root" ZETTEL_STORE_RESET=1 || true
if grep -q '^kill ' "$root/transcript"; then
    fail "a kept-alive service must be booted out, never killed"
else
    pass "the reset never kills a kept-alive service"
fi

# The service is brought back from the plist it was installed from.
root="$(arrange reset-bootstrap-plist)"
act "$root" ZETTEL_STORE_RESET=1 || true
if ! grep -qx "bootstrap $root/LaunchAgents/com.zettel.shim-store.plist" "$root/transcript"; then
    fail "the store should be bootstrapped from its installed plist, got: $(grep '^bootstrap' "$root/transcript")"
else
    pass "each service is bootstrapped from its installed plist"
fi

# A missing plist is refused while everything is still up.
root="$(arrange reset-missing-plist)"
rm -f "$root/LaunchAgents/com.zettel.shim-claude-sidecar.plist"
if act "$root" ZETTEL_STORE_RESET=1; then
    fail "a missing plist should refuse: the services could not be brought back"
elif grep -q '^bootout ' "$root/transcript"; then
    fail "nothing may be booted out when a plist is missing"
elif [ ! -f "$root/cache/zettel/store/events.db" ]; then
    fail "a refused run must remove nothing"
else
    pass "a missing plist refuses before anything is stopped or removed"
fi

# --keep-down starts nothing, so it needs no plist.
root="$(arrange reset-keep-down-no-plist)"
rm -f "$root/LaunchAgents/"*.plist
if ! act "$root" ZETTEL_STORE_RESET=1 -- --keep-down; then
    fail "--keep-down should not require the plists ($(cat "$root/err"))"
elif [ -f "$root/cache/zettel/store/events.db" ]; then
    fail "--keep-down should still remove the database"
else
    pass "--keep-down needs no plist, because it starts nothing"
fi

echo "store-reset.sh: on Linux, under systemd --user"

# arrange_linux is arrange with the services' units installed instead of plists.
arrange_linux() { # CASE-NAME
    local root
    root="$(arrange "$1")"
    mkdir -p "$root/systemd"
    printf 'unit\n' >"$root/systemd/com.zettel.shim-store.service"
    printf 'unit\n' >"$root/systemd/com.zettel.shim-claude-sidecar.service"
    echo "$root"
}

# act_linux runs the script on Linux's service manager, through the stub.
act_linux() { # CASE-ROOT [ENV=VAL...] [-- FLAGS...]
    local root="$1"; shift
    act "$root" ZETTEL_SERVICE_PLATFORM=linux ZETTEL_SYSTEMCTL="$SYSTEMCTL_STUB" \
        ZETTEL_SYSTEMD_USER_DIR="$root/systemd" "$@"
}

# The whole reset on Linux, in the recorded safe order.
root="$(arrange_linux linux-happy)"
if ! act_linux "$root" ZETTEL_STORE_RESET=1; then
    fail "the Linux reset should succeed ($(cat "$root/err"))"
elif [ -f "$root/cache/zettel/store/events.db" ]; then
    fail "the Linux reset should remove the database"
else
    order="$(grep -E '^(stop|start) ' "$root/transcript" | tr '\n' '|')"
    expected='stop com.zettel.shim-claude-sidecar.service|stop com.zettel.shim-store.service|start com.zettel.shim-store.service|start com.zettel.shim-claude-sidecar.service|'
    if [ "$order" != "$expected" ]; then
        fail "expected the safe order under systemd, got: $order"
    elif grep -q -E '^(bootout|bootstrap|print) ' "$root/transcript"; then
        fail "the Linux reset must never speak launchctl"
    else
        pass "on Linux the units are stopped sidecar first and started store first, and the database removed"
    fi
fi

# A unit that will not stop fails loudly, before anything is removed.
root="$(arrange_linux linux-wont-stop)"
if act_linux "$root" ZETTEL_STORE_RESET=1 STUB_IGNORES_STOP=1; then
    fail "a unit that never stops should fail the Linux reset"
elif [ ! -f "$root/cache/zettel/store/events.db" ]; then
    fail "nothing may be removed while a unit is still active"
else
    pass "on Linux a unit that will not stop fails the reset with the database intact"
fi

# A store that dies as it starts fails, and the sidecar is never started.
root="$(arrange_linux linux-store-dies)"
if act_linux "$root" ZETTEL_STORE_RESET=1 STUB_STORE_DIES_ON_BOOT=1; then
    fail "a store that dies as it starts should fail the Linux reset"
elif grep -q '^start com.zettel.shim-claude-sidecar' "$root/transcript"; then
    fail "the sidecar must not be started after the store died"
else
    pass "on Linux a store that dies as it starts fails and the sidecar is never started"
fi

# A missing unit is refused while everything is still up.
root="$(arrange_linux linux-missing-unit)"
rm -f "$root/systemd/com.zettel.shim-store.service"
if act_linux "$root" ZETTEL_STORE_RESET=1; then
    fail "a missing unit should refuse: the services could not be brought back"
elif grep -q '^stop ' "$root/transcript"; then
    fail "nothing may be stopped when a unit is missing"
else
    pass "on Linux a missing unit refuses before anything is stopped or removed"
fi

harness_finish
