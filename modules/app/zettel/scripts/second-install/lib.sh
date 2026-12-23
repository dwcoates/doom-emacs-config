# lib.sh: what verify.sh waits and asks with. Sourced, never run.
# shellcheck shell=bash
# shellcheck disable=SC2034  # the script that sources this reads what it sets
EMACS_APP="/Applications/Zettel Emacs.app"
SERVICE_PLATFORM=darwin
HERE_MODULE="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd -P)"
# shellcheck source=../../bin/lib-home.sh
. "$HERE_MODULE/bin/lib-home.sh"
# shellcheck source=../../bin/lib-service.sh
. "$HERE_MODULE/bin/lib-service.sh"

say() { printf '[second-install %s] %s\n' "$(date +%H:%M:%S)" "$*"; }
die() { printf '[second-install %s] FAILED: %s\n' "$(date +%H:%M:%S)" "$*" >&2; exit 1; }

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

# installed_labels: the labels of every Zettel service this user has.
installed_labels() {
    local plist
    for plist in "$SERVICE_LAUNCH_AGENTS_DIR"/com.zettel.*.plist "$SERVICE_LAUNCH_AGENTS_DIR"/app.zettel.*.plist; do
        [ -f "$plist" ] && basename "$plist" .plist
    done
    return 0
}
