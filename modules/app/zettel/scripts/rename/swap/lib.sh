# lib.sh: what swap.sh and rollback.sh share. Sourced, never run.
# shellcheck shell=bash
# shellcheck disable=SC2034  # the scripts that source this read what it sets
OLD_CACHE="$HOME/.cache/agent-repl"
NEW_CACHE="$HOME/.cache/zettel"
STATE="$HOME/.claude-emacs"
BACKUP="$HOME/.cache/zettel-swap-backup"
CHECKOUT="$HOME/.config/doom"
OLD_MODULE="$CHECKOUT/modules/app/agent-repl"
NEW_MODULE="$CHECKOUT/modules/app/zettel"
DOOM="$HOME/.config/emacs/bin/doom"
EMACS_APP="/Applications/Zettel Emacs.app"
EMACSCLIENT="$EMACS_APP/Contents/MacOS/bin/emacsclient"
AGENTS="$HOME/Library/LaunchAgents"

say() { printf '[swap %s] %s\n' "$(date +%H:%M:%S)" "$*"; }
die() { printf '[swap %s] FAILED: %s\n' "$(date +%H:%M:%S)" "$*" >&2; exit 1; }

# wait_until LIMIT WHAT CMD...: run CMD once a second until it succeeds.
wait_until() {
    local limit="$1" what="$2" waited=0
    shift 2
    until "$@"; do
        waited=$((waited + 1))
        [ "$waited" -lt "$limit" ] || return 1
        sleep 1
    done
    say "$what (after ${waited}s)"
}

# app_processes PATTERN: the pids whose command names PATTERN, without this
# script's own and without Chrome's connection to Claude.
app_processes() {
    ps -axo pid=,command= | grep -E "$1" | grep -vE 'grep -E|--chrome-native-host|/swap/(swap|rollback)\.sh|tee ' | awk '{print $1}'
}
# install_pattern DIR: matches the processes of the install named DIR by what
# they run, never by an argument that merely names a path of it.
install_pattern() {
    printf '%s' "^ *[0-9]+ (/[^ ]*/\\.cache/$1/bin/|/[^ ]*/modules/app/$1/daemon/bin/|/[^ ]*/modules/app/$1/agent-shim/[^ ]*/claude |node /[^ ]*/modules/app/$1/agent-shim/|victoria-metrics -storageDataPath=/[^ ]*/\\.cache/$1/|/[^ ]*/Zettel\\.app/Contents/MacOS/)"
}
no_processes() { [ -z "$(app_processes "$1")" ]; }

# stop_processes PATTERN: end what is left of an install, asking first.
stop_processes() {
    local pids
    pids="$(app_processes "$1")"
    [ -n "$pids" ] || return 0
    say "ending: $(echo "$pids" | tr '\n' ' ')"
    # shellcheck disable=SC2086
    kill -TERM $pids 2>/dev/null || true
    if ! wait_until 20 "every process ended" no_processes "$1"; then
        pids="$(app_processes "$1")"
        say "killing what outlived the request: $(echo "$pids" | tr '\n' ' ')"
        # shellcheck disable=SC2086
        kill -KILL $pids 2>/dev/null || true
        wait_until 10 "every process ended" no_processes "$1" || die "processes matching $1 are still running"
    fi
}

emacs_down() { ! pgrep -xf "$EMACS_APP/Contents/MacOS/Emacs.*" >/dev/null; }
quit_emacs() {
    if emacs_down; then say "Emacs is not running"; return 0; fi
    local unsaved
    unsaved="$("$EMACSCLIENT" --eval '(mapconcat (function buffer-name) (seq-filter (lambda (b) (and (buffer-file-name b) (buffer-modified-p b))) (buffer-list)) ", ")')" \
        || die "Emacs does not answer, so its unsaved files cannot be read"
    [ "$unsaved" = '""' ] || die "Emacs holds unsaved files: $unsaved"
    "$EMACSCLIENT" --eval '(kill-emacs)' >/dev/null 2>&1 || true
    wait_until 60 "Emacs quit" emacs_down || die "Emacs did not quit"
}

# move_refs REPO FROM TO: rename every ref under FROM to stand under TO.
move_refs() {
    local n
    n="$(git -C "$1" for-each-ref --format='%(refname)' "refs/$2" | wc -l | tr -d ' ')"
    [ "$n" -gt 0 ] || return 0
    git -C "$1" for-each-ref --format='%(objectname) %(refname)' "refs/$2" \
        | sed -E "s#^([0-9a-f]+) refs/$2/(.*)#update refs/$3/\2 \1#" | git -C "$1" update-ref --stdin
    git -C "$1" for-each-ref --format='delete %(refname) %(objectname)' "refs/$2" | git -C "$1" update-ref --stdin
    say "$1: $n refs moved from refs/$2 to refs/$3"
}
