#!/usr/bin/env bash

# shellcheck shell=bash
# shellcheck disable=SC2250,SC2292,SC2312,SC2310
# Opt-in (`-o all`) style checks, declined for the same reasons spelled out at
# the top of build-frontend.sh.
#
# lib-node-store.sh — the shared node-dependency store's ONE repair path,
# sourced by build-frontend.sh (link_node_modules) and ensure-deps.sh. Sourced,
# never executed.
#
# THE STORE. $ZETTEL_NODE_STORE (default $ZETTEL_HOME/node-store)
# holds one ENTRY per package and lockfile hash, `<name>-<key>/`, carrying that
# package's manifests and a node_modules every checkout with that lockfile links
# to (`<checkout>/node_modules -> <entry>/node_modules`).
#
# WHY A REPAIR PATH. An entry used to be installed only when
# `<entry>/node_modules` was ABSENT. On 2026-09-23 a worktree's `npm ci` emptied
# the webapp entry THROUGH its link, the entry still existed, and so every
# checkout kept linking an empty tree and nothing ever refilled it. An entry is
# therefore judged by whether it SATISFIES ITS OWN LOCKFILE (`npm ls --depth=0`
# inside the entry), never by whether a directory exists.
#
# HOW A REPAIR IS SAFE.
#   - EXCLUSIVE PER ENTRY. `mkdir <store>/.<entry>.lock` is the lock (atomic
#     everywhere; flock(1) does not exist on macOS), holding the holder's pid.
#     A second repairer WAITS for it, then re-checks: the entry the first one
#     repaired is healthy, and the second skips. A lock whose pid is dead is
#     broken, loudly. The wait is bounded
#     ($ZETTEL_NODE_STORE_REPAIR_WAIT_SECS, default 900) and a timeout
#     fails the repair rather than installing beside a live holder.
#   - NEVER A HALF TREE. The install runs in a fresh tree beside the live one,
#     `<entry>/.trees/<id>/`, and `<entry>/node_modules` becomes a symlink to
#     it by rename(2), which replaces a symlink atomically: a concurrent reader
#     of the link sees the old tree or the new one, never a partial install.
#     The one non-atomic moment is retiring a LEGACY entry whose node_modules
#     is still a real directory, and that only ever happens to a tree already
#     judged broken.
#   - NOTHING RUNS `npm ci` THROUGH A SYMLINK. The install's cwd is the fresh
#     tree, whose node_modules does not exist yet.
#   - The trees live INSIDE the entry, so the store's gc removes them with it.
#
# Every repair line goes to stderr with the `[node-store]` prefix, and a repair
# is always announced: it means a tree other checkouts were running on was
# broken.

# shellcheck source=lib-home.sh
. "$(dirname "${BASH_SOURCE[0]}")/lib-home.sh"

# NODE_STORE_PACKAGES — every npm package of the module, relative to the module
# root. THE ONE LIST: each one's node_modules is a link into the store
# (node_store_link), build-frontend.sh's `deps` target links them all, and the
# store's gc protects each one's entries. Its test entry installs only through
# bin/ensure-deps.sh (test-build-frontend.sh holds every package to both).
# shellcheck disable=SC2034 # read by the scripts that source this library
NODE_STORE_PACKAGES=(agent-shim/claude/shim webapp tree-sitter-tldr)

# NODE_STORE_INSTALL_SECS — the bound on one npm install of a package
# (node_store_bounded). The slowest healthy install measured is
# tree-sitter-tldr's `npm ci`, 17s under merge-gate load with its
# tree-sitter-cli postinstall downloading its binary from GitHub (gate logs of
# 2026-11-10); on an idle host the three packages install in 1.5s, 3.8s and
# 5.2s (2026-11-14). 50s is three times the slowest. An install past it hung,
# as tree-sitter-cli's postinstall did for 30+ minutes on 2026-11-09 (a bare
# https.get with no timeout) and held the merge queue with it.
NODE_STORE_INSTALL_SECS="${ZETTEL_NODE_INSTALL_SECS:-50}"

# node_store_root — the store's root directory.
node_store_root() {
    local home
    if [ -n "${ZETTEL_NODE_STORE:-}" ]; then
        printf '%s\n' "$ZETTEL_NODE_STORE"
        return
    fi
    home="$(zettel_home)" || return
    printf '%s/node-store\n' "$home"
}

# node_store_key DIR — a short content hash of DIR's dependency manifest, so a
# lockfile (or, absent one, package.json) change keys a different entry. Fails
# when DIR has neither.
node_store_key() {
    local manifest="$1/package-lock.json"
    [ -f "$manifest" ] || manifest="$1/package.json"
    [ -f "$manifest" ] || return 1
    { shasum -a 256 "$manifest" 2>/dev/null || sha256sum "$manifest"; } | cut -c1-16
}

# node_store_say MESSAGE... — one loud repair line on stderr.
node_store_say() {
    printf '[node-store] %s\n' "$*" >&2
}

# node_store_name DIR — the name a package's store entries carry: its
# directory's own name (`shim`, `webapp`, `tree-sitter-tldr`).
node_store_name() {
    basename "$1"
}

# node_store_entry_for DIR — echo the store entry DIR's current manifests key.
node_store_entry_for() {
    local key
    key="$(node_store_key "$1")" || return 1
    printf '%s/%s-%s\n' "$(node_store_root)" "$(node_store_name "$1")" "$key"
}

# node_store_bounded LABEL COMMAND... — run COMMAND, killing it and every
# process under it once it has run NODE_STORE_INSTALL_SECS. A bound that fires
# answers 124 and says so, naming LABEL, the bound and the measured time.
#
# COMMAND STAYS IN ITS CALLER'S PROCESS GROUP, so a test runner that kills a
# unit's group kills the install with it. The bound therefore kills the tree
# under COMMAND rather than a group: it stops each process before listing its
# children, and a stopped process cannot fork, so the walk ends with none left
# out; then it kills every one.
node_store_bounded() {
    local label="$1" rc=0
    shift
    perl -e '
        use strict;
        my $secs = shift @ARGV;
        my $pid = fork() // die "fork: $!\n";
        if ($pid == 0) { exec { $ARGV[0] } @ARGV or die "exec $ARGV[0]: $!\n"; }
        local $SIG{ALRM} = sub {
            my @all;
            my @frontier = ($pid);
            while (@frontier) {
                my @next;
                for my $p (@frontier) {
                    kill("STOP", $p) or next;
                    push @all, $p;
                    push @next, split(" ", `pgrep -P $p`);
                }
                @frontier = @next;
            }
            kill("KILL", @all);
            waitpid($pid, 0);
            exit 124;
        };
        alarm $secs;
        waitpid($pid, 0);
        alarm 0;
        exit(($? & 127) ? 128 + ($? & 127) : $? >> 8);
    ' "$NODE_STORE_INSTALL_SECS" "$@" || rc=$?
    if [ "$rc" -eq 124 ]; then
        node_store_say "$label ran past its ${NODE_STORE_INSTALL_SECS}s bound (the slowest healthy install takes 17s, measured 2026-11-10) and was killed"
    fi
    return "$rc"
}

# node_store_link DIR — point DIR/node_modules at the store entry DIR's
# manifests key, making sure the entry it points at SATISFIES ITS LOCKFILE.
#
#   - A real directory is a deliberate local install and is left exactly as it
#     is.
#   - A link into the store has THAT entry checked (`npm ls` inside it) and,
#     when it exists but is broken — emptied or partial — repaired in place
#     under the entry's lock. The link itself is kept.
#   - Anything else (absent, dangling) is linked to the entry the current
#     lockfile keys, installing that entry once, for every checkout, when it
#     is not there yet.
#
# Fails, loudly, when the entry could not be installed or repaired: a checkout
# linked to a tree that does not satisfy its lockfile would run against
# missing dependencies.
node_store_link() {
    local dir="$1" entry linked
    if [ -d "$dir/node_modules" ] && [ ! -L "$dir/node_modules" ]; then
        return 0
    fi
    if [ -d "$dir/node_modules" ] && linked="$(node_store_entry_of_link "$dir/node_modules")"; then
        if ! node_store_repair "$linked" "$dir"; then
            node_store_say "the store entry $linked that $dir links is broken and could not be repaired"
            return 1
        fi
        return 0
    fi
    [ -d "$dir/node_modules" ] && return 0
    if ! entry="$(node_store_entry_for "$dir")"; then
        node_store_say "$dir has no package.json to key a store entry by"
        return 1
    fi
    if ! node_store_repair "$entry" "$dir"; then
        node_store_say "the store entry $entry could not be installed for $dir"
        return 1
    fi
    ln -sfn "$entry/node_modules" "$dir/node_modules"
    node_store_say "$dir/node_modules -> $entry/node_modules"
}

# node_tree_complete DIR — succeed when DIR's node_modules is a COMPLETE
# install that satisfies DIR's manifests: `npm ls --depth=0` passes AND the
# tree carries node_modules/.package-lock.json, which `npm ci` writes last. A
# tree without it is one an install was cut short in, however much `npm ls`
# accepts: on 2026-10-26 a killed `npm ci` left a worktree's webapp tree that
# satisfied `npm ls` with no .package-lock.json, and the test gate's reuse
# record, which reads that file, failed every run. THE ONE JUDGMENT of a tree,
# for a package (ensure-deps.sh) and a store entry alike.
node_tree_complete() {
    local dir="$1"
    ( cd "$dir" && npm ls --depth=0 >/dev/null 2>&1 ) && [ -f "$dir/node_modules/.package-lock.json" ]
}

# node_store_entry_healthy ENTRY — succeed when ENTRY's node_modules is a
# complete install of ENTRY's own manifests (node_tree_complete). An entry
# with no package.json or no node_modules is not healthy: there is nothing to
# satisfy, or nothing satisfying it.
node_store_entry_healthy() {
    local entry="$1"
    [ -f "$entry/package.json" ] && [ -d "$entry/node_modules" ] || return 1
    node_tree_complete "$entry"
}

# node_store_entry_of_link LINK — echo the store entry LINK points into, or
# fail when LINK is not a symlink to `<store>/<entry>/node_modules`. Only an
# entry that is a direct child of the store root is ever repaired: a link
# pointing anywhere else is somebody's deliberate choice.
node_store_entry_of_link() {
    local link="$1" target entry parent root
    [ -L "$link" ] || return 1
    target="$(readlink "$link")" || return 1
    [ "$(basename "$target")" = node_modules ] || return 1
    entry="$(dirname "$target")"
    parent="$(cd -P "$(dirname "$entry")" 2>/dev/null && pwd)" || return 1
    root="$(cd -P "$(node_store_root)" 2>/dev/null && pwd)" || return 1
    [ "$parent" = "$root" ] || return 1
    printf '%s\n' "$entry"
}

# node_store_manifest_source ENTRY CANDIDATE — echo the directory whose
# manifests ENTRY is installed from: CANDIDATE when its manifest keys to
# ENTRY's own name (the checkout asking IS on this lockfile), otherwise the
# copies ENTRY keeps of its own. Fails when neither is available, because
# installing an entry from a lockfile it is not keyed by would corrupt it for
# every checkout that is.
node_store_manifest_source() {
    local entry="$1" candidate="$2" key
    key="${entry##*-}"
    if [ -n "$candidate" ] && [ "$(node_store_key "$candidate" 2>/dev/null)" = "$key" ]; then
        printf '%s\n' "$candidate"
        return 0
    fi
    if [ -f "$entry/package.json" ]; then
        printf '%s\n' "$entry"
        return 0
    fi
    return 1
}

# node_store_rename_over SRC DST — rename SRC onto DST, replacing a DST that is
# a symlink as the link itself (rename(2), atomic) rather than moving SRC into
# the directory it names.
node_store_rename_over() {
    if [ "$(uname)" = Darwin ]; then
        mv -h -f "$1" "$2"
    else
        mv -T -f "$1" "$2"
    fi
}

# node_store_lock ENTRY — take ENTRY's exclusive repair lock, waiting for a
# live holder and breaking a dead one's. Fails, loudly, when the wait times out,
# and at once when the lock cannot be made for any reason but a holder having
# it: a directory this process may not write never becomes writable by waiting.
node_store_lock() {
    local entry="$1" lock holder refusal waited=0 announced=0
    local limit="${ZETTEL_NODE_STORE_REPAIR_WAIT_SECS:-900}"
    lock="$(dirname "$entry")/.$(basename "$entry").lock"
    mkdir -p "$(dirname "$entry")"
    while ! refusal="$(LC_ALL=C mkdir "$lock" 2>&1)"; do
        case "$refusal" in
            *"File exists"*) ;;
            *)
                node_store_say "could not take the repair lock $lock: $refusal"
                return 1
                ;;
        esac
        holder="$(cat "$lock/pid" 2>/dev/null || true)"
        if [ -n "$holder" ] && ! kill -0 "$holder" 2>/dev/null; then
            node_store_say "breaking $lock: its holder (pid $holder) is gone"
            rm -rf "$lock"
            continue
        fi
        if [ "$announced" -eq 0 ]; then
            node_store_say "waiting for the repair of $entry that pid ${holder:-unknown} holds ($lock)"
            announced=1
        fi
        if [ "$waited" -ge "$((limit * 5))" ]; then
            node_store_say "gave up waiting ${limit}s for the repair lock $lock (held by pid ${holder:-unknown})"
            return 1
        fi
        sleep 0.2
        waited=$((waited + 1))
    done
    echo "$$" > "$lock/pid"
}

# node_store_unlock ENTRY — release ENTRY's repair lock.
node_store_unlock() {
    rm -rf "$(dirname "$1")/.$(basename "$1").lock"
}

# node_store_install_tree ENTRY SOURCE — install SOURCE's manifests into a fresh
# tree under ENTRY and swap ENTRY/node_modules onto it. The caller holds the
# lock. Every step is checked explicitly, because a caller testing this in an
# `if` has `set -e` suspended: a failure before the swap removes the fresh tree
# and leaves the live node_modules untouched.
node_store_install_tree() {
    local entry="$1" source="$2" id tree swap old=""
    id="$(date +%Y%m%d%H%M%S)-$$"
    tree="$entry/.trees/$id"
    mkdir -p "$tree" || return 1
    if ! node_store_copy_manifests "$source" "$tree" ||
            { [ "$source" != "$entry" ] && ! node_store_copy_manifests "$source" "$entry"; }; then
        node_store_say "could not copy $source's manifests into $entry"
        rm -rf "$tree"
        return 1
    fi
    local verb=install
    [ -f "$tree/package-lock.json" ] && verb=ci
    if ! ( cd "$tree" && node_store_bounded "npm $verb of $entry" npm "$verb" --no-audit --no-fund >&2 ); then
        rm -rf "$tree"
        return 1
    fi

    if [ -L "$entry/node_modules" ]; then
        old="$(dirname "$entry/$(readlink "$entry/node_modules")")"
    elif [ -e "$entry/node_modules" ]; then
        # A LEGACY real directory cannot be replaced by rename; it is moved
        # aside first. It is already judged broken, so nobody loses a tree.
        old="$entry/.trees/retired-$id"
        if ! mv "$entry/node_modules" "$old"; then
            node_store_say "could not move the broken $entry/node_modules aside"
            rm -rf "$tree"
            return 1
        fi
    fi
    swap="$entry/.node_modules.swap.$$"
    if ! ln -s ".trees/$id/node_modules" "$swap" ||
            ! node_store_rename_over "$swap" "$entry/node_modules"; then
        node_store_say "could not swap $entry/node_modules onto the fresh tree"
        rm -f "$swap"
        rm -rf "$tree"
        return 1
    fi
    if [ -n "$old" ] && [ "$old" != "$tree" ] && ! rm -rf "$old"; then
        node_store_say "the retired tree $old could not be removed; it is unused and gc takes it with the entry"
    fi
    return 0
}

# node_store_copy_manifests FROM TO — copy FROM's package.json and, when it has
# one, its package-lock.json into TO.
node_store_copy_manifests() {
    cp "$1/package.json" "$2/package.json" || return 1
    [ -f "$1/package-lock.json" ] || return 0
    cp "$1/package-lock.json" "$2/package-lock.json"
}

# node_store_repair ENTRY [CANDIDATE] — make ENTRY satisfy its lockfile,
# installing it when absent and repairing it in place when broken. A healthy
# entry is left exactly as it is. CANDIDATE is the checkout asking, whose
# manifests are used when they key to ENTRY. Succeeds only with ENTRY healthy.
node_store_repair() {
    local entry="$1" candidate="${2:-}" source absent=0
    node_store_entry_healthy "$entry" && return 0
    [ -d "$entry/node_modules" ] || [ -L "$entry/node_modules" ] || absent=1

    node_store_lock "$entry" || return 1
    # THE RE-CHECK UNDER THE LOCK. A repairer that waited finds the entry the
    # holder just repaired, and must not install it a second time.
    if node_store_entry_healthy "$entry"; then
        node_store_say "$entry was repaired concurrently; skipping"
        node_store_unlock "$entry"
        return 0
    fi
    if ! source="$(node_store_manifest_source "$entry" "$candidate")"; then
        node_store_say "cannot repair $entry: it keeps no manifests and ${candidate:-no checkout} is not on its lockfile"
        node_store_unlock "$entry"
        return 1
    fi
    if [ "$absent" -eq 1 ]; then
        node_store_say "populating $entry from $source"
    else
        node_store_say "REPAIRING $entry: it exists but is no complete install of its lockfile; reinstalling from $source into a fresh tree"
    fi
    if ! node_store_install_tree "$entry" "$source"; then
        node_store_say "the install for $entry FAILED; the entry is left as it was"
        node_store_unlock "$entry"
        return 1
    fi
    if ! node_store_entry_healthy "$entry"; then
        node_store_say "$entry still does not satisfy its lockfile after reinstalling"
        node_store_unlock "$entry"
        return 1
    fi
    [ "$absent" -eq 1 ] || node_store_say "repaired $entry"
    node_store_unlock "$entry"
    return 0
}
