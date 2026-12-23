#!/usr/bin/env bash

# Tests run only at background priority: re-exec once through bin/background.sh.
[[ -n ${ZETTEL_BACKGROUND_PRIORITY:-} ]] || exec "$(dirname "${BASH_SOURCE[0]}")/background.sh" bash "${BASH_SOURCE[0]}" "$@"

# shellcheck disable=SC2250,SC2292,SC2312,SC2310
# Opt-in (`-o all`) style checks, declined for the same reasons spelled out at
# the top of build-frontend.sh. This harness is clean at the real default bar
# (plus `-S style`) with no suppressions at all.
# test-build-frontend.sh — hermetic tests for build-frontend.sh staleness logic.
#
# Builds a throwaway project tree around a copy of build-frontend.sh and stubs
# `npm` and `go` on PATH so no real toolchain runs: each stub just `touch`es the
# artifact it would have produced and records that it fired. Tests then assert
# WHICH artifacts the script decided to (re)build under each staleness scenario.
#
# The fixture is a scratch repository, because staleness IS a git question
# now: the script compares the source revision an artifact was built from
# against the revision standing in the checkout. A "fresh" fixture is therefore
# built artifacts PLUS the `.source-tree` stamps that say what they came from,
# which is what make_fresh_artifacts writes.
#
# NO REAL GIT RUNS HERE (owner rule). The repository is bin/fake-git.sh's model
# (history, index and working tree as files under <root>/.fakegit), installed as
# the only `git` on PATH for the harness AND every script it runs; the harness
# refuses to start if any other `git` would answer.
#
# Run with:   bash bin/test-build-frontend.sh

set -euo pipefail
# shellcheck source=/dev/null
. "$(dirname "${BASH_SOURCE[0]}")/lib-grep-in.sh"

# shellcheck source=lib-test-split.sh
. "$(dirname "${BASH_SOURCE[0]}")/lib-test-split.sh"
test_split_init "${BASH_SOURCE[0]}" "$@"

# A pre-commit hook exports its live index to children. The fake git ignores
# them, but nothing here should carry a binding to the caller's repository.
# shellcheck source=/dev/null
. "$(dirname "${BASH_SOURCE[0]}")/lib-fake-git-fixture.sh"
clear_live_git_bindings

THIS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
SCRIPT_UNDER_TEST="$THIS_DIR/build-frontend.sh"

# EVERY FIXTURE THIS HARNESS MAKES lives under one root it removes on exit:
# the cases make a fresh `mktemp -d` per fixture and remove none, so a direct
# run left one directory per case behind. TMPDIR moves to the root, so every
# template below and every child lands inside it.
# It is named by its physical path, as build-frontend.sh names its checkout.
HARNESS_TMP="$(mktemp -d "${TMPDIR:-/tmp}/test-build-frontend.XXXXXX")"
HARNESS_TMP="$(cd "$HARNESS_TMP" && pwd -P)"
trap 'rm -rf "$HARNESS_TMP"' EXIT
export TMPDIR="$HARNESS_TMP"

# The fake git, first on PATH for the whole run. Every invocation's argv is
# recorded in FAKE_GIT_LOG.
FAKE_GIT_BIN="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
# The compiled model itself, not the launcher: no shell per call.
"$THIS_DIR/fake-git.sh" --install "$FAKE_GIT_BIN/git"
export PATH="$FAKE_GIT_BIN:$PATH"
export FAKE_GIT_LOG="$FAKE_GIT_BIN/argv.log"
if [ "$(command -v git)" != "$FAKE_GIT_BIN/git" ]; then
    echo "test-build-frontend.sh: the fake git is not the git on PATH; refusing to run real git" >&2
    exit 2
fi

# The fixtures stamp themselves with the SAME functions the script under test
# stamps with. Reimplementing the id here would let the harness agree with a
# broken script, which is the one thing a staleness harness must not do.
# shellcheck source=lib-deploy-stamp.sh
. "$THIS_DIR/lib-deploy-stamp.sh"

# shellcheck source=lib-harness-report.sh
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)/lib-harness-report.sh"
# shellcheck source=lib-source-set-stubs.sh
. "$THIS_DIR/lib-source-set-stubs.sh"

# --- build a fake project tree in a temp dir -------------------------------
# Layout mirrors what build-frontend.sh expects relative to its parent dir.
#
# `make_tree ROOT nogit` skips the commit, for the one case whose subject is a
# checkout that is not a checkout at all.
make_tree() {
    local root="$1" nogit="${2:-}"
    mkdir -p "$root/bin" \
             "$root/agent-shim/claude/shim/src" \
             "$root/agent-shim/claude/shim/dist" \
             "$root/agent-shim/claude/shim-sidecar" \
             "$root/agent-shim/shim-store" \
             "$root/agent-shim/shim-lock" \
             "$root/agent-shim/vendor-holder" \
             "$root/learn" \
             "$root/testservice" \
             "$root/testrun" \
             "$root/agent-shim/logging/go" \
             "$root/proto/gen/go" \
             "$root/proto/helpers/go" \
             "$root/webapp/src" "$root/webapp/dist" \
             "$root/tree-sitter-tldr" \
             "$root/daemon/cmd/zettel" "$root/daemon/cmd/zettel-wifi" "$root/daemon/cmd/zettel-watcher" "$root/daemon/cmd/zettel-login" "$root/daemon/cmd/zettel-chessboard" "$root/daemon/cmd/zettel-newsdigest" "$root/daemon/cmd/zettel-resources" "$root/daemon/bin"
    cp "$SCRIPT_UNDER_TEST" "$root/bin/build-frontend.sh"
    cp "$THIS_DIR/lib-deploy-stamp.sh" "$root/bin/lib-deploy-stamp.sh"
    cp "$THIS_DIR/lib-node-store.sh" "$THIS_DIR/lib-home.sh" "$root/bin/"
    cp "$THIS_DIR/source-files.mjs" "$root/bin/source-files.mjs"
    cp "$THIS_DIR/lib-worktrees.sh" "$root/bin/lib-worktrees.sh"

    # Sources.
    echo "export const x = 1" > "$root/agent-shim/claude/shim/src/main.ts"
    echo "export const y = 1" > "$root/webapp/src/main.ts"
    echo "package main" > "$root/daemon/cmd/zettel/main.go"
    echo "package main" > "$root/daemon/cmd/zettel-wifi/main.go"
    echo "package main" > "$root/daemon/cmd/zettel-watcher/main.go"
    echo "package main" > "$root/daemon/cmd/zettel-login/main.go"
    echo "package main" > "$root/daemon/cmd/zettel-chessboard/main.go"
    echo "package main" > "$root/daemon/cmd/zettel-newsdigest/main.go"
    echo "package main" > "$root/daemon/cmd/zettel-resources/main.go"
    echo "package main" > "$root/agent-shim/shim-store/main.go"
    echo "package main" > "$root/agent-shim/claude/shim-sidecar/main.go"
    echo "package main" > "$root/agent-shim/shim-lock/main.go"
    echo "package main" > "$root/agent-shim/vendor-holder/main.go"
    echo "package main" > "$root/learn/main.go"
    echo "package main" > "$root/testservice/main.go"
    echo "package main" > "$root/testrun/main.go"
    echo "package logging" > "$root/agent-shim/logging/go/timestamp.go"
    echo "package proto" > "$root/proto/gen/go/proto.go"
    mkdir -p "$root/proto/src/conversation/v1"
    echo 'syntax = "proto3";' > "$root/proto/src/conversation/v1/entry.proto"
    echo '{"scripts":{"build":"true"}}' > "$root/agent-shim/claude/shim/package.json"
    echo '{"scripts":{"build":"true"}}' > "$root/webapp/package.json"
    echo '{"name":"tree-sitter-tldr"}' > "$root/tree-sitter-tldr/package.json"
    # Each Go module names the modules it compiles from, as the real go.mod
    # files do: a target's source set follows these `replace` lines (the go
    # stub's `list`), so a target is rebuilt for the code it imports and for
    # no other.
    printf 'module x\nreplace zettel/proto => ../proto/gen/go\nreplace zettel/protohelpers => ../proto/helpers/go\nreplace zettel/logging => ../agent-shim/logging/go\n' > "$root/daemon/go.mod"
    printf 'module store\nreplace zettel/proto => ../../proto/gen/go\nreplace zettel/logging => ../logging/go\n' > "$root/agent-shim/shim-store/go.mod"
    printf 'module sidecar\nreplace zettel/proto => ../../../proto/gen/go\nreplace zettel/logging => ../../logging/go\n' > "$root/agent-shim/claude/shim-sidecar/go.mod"
    printf 'module lock\nreplace zettel/logging => ../logging/go\n' > "$root/agent-shim/shim-lock/go.mod"
    printf 'module vendorholder\nreplace zettel/logging => ../logging/go\n' > "$root/agent-shim/vendor-holder/go.mod"
    printf 'module learn\nreplace zettel/logging => ../agent-shim/logging/go\n' > "$root/learn/go.mod"
    printf 'module testservice\nreplace zettel/logging => ../agent-shim/logging/go\nreplace zettel/proto => ../proto/gen/go\n' > "$root/testservice/go.mod"
    echo "module logging" > "$root/agent-shim/logging/go/go.mod"
    echo "module proto" > "$root/proto/gen/go/go.mod"
    echo "module protohelpers" > "$root/proto/helpers/go/go.mod"

    # The launcher's package, as SwiftPM lists it (the swift stub).
    mkdir -p "$root/launcher/Sources/Zettel" "$root/launcher/Bundle"
    echo 'print("z")' > "$root/launcher/Sources/Zettel/main.swift"
    echo '// package' > "$root/launcher/Package.swift"
    echo '{}' > "$root/launcher/Package.resolved"
    echo '<plist/>' > "$root/launcher/Bundle/Info.plist"

    # Sources the old mtime-scanned set never looked at, and which the twelve
    # merges of 2026-09-09 landed in: the shim's tests, and the shared logging
    # module. They are real members of each system's pathspec.
    mkdir -p "$root/agent-shim/claude/shim/test"
    echo "test('x', () => {})" > "$root/agent-shim/claude/shim/test/main.test.ts"

    # node_modules present, as complete installs (the .package-lock.json a
    # finished `npm ci` writes), so the stubs are never asked to `npm install`.
    mkdir -p "$root/agent-shim/claude/shim/node_modules" \
             "$root/webapp/node_modules" \
             "$root/tree-sitter-tldr/node_modules"
    : > "$root/agent-shim/claude/shim/node_modules/.package-lock.json"
    : > "$root/webapp/node_modules/.package-lock.json"
    : > "$root/tree-sitter-tldr/node_modules/.package-lock.json"

    [ "$nogit" = "nogit" ] || commit_tree "$root"
}

# commit_tree ROOT — turn the fixture into a (fake-git) checkout. Staleness is
# read out of git, so there is nothing to assert without one.
commit_tree() {
    local root="$1"
    # Mirror the real repo, where every build output is ignored
    # (daemon/.gitignore, webapp/.gitignore, shim/.gitignore). Without this the
    # artifact a build just produced would itself make the tree "dirty" and
    # every build would read as stale forever.
    printf 'bin/\ndist/\nstore/\nstubs/\nhome/\nnode_modules/\nstaging/\n*.log\nout\nerr\n.source-tree\n.generators\n' > "$root/.gitignore"
    git -C "$root" init -q
    git -C "$root" add -A
    git -C "$root" commit -qm seed
}

# commit_change ROOT PATH CONTENT MESSAGE — land a committed source change, so
# the checkout moves to a new source revision with a CLEAN working tree. This is
# the shape a merge has, and the shape the old mtime rule kept missing.
commit_change() {
    local root="$1" rel="$2" content="$3" msg="$4"
    mkdir -p "$(dirname "$root/$rel")"
    printf '%s\n' "$content" >> "$root/$rel"
    git -C "$root" add -A
    git -C "$root" commit -qm "$msg"
}

# tree_stamp_path ROOT NAME — where NAME's `.source-tree` stamp lives in a
# fixture (HOME is redirected to $root/home, so the cache bin is in-fixture).
tree_stamp_path() {
    case "$2" in
        shim)                printf '%s' "$1/agent-shim/claude/shim/dist/.source-tree" ;;
        webapp)              printf '%s' "$1/webapp/dist/.source-tree" ;;
        daemon)              printf '%s' "$1/daemon/bin/.source-tree" ;;
        *)                   printf '%s' "$1/home/Zettel Home/bin/.$2.source-tree" ;;
    esac
}

# stamp_fresh_source_trees ROOT — record, for every system, that its artifact
# was built from exactly the revision standing in the fixture.
stamp_fresh_source_trees() {
    local root="$1" name
    for name in shim webapp daemon shim-store shim-claude-sidecar shim-lock vendor-holder; do
        write_source_tree "$(tree_stamp_path "$root" "$name")" \
                          "$(PATH="$root/stubs:$PATH" deploy_stamp_source_id "$name" "$root" "" || true)"
    done
}

# write_webapp_index PATH [HASH] — write an index.html shaped like the one Vite
# actually emits.
#
# THE SHAPE IS LOAD-BEARING, not decoration. build-frontend.sh takes the webapp
# BUILD ID from the content hash Vite fingerprints the entry bundle with, by
# reading the `src="/assets/index-<hash>.js"` reference straight out of this
# file, and it FAILS THE BUILD when the reference is absent. A fixture that
# wrote a bare marker here therefore did not model a built webapp at all: it
# modelled a corrupt one, and every fixture that reached the webapp path died on
# it. Every place this harness fakes a built webapp goes through here so the
# shape can never drift in one of them again.
write_webapp_index() {
    local path="$1" hash="${2:-BuiltHash0}"
    printf '<!doctype html><html><head><script type="module" crossorigin src="/assets/index-%s.js"></script></head><body><div id="root"></div></body></html>\n' \
           "$hash" > "$path"
}

# Fresh artifacts: built outputs PLUS the source-tree stamps saying they came
# from the revision the fixture is standing at, which is what "fresh" means now.
make_fresh_artifacts() {
    make_fresh_artifacts_files "$1"
    stamp_fresh_source_trees "$1"
}

# make_fresh_artifacts_files ROOT — the built outputs alone, in their live
# locations, without the stamps that say what they were built from.
make_fresh_artifacts_files() {
    local root="$1"
    echo built > "$root/agent-shim/claude/shim/dist/main.js"
    write_webapp_index "$root/webapp/dist/index.html"
    # The Go binaries are shaped as the go stub builds them (make_stubs): what
    # a build here links, so the stub's build leaves them untouched.
    fake_go_binary "$root" go1.0 "-w -X 'zettel/daemon/internal/checkout.builtFrom=$root'" > "$root/daemon/bin/zettel"
    mkdir -p "$root/home/Zettel Home/bin"
    local name
    for name in shim-store shim-claude-sidecar shim-lock vendor-holder; do
        fake_go_binary "$root" go1.0 "-w" > "$root/home/Zettel Home/bin/$name"
    done
}

# fake_go_binary ROOT TOOLCHAIN LDFLAGS — the bytes the go stub links in the
# fixture ROOT: the toolchain, the link flags, and a build ID over both and
# over every source file of ROOT (fake_go_inputs), as a real build ID names the
# link action that made a binary, every compiled package among its inputs. The
# stub runs this same definition.
fake_go_binary() {
    local id
    id="$(printf 'toolchain=%s ldflags=%s inputs=%s\n' "$2" "$3" "$(fake_go_inputs "$1")" |
          { shasum -a 256 2>/dev/null || sha256sum; } | cut -c1-16)"
    printf 'built\ntoolchain=%s\nldflags=%s\nbuildid=%s\n' "$2" "$3" "$id"
}

# fake_go_inputs ROOT — one hash over the path and bytes of every source file
# of the fixture ROOT: everything but its git directory, its build outputs and
# stamps, and the harness's own scratch (stubs, home, staging, store, logs).
fake_go_inputs() {
    local sum=(sha256sum)
    command -v shasum >/dev/null 2>&1 && sum=(shasum -a 256)
    ( cd "$1" && find . -type f \
          -not -path './.git/*' -not -path './stubs/*' -not -path './home/*' \
          -not -path './staging/*' -not -path './store/*' -not -path '*/node_modules/*' \
          -not -path '*/bin/*' -not -path '*/dist/*' -not -name '*.log' \
          -not -name '.source-tree' -not -name '.generators' -not -name '.built-sha' \
          -not -name '.*.source-tree' -not -name '.*.built-sha' -not -name '.build-id' \
          -not -path './out' -not -path './err' -print0 | LC_ALL=C sort -z |
          xargs -0 "${sum[@]}" | "${sum[@]}" | cut -c1-16 )
}

# PATH stubs for npm/go that log to $STUB_LOG and touch their artifact.
make_stubs() {
    local bindir="$1"
    mkdir -p "$bindir"
    cat > "$bindir/npm" <<'EOF'
#!/usr/bin/env bash
echo "npm $*" >> "$STUB_LOG"
# `npm ci` / `npm install` populate node_modules in the cwd (the store entry).
case "${1:-}" in
    ci|install) mkdir -p node_modules; echo installed > node_modules/.stamp; : > node_modules/.package-lock.json ;;
esac
# Emulate `npm run build` producing dist output for whichever project we're in.
if [ -d src ] && [ -f package.json ]; then
    if [ -d dist ] || mkdir -p dist; then :; fi
    if grep -q webapp <<<"$PWD" 2>/dev/null || [ -f webapp.marker ]; then :; fi
fi
# Touch the conventional artifact for the cwd project. The webapp's index.html
# carries a Vite-shaped entry-bundle reference because build-frontend.sh reads
# the build id out of it and fails the build when it is missing.
#
# The outputs follow the same redirections the real builds honor, so a staging
# run lands where build-frontend.sh pointed it: the shim's SHIM_BUILD_OUTFILE
# (build.mjs's own override) and Vite's `--outDir`.
outdir=dist prev=""
for arg in "$@"; do
    [ "$prev" = "--outDir" ] && outdir="$arg"
    prev="$arg"
done
case "$PWD" in
    *shim*)
        out="${SHIM_BUILD_OUTFILE:-dist/main.js}"
        mkdir -p "$(dirname "$out")"; echo built > "$out"
        ;;
    *webapp*)
        mkdir -p "$outdir"
        printf '<!doctype html><script type="module" crossorigin src="/assets/index-%s.js"></script>\n' \
               "${WEBAPP_ENTRY_HASH:-BuiltHash0}" > "$outdir/index.html"
        ;;
esac
exit 0
EOF
    cat > "$bindir/go" <<'EOF'
#!/usr/bin/env bash
# `go list` is the source-set question, answered over the fixture and not
# logged: it says which files a build reads, and is no build step.
[ "${1:-}" = list ] && exec "$(dirname "$0")/go-list-stub" "$@"
# `go tool buildid <binary>` answers the build ID the stub's own build wrote
# into the binary (fake_go_binary), and fails on a file without one, as the
# real one does on a file the Go toolchain did not link. Not logged: it is a
# question, not a build step.
if [ "${1:-}" = tool ] && [ "${2:-}" = buildid ]; then
    id="$(sed -n 's/^buildid=//p' "$3" 2>/dev/null)"
    [ -n "$id" ] || exit 1
    echo "$id"
    exit 0
fi
args="$*"
# `go version` answers the toolchain.
if [ "${1:-}" = version ]; then
    echo "go $args" >> "$STUB_LOG"
    echo "go version ${FAKE_GO_TOOLCHAIN:-go1.0} stub/stub"
    exit 0
fi
# `go build -o <out> ./cmd/...` — grab the -o target and touch it.
out="" ldflags=""
while [ $# -gt 0 ]; do
    [ "$1" = "-o" ] && { out="$2"; shift 2; continue; }
    [ "$1" = "-ldflags" ] && { ldflags="$2"; shift 2; continue; }
    shift
done
# The testrun binary build-frontend.sh builds for the seeded typecheck is
# itself a stub: it logs its argv and runs the command after `--`, so the
# build under it runs. FAKE_GO_FAIL=testrun fails that build.
case "$out" in
    */testrun)
        echo "go $args" >> "$STUB_LOG"
        [ "${FAKE_GO_FAIL:-}" = testrun ] && exit 1
        mkdir -p "$(dirname "$out")"
        cat > "$out" <<'EOT'
#!/usr/bin/env bash
echo "testrun $* (in $PWD)" >> "$STUB_LOG"
while [ $# -gt 0 ] && [ "$1" != "--" ]; do shift; done
shift
[ -n "${FAKE_TYPECHECK_FAIL:-}" ] && exit 1
exec "$@"
EOT
        chmod +x "$out"
        exit 0
        ;;
esac
# THE REAL GO'S UP-TO-DATE RULE: a target whose build ID is the one this build
# would link (the toolchain, the link flags and the fixture's sources) is left
# untouched, logged as `go (unchanged)
# build`; any other is linked, logged as `go build`.
if [ -n "$out" ]; then
    if [ "${FAKE_GO_FAIL:-}" = build ]; then
        echo "go $args" >> "$STUB_LOG"
        echo "stub: FAKE_GO_FAIL=build" >&2
        exit 1
    fi
    binary="$("$(dirname "$0")/fake-go-binary" "$(dirname "$STUB_LOG")" "${FAKE_GO_TOOLCHAIN:-go1.0}" "$ldflags")"
    if [ -f "$out" ] && [ "$(cat "$out")" = "$binary" ]; then
        echo "go (unchanged) $args" >> "$STUB_LOG"
        exit 0
    fi
    echo "go $args" >> "$STUB_LOG"
    mkdir -p "$(dirname "$out")"
    printf '%s\n' "$binary" > "$out"
    exit 0
fi
echo "go $args" >> "$STUB_LOG"
exit 0
EOF
    {
        echo '#!/usr/bin/env bash'
        declare -f fake_go_binary fake_go_inputs
        echo 'fake_go_binary "$@"'
    } > "$bindir/fake-go-binary"
    chmod +x "$bindir/fake-go-binary"
    # make: logs, and exits 1 when its target is FAKE_MAKE_FAIL. proto's
    # generator-id target writes FAKE_GENERATOR_ID (default generators-1) to
    # the file its GENERATOR_ID_OUT names, as the real one writes the
    # generators' identity there.
    cat > "$bindir/make" <<'EOF2'
#!/usr/bin/env bash
echo "make $*" >> "$STUB_LOG"
for arg in "$@"; do
    [ -n "${FAKE_MAKE_FAIL:-}" ] && [ "$arg" = "$FAKE_MAKE_FAIL" ] && exit 1
done
for arg in "$@"; do
    case "$arg" in
        GENERATOR_ID_OUT=*) printf '%s\n' "${FAKE_GENERATOR_ID:-generators-1}" > "${arg#GENERATOR_ID_OUT=}" ;;
    esac
done
exit 0
EOF2
    chmod +x "$bindir/npm" "$bindir/go" "$bindir/make"
    install_source_set_stubs "$bindir"
}

run_script() {
    # run_script ROOT [args...] — invoke the copied script with stubs on PATH and
    # the shared dep store pointed at STORE (default: ROOT's own throwaway store).
    local root="$1"; shift
    STUB_LOG="$root/stub.log" \
        ZETTEL_NODE_STORE="${STORE:-$root/store}" \
        ZETTEL_WORKTREE_ROOTS="${WORKTREE_ROOTS:-}" \
        ZETTEL_NODE_STORE_GRACE_MINS="${GRACE_MINS:-60}" \
        HOME="$root/home" ZETTEL_HOME="$root/home/Zettel Home" \
        PATH="$root/stubs:$PATH" \
        bash "$root/bin/build-frontend.sh" "$@"
}

# --- gc helpers -------------------------------------------------------------

# store_key_of MANIFEST — mirror build-frontend.sh's store_key so a test can
# name the entry a given lockfile keys.
store_key_of() {
    { shasum -a 256 "$1" 2>/dev/null || sha256sum "$1"; } | cut -c1-16
}

# seed_entry STORE NAME [KB] — create a populated store entry, optionally with
# bulk so the size reporting has something to report.
seed_entry() {
    local store="$1" name="$2" kb="${3:-0}"
    mkdir -p "$store/$name/node_modules"
    : > "$store/$name/node_modules/.package-lock.json"
    if [ "$kb" -gt 0 ]; then
        dd if=/dev/zero of="$store/$name/node_modules/blob" bs=1024 count="$kb" 2>/dev/null
    fi
    return 0
}

# age_entries STORE — backdate every entry past any plausible grace window, so
# a test exercises the REFERENCE rules rather than the age rule.
age_entries() {
    local e
    for e in "$1"/*; do
        [ -d "$e" ] && touch -t 202001010000 "$e"
    done
    return 0
}

# --- Test 1: all fresh -> nothing rebuilt ----------------------------------
t_all_fresh() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    run_script "$root" >/dev/null
    if [ ! -s "$root/stub.log" ]; then
        pass "all-fresh: no build tool invoked"
    else
        fail "all-fresh: no build tool invoked" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# --- Test 2: one stale source -> only that artifact rebuilt -----------------
t_one_stale() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    commit_change "$root" agent-shim/claude/shim/src/main.ts "export const b = 2" "edit shim"
    # Shim is now stale; the other artifacts remain fresh.
    run_script "$root" >/dev/null
    local log; log="$(cat "$root/stub.log")"
    if grep -q "npm" <<<"$log" && ! grep -q "^go " <<<"$log"; then
        pass "one-stale: only shim (npm) rebuilt, daemon (go) skipped"
    else
        fail "one-stale: only shim rebuilt" "stub.log: $log"
    fi
    rm -rf "$root"
}

# --- Test 3: missing artifact -> rebuilt ------------------------------------
t_missing_artifact() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    rm -f "$root/daemon/bin/zettel"   # daemon artifact gone
    run_script "$root" daemon >/dev/null
    if grep -q "^go build" "$root/stub.log"; then
        pass "missing-artifact: absent daemon binary triggers go build"
    else
        fail "missing-artifact: daemon rebuilt" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# --- Test 4: --force -> rebuild despite fresh -------------------------------
t_force() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    run_script "$root" --force daemon >/dev/null
    # --force runs the go command whatever the stamps say; the go command then
    # leaves a binary that is already what it would link untouched (the stub
    # logs that `go (unchanged) build`), exactly as the real one does.
    if grep -Eq "^go (\(unchanged\) )?build " "$root/stub.log"; then
        pass "force: fresh daemon still rebuilt under --force"
    else
        fail "force: fresh daemon still rebuilt under --force" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# --- Test 5: absent node_modules -> store populated once, symlinked in --------
t_deps_linked_from_store() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    rm -rf "$root/webapp/node_modules"
    run_script "$root" deps >/dev/null
    if [ -L "$root/webapp/node_modules" ] && [ -d "$root/webapp/node_modules" ] &&
           grep -q "npm install" "$root/stub.log"; then
        pass "deps: absent node_modules is installed once in the store and symlinked"
    else
        fail "deps: node_modules symlinked at store" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_deps_links_every_npm_package() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    rm -rf "$root/agent-shim/claude/shim/node_modules" "$root/webapp/node_modules" "$root/tree-sitter-tldr/node_modules"
    run_script "$root" deps >/dev/null 2>&1
    local bad="" dir
    for dir in agent-shim/claude/shim webapp tree-sitter-tldr; do
        case "$(readlink "$root/$dir/node_modules")" in
            "$root/store/$(basename "$dir")-"*/node_modules) ;;
            *) bad="$bad $dir" ;;
        esac
    done
    if [ -z "$bad" ]; then
        pass "deps: every npm package's node_modules is linked into the store"
    else
        fail "deps: every npm package's node_modules is linked into the store" "unlinked:$bad"
    fi
    rm -rf "$root"
}

# --- Test 6: a second worktree reuses the store without reinstalling ----------
t_deps_store_shared_across_worktrees() {
    local store; store="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")/store"
    local first; first="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    local second; second="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$first"; make_stubs "$first/stubs"; make_fresh_artifacts "$first"
    make_tree "$second"; make_stubs "$second/stubs"; make_fresh_artifacts "$second"
    rm -rf "$first/webapp/node_modules" "$second/webapp/node_modules"
    : > "$first/stub.log"; : > "$second/stub.log"
    STORE="$store" run_script "$first" deps >/dev/null
    STORE="$store" run_script "$second" deps >/dev/null
    # The second worktree CHECKS the entry (`npm ls` inside it: the self-healing
    # store judges an entry by its lockfile, not by a directory existing) and
    # installs nothing.
    if [ -d "$second/webapp/node_modules" ] && ! grep -qE "npm (ci|install)" "$second/stub.log"; then
        pass "deps: second worktree links the populated store, no reinstall"
    else
        fail "deps: second worktree reuses store" "stub.log: $(cat "$second/stub.log")"
    fi
    rm -rf "$first" "$second" "$store"
}

# --- Test 7: a lockfile change keys a fresh store entry -----------------------
t_deps_lockfile_change_rekeys_store() {
    local store; store="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")/store"
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    rm -rf "$root/webapp/node_modules"
    echo '{"lockfileVersion":3,"packages":{}}' > "$root/webapp/package-lock.json"
    STORE="$store" run_script "$root" deps >/dev/null
    rm -f "$root/webapp/node_modules"
    echo '{"lockfileVersion":3,"packages":{"x":{}}}' > "$root/webapp/package-lock.json"
    : > "$root/stub.log"
    STORE="$store" run_script "$root" deps >/dev/null
    if [ "$(find "$store" -maxdepth 1 -name 'webapp-*' | wc -l)" -eq 2 ] &&
           grep -q "npm ci" "$root/stub.log"; then
        pass "deps: changed lockfile keys a second store entry"
    else
        fail "deps: lockfile change rekeys store" "entries: $(find "$store" -maxdepth 1 -name 'webapp-*')"
    fi
    rm -rf "$root" "$store"
}

# --- Test 8: gc collects a stranded entry, keeps the referenced one ----------
t_gc_collects_stranded_keeps_referenced() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    local store="$root/store"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    echo '{"lockfileVersion":3,"packages":{"live":{}}}' > "$root/webapp/package-lock.json"
    local live
    live="webapp-$(store_key_of "$root/webapp/package-lock.json")"
    seed_entry "$store" "$live" 64
    seed_entry "$store" "webapp-deadbeefdeadbeef" 512
    age_entries "$store"

    WORKTREE_ROOTS="$root" run_script "$root" gc >"$root/gc.log" 2>&1

    if [ -d "$store/$live" ] && [ ! -d "$store/webapp-deadbeefdeadbeef" ]; then
        pass "gc: stranded entry collected, referenced entry kept"
    else
        fail "gc: stranded collected / referenced kept" "$(cat "$root/gc.log")"
    fi
    rm -rf "$root"
}

# --- Test 9: an entry referenced only by a SYMLINK survives -------------------
# The safety-critical case: a worktree whose lockfile changed but which has not
# rebuilt is still POINTING at the old entry. Hashing the current lockfile alone
# would delete the deps out from under it.
t_gc_protects_symlink_target() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    local store="$root/store"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    # The entry the worktree is actually USING.
    seed_entry "$store" "webapp-0000000000000000" 64
    rm -rf "$root/webapp/node_modules"
    ln -sfn "$store/webapp-0000000000000000/node_modules" "$root/webapp/node_modules"
    # Its lockfile has since moved on to a different (not-yet-built) key.
    echo '{"lockfileVersion":3,"packages":{"moved-on":{}}}' > "$root/webapp/package-lock.json"
    age_entries "$store"

    WORKTREE_ROOTS="$root" run_script "$root" gc >"$root/gc.log" 2>&1

    if [ -d "$store/webapp-0000000000000000" ] && [ -d "$root/webapp/node_modules" ]; then
        pass "gc: entry referenced only by a node_modules symlink is protected"
    else
        fail "gc: symlink target protected" "$(cat "$root/gc.log")"
    fi
    rm -rf "$root"
}

# --- Test 10: another worktree's lockfile protects an entry -------------------
t_gc_protects_other_worktrees() {
    local store; store="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")/store"
    local first; first="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    local second; second="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$first"; make_stubs "$first/stubs"; make_fresh_artifacts "$first"
    make_tree "$second"; make_stubs "$second/stubs"; make_fresh_artifacts "$second"
    echo '{"lockfileVersion":3,"packages":{"a":{}}}' > "$first/webapp/package-lock.json"
    echo '{"lockfileVersion":3,"packages":{"b":{}}}' > "$second/webapp/package-lock.json"
    local key_a key_b
    key_a="webapp-$(store_key_of "$first/webapp/package-lock.json")"
    key_b="webapp-$(store_key_of "$second/webapp/package-lock.json")"
    seed_entry "$store" "$key_a" 64
    seed_entry "$store" "$key_b" 64
    age_entries "$store"

    # Sweep from the FIRST worktree only; the second's entry must survive.
    STORE="$store" WORKTREE_ROOTS="$(printf '%s\n%s' "$first" "$second")" \
        run_script "$first" gc >"$first/gc.log" 2>&1

    if [ -d "$store/$key_a" ] && [ -d "$store/$key_b" ]; then
        pass "gc: an entry referenced by ANOTHER worktree is protected"
    else
        fail "gc: other worktree protected" "$(cat "$first/gc.log")"
    fi
    rm -rf "$first" "$second" "$store"
}

# --- Test 11: a held lock makes the sweep skip (concurrency guard) ------------
t_gc_skips_when_lock_held() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    local store="$root/store"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    seed_entry "$store" "webapp-deadbeefdeadbeef" 64
    age_entries "$store"
    # Stand in for a sweep already running in another worktree. Fresh, so the
    # stale-lock breaker must not fire.
    mkdir -p "$store/.gc.lock"

    WORKTREE_ROOTS="$root" run_script "$root" gc >"$root/gc.log" 2>&1

    if [ -d "$store/webapp-deadbeefdeadbeef" ] && grep -q "lock, skipping" "$root/gc.log"; then
        pass "gc: a held lock skips the sweep and collects nothing"
    else
        fail "gc: held lock skips sweep" "$(cat "$root/gc.log")"
    fi
    rm -rf "$root"
}

# --- Test 12: the lock is released so a later sweep can run ------------------
t_gc_releases_lock() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    local store="$root/store"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    seed_entry "$store" "webapp-deadbeefdeadbeef" 64
    seed_entry "$store" "webapp-cafecafecafecafe" 64
    age_entries "$store"

    WORKTREE_ROOTS="$root" run_script "$root" gc >/dev/null 2>&1
    # A second sweep must not find the lock still held.
    WORKTREE_ROOTS="$root" run_script "$root" gc >"$root/gc2.log" 2>&1

    if [ ! -d "$store/.gc.lock" ] && ! grep -q "lock, skipping" "$root/gc2.log"; then
        pass "gc: the sweep releases its lock"
    else
        fail "gc: lock released" "$(cat "$root/gc2.log")"
    fi
    rm -rf "$root"
}

# --- Test 13: --dry-run reports but deletes nothing ---------------------------
t_gc_dry_run_deletes_nothing() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    local store="$root/store"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    seed_entry "$store" "webapp-deadbeefdeadbeef" 512
    age_entries "$store"

    WORKTREE_ROOTS="$root" run_script "$root" gc --dry-run >"$root/gc.log" 2>&1

    if [ -d "$store/webapp-deadbeefdeadbeef" ] &&
           grep -q "WOULD collect webapp-deadbeefdeadbeef" "$root/gc.log"; then
        pass "gc: --dry-run reports the collection without performing it"
    else
        fail "gc: dry-run deletes nothing" "$(cat "$root/gc.log")"
    fi
    rm -rf "$root"
}

# --- Test 14: an entry inside the grace window survives -----------------------
# Guards a build in another worktree that is populating this entry right now.
t_gc_respects_grace_window() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    local store="$root/store"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    seed_entry "$store" "webapp-deadbeefdeadbeef" 64   # freshly created

    WORKTREE_ROOTS="$root" run_script "$root" gc -v >"$root/gc.log" 2>&1

    if [ -d "$store/webapp-deadbeefdeadbeef" ] && grep -q "grace" "$root/gc.log"; then
        pass "gc: an entry younger than the grace window is protected"
    else
        fail "gc: grace window respected" "$(cat "$root/gc.log")"
    fi
    rm -rf "$root"
}

# --- Test 15: minting a new entry triggers a sweep ---------------------------
t_gc_runs_after_minting_an_entry() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    local store="$root/store"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    rm -rf "$root/webapp/node_modules"
    echo '{"lockfileVersion":3,"packages":{"fresh":{}}}' > "$root/webapp/package-lock.json"
    seed_entry "$store" "webapp-deadbeefdeadbeef" 64
    age_entries "$store"

    # `deps` mints the webapp entry, which should pull the sweep in behind it.
    WORKTREE_ROOTS="$root" run_script "$root" deps >"$root/gc.log" 2>&1

    if [ ! -d "$store/webapp-deadbeefdeadbeef" ] && grep -q "gc: collecting" "$root/gc.log"; then
        pass "gc: a run that mints an entry sweeps afterwards"
    else
        fail "gc: sweep on mint" "$(cat "$root/gc.log")"
    fi
    rm -rf "$root"
}

# --- Test 16: a run that mints nothing does not sweep ------------------------
t_gc_not_run_when_nothing_minted() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    local store="$root/store"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    seed_entry "$store" "webapp-deadbeefdeadbeef" 64
    age_entries "$store"

    # Everything fresh and node_modules already present: nothing is minted, so
    # the (multi-second) enumeration must not run at all.
    WORKTREE_ROOTS="$root" run_script "$root" >"$root/gc.log" 2>&1

    if [ -d "$store/webapp-deadbeefdeadbeef" ] && ! grep -q "\[build-frontend\] gc:" "$root/gc.log"; then
        pass "gc: a run that mints nothing does not sweep"
    else
        fail "gc: no sweep without a mint" "$(cat "$root/gc.log")"
    fi
    rm -rf "$root"
}

# --- built-sha stamps -------------------------------------------------------

t_stamp_written_on_build() {
    local root sha; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"
    sha="$(git -C "$root" rev-parse HEAD)"
    run_script "$root" daemon >/dev/null
    if [ "$(cat "$root/daemon/bin/.built-sha" 2>/dev/null)" = "$sha" ]; then
        pass "stamp: a build records the source revision beside its artifact"
    else
        fail "stamp: a build records the source revision beside its artifact" \
             "want=$sha got=$(cat "$root/daemon/bin/.built-sha" 2>/dev/null)"
    fi
    rm -rf "$root"
}

t_stamp_marks_a_dirty_tree() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"
    echo "package main // edited" > "$root/daemon/cmd/zettel/main.go"
    run_script "$root" daemon >/dev/null
    if grep -q -- '-dirty$' "$root/daemon/bin/.built-sha"; then
        pass "stamp: a build off a dirty tree carries the -dirty marker"
    else
        fail "stamp: a build off a dirty tree carries the -dirty marker" \
             "stamp=$(cat "$root/daemon/bin/.built-sha" 2>/dev/null)"
    fi
    rm -rf "$root"
}

t_stamp_untouched_by_a_skipped_build() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    printf 'a-previous-revision\n' > "$root/daemon/bin/.built-sha"
    run_script "$root" daemon >/dev/null
    if [ "$(cat "$root/daemon/bin/.built-sha")" = "a-previous-revision" ]; then
        pass "stamp: a skipped (fresh) build leaves the existing stamp untouched"
    else
        fail "stamp: a skipped (fresh) build leaves the existing stamp untouched" \
             "stamp=$(cat "$root/daemon/bin/.built-sha")"
    fi
    rm -rf "$root"
}

t_no_git_leaves_no_stamp() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root" nogit; make_stubs "$root/stubs"
    printf 'a-stale-guess\n' > "$root/daemon/bin/.built-sha"
    run_script "$root" daemon >/dev/null
    if [ ! -e "$root/daemon/bin/.built-sha" ]; then
        pass "stamp: a build outside a checkout drops the stamp rather than leaving a guess"
    else
        fail "stamp: a build outside a checkout drops the stamp rather than leaving a guess" \
             "stamp=$(cat "$root/daemon/bin/.built-sha")"
    fi
    rm -rf "$root"
}

# --- awkward source filenames still reach the staleness check ---------------
# A source set reaches git as one literal path per file, so these pin that a
# FILENAME's own spaces and glob metacharacters are never taken as list
# separators or expanded against the cwd on the way there.

t_stale_source_with_space_in_name() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    # A source whose name contains a space.
    printf 'export const z = 1' > "$root/webapp/src/my component.ts"
    run_script "$root" webapp >/dev/null
    if grep -q npm "$root/stub.log"; then
        pass "staleness: a source filename containing a space triggers a rebuild"
    else
        fail "staleness: space in source filename" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_stale_source_with_glob_chars() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    # Glob metacharacters in a source name must be taken literally, never
    # expanded against the cwd on their way to the staleness check.
    printf 'export const z = 1' > "$root/webapp/src/a[1]*.ts"
    run_script "$root" webapp >/dev/null
    if grep -q npm "$root/stub.log"; then
        pass "staleness: a source filename with glob metacharacters triggers a rebuild"
    else
        fail "staleness: glob chars in source filename" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# An UNDETERMINABLE source set is stale, never fresh. Outside a checkout there
# is no revision to compare against, and answering "fresh" there is how a build
# talks itself out of work it owes — the artifact and its stamp could have come
# from anywhere.
t_undeterminable_source_set_rebuilds() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root" nogit; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    if run_script "$root" webapp >/dev/null 2>&1; then
        if grep -q "npm run build" "$root/stub.log"; then
            pass "staleness: a source set that cannot be determined rebuilds rather than skipping"
        else
            fail "staleness: undeterminable source set rebuilds" \
                 "stub.log: $(cat "$root/stub.log")"
        fi
    else
        fail "staleness: undeterminable source set rebuilds" "script exited non-zero"
    fi
    rm -rf "$root"
}

t_services_fresh_then_shared_dependency_stales_both() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    run_script "$root" store sidecar >/dev/null
    if [ -s "$root/stub.log" ]; then
        fail "services: fresh installed binaries skip go build" \
             "stub.log: $(cat "$root/stub.log")"
        rm -rf "$root"
        return
    fi
    commit_change "$root" proto/gen/go/proto.go "// regenerated" "regen proto"
    run_script "$root" store sidecar >/dev/null
    if [ "$(grep -c '^go build' "$root/stub.log")" -eq 2 ]; then
        pass "services: shared proto edit rebuilds store and sidecar"
    else
        fail "services: shared proto edit rebuilds both" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_services_shared_logging_edit_rebuilds_both() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    run_script "$root" store sidecar >/dev/null
    if [ -s "$root/stub.log" ]; then
        fail "services: fresh installed binaries skip go build (logging case)" \
             "stub.log: $(cat "$root/stub.log")"
        rm -rf "$root"
        return
    fi
    commit_change "$root" agent-shim/logging/go/timestamp.go "// rotated" "edit logging"
    run_script "$root" store sidecar >/dev/null
    if [ "$(grep -c '^go build' "$root/stub.log")" -eq 2 ]; then
        pass "services: shared logging edit rebuilds store and sidecar"
    else
        fail "services: shared logging edit rebuilds both" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_services_missing_shared_source_fails_loudly() {
    local root rc; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    rm -rf "$root/proto/gen/go"
    set +e
    run_script "$root" store >"$root/out" 2>"$root/err"
    rc=$?
    set -e
    if [ "$rc" -ne 0 ] \
       && grep -q "required Go source directory missing" "$root/err"; then
        pass "services: missing shared source directory fails loudly"
    else
        fail "services: missing shared source directory fails loudly" \
             "rc=$rc stderr: $(cat "$root/err")"
    fi
    rm -rf "$root"
}

# The daemon compiles against the generated proto module, so a regenerated
# binding must stale daemon/bin/zettel even though it lives outside
# daemon/.
t_daemon_shared_proto_edit_rebuilds() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    run_script "$root" daemon >/dev/null
    if [ -s "$root/stub.log" ]; then
        fail "daemon: a fresh binary skips go build" \
             "stub.log: $(cat "$root/stub.log")"
        rm -rf "$root"
        return
    fi
    commit_change "$root" proto/gen/go/proto.go "// regenerated" "regen proto"
    run_script "$root" daemon >/dev/null
    if [ "$(grep -c '^go build' "$root/stub.log")" -eq 1 ]; then
        pass "daemon: a regenerated proto binding rebuilds the daemon"
    else
        fail "daemon: a regenerated proto binding rebuilds the daemon" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# --- the shim bundle carries the SAME revision its stamp records ------------
# The daemon's stale-shim refresh compares the two, so a build that baked one
# value and stamped another would bounce healthy shims forever.
t_shim_bundle_and_stamp_share_one_revision() {
    local root sha baked stamped; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"
    # An npm stub that records the revision the build handed the bundler.
    cat > "$root/stubs/npm" <<'EOF'
#!/usr/bin/env bash
echo "npm $*" >> "$STUB_LOG"
case "${1:-}" in
    ci|install) mkdir -p node_modules; echo installed > node_modules/.stamp; : > node_modules/.package-lock.json ;;
esac
case "$PWD" in
    *shim*)   mkdir -p dist; printf '%s' "${SHIM_BUILD_SHA:-unset}" > dist/main.js ;;
    *webapp*)
        mkdir -p dist
        printf '<!doctype html><script type="module" crossorigin src="/assets/index-%s.js"></script>\n' \
               "${WEBAPP_ENTRY_HASH:-BuiltHash0}" > dist/index.html
        ;;
esac
exit 0
EOF
    chmod +x "$root/stubs/npm"
    sha="$(git -C "$root" rev-parse HEAD)"
    run_script "$root" shim >/dev/null
    baked="$(cat "$root/agent-shim/claude/shim/dist/main.js" 2>/dev/null || echo MISSING)"
    stamped="$(cat "$root/agent-shim/claude/shim/dist/.built-sha" 2>/dev/null || echo MISSING)"
    if [ "$baked" = "$sha" ] && [ "$stamped" = "$sha" ]; then
        pass "shim: the bundle is baked with the same revision the stamp records"
    else
        fail "shim: the bundle is baked with the same revision the stamp records" \
             "want=$sha baked=$baked stamped=$stamped"
    fi
    rm -rf "$root"
}

# --- editing build.mjs stales the shim --------------------------------------
# build.mjs is the build DEFINITION — it is what injects the build identity —
# so a change to it must rebuild the bundle even though it lives outside src/.
t_build_mjs_stales_the_shim() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    commit_change "$root" agent-shim/claude/shim/build.mjs "// bundler tweak" "edit build.mjs"
    run_script "$root" shim >/dev/null
    if grep -q "npm run build" "$root/stub.log"; then
        pass "shim: a build.mjs edit stales the bundle"
    else
        fail "shim: a build.mjs edit stales the bundle" "no rebuild was triggered"
    fi
    rm -rf "$root"
}

# --- the webapp build id is the entry bundle's own content hash --------------
# The webview's URL carries this value, so a build that did not record it leaves
# the artifact standing beside it unaddressable.
t_webapp_build_id_is_the_entry_hash() {
    local root got; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"
    WEBAPP_ENTRY_HASH=CafeBabe01 run_script "$root" webapp >/dev/null
    got="$(cat "$root/webapp/dist/.build-id" 2>/dev/null || echo MISSING)"
    if [ "$got" = "CafeBabe01" ]; then
        pass "webapp: the build id is the entry bundle's content hash"
    else
        fail "webapp: the build id is the entry bundle's content hash" \
             "want=CafeBabe01 got=$got"
    fi
    rm -rf "$root"
}

# A SKIPPED build still owes the id: the artifact standing there is the one the
# webview must address, and a stamp missing beside it leaves that address
# unbuildable.
t_webapp_build_id_written_by_a_skipped_build() {
    local root got; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    write_webapp_index "$root/webapp/dist/index.html" FreshHash7
    : > "$root/stub.log"
    run_script "$root" webapp >/dev/null
    got="$(cat "$root/webapp/dist/.build-id" 2>/dev/null || echo MISSING)"
    if [ "$got" = "FreshHash7" ] && ! grep -q "npm run build" "$root/stub.log"; then
        pass "webapp: a skipped build still stamps the build id"
    else
        fail "webapp: a skipped build still stamps the build id" \
             "want=FreshHash7 got=$got stubs=$(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# An index.html with no entry reference is a CORRUPT artifact, not a buildable
# one. Continuing past it would deploy a webapp whose url addresses nothing.
t_webapp_build_id_missing_entry_fails_loudly() {
    local root out rc; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    echo "no entry bundle here" > "$root/webapp/dist/index.html"
    set +e
    out="$(run_script "$root" webapp 2>&1)"
    rc=$?
    set -e
    if [ "$rc" -ne 0 ] && grep -q "FAILED to read the entry bundle hash" <<<"$out"; then
        pass "webapp: an index.html with no entry bundle fails the build loudly"
    else
        fail "webapp: an index.html with no entry bundle fails the build loudly" \
             "rc=$rc out=$out"
    fi
    rm -rf "$root"
}

# --- the shim's helpers ----------------------------------------------------
# The shim spawns shim-lock for every kernel claim and vendor-holder for every
# vendor child, and starts no session without either, which is why both are in
# the DEFAULT target set while the two launchd services are not. Both halves are
# asserted for each: that a default run builds it, and that it installs beside
# shim-store.
t_shim_helper_is_in_the_default_target_set() {
    local target="$1" name="$2" root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    commit_change "$root" "agent-shim/$name/main.go" "// tweak" "edit $name"
    run_script "$root" >/dev/null
    if grep -q "$name" "$root/stub.log"; then
        pass "$target: a default run rebuilds a stale $name"
    else
        fail "$target: a default run rebuilds a stale $name" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_shim_helper_installs_beside_shim_store() {
    local target="$1" name="$2" root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"
    run_script "$root" "$target" >/dev/null
    if [ -f "$root/home/Zettel Home/bin/$name" ]; then
        pass "$target: installs into Zettel's home, beside shim-store"
    else
        fail "$target: installs into Zettel's home" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# --- staleness is a SOURCE REVISION question, not an mtime question ---------
#
# These four are the 2026-09-09 deploy defect, pinned from both ends. Twelve
# merges landed into master; build-frontend judged the shim bundle and the
# webapp dist fresh and skipped both, and the readiness gate then reported the
# shim three commits behind and the webapp four — a state only `--force` could
# clear. Two independent causes, one per pair below.

# CAUSE 1: the source set was narrower than the one the gate measures. The shim
# scanned `shim/src` plus a few manifests; the merges touched code the shim
# does compile from. A target's source set is now the files its build reads
# (lib-deploy-stamp.sh), the same set the gate measures, so what the build
# reads is never outside it, and what it does not read is never inside.
t_committed_change_in_the_shim_sources_stales_the_shim() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    commit_change "$root" agent-shim/claude/shim/src/main.ts \
                  "export const x = 2" "feat(shim): another case"
    run_script "$root" shim >/dev/null
    if grep -q "npm run build" "$root/stub.log"; then
        pass "staleness: a committed change under shim/src stales the shim bundle"
    else
        fail "staleness: a committed change under shim/src stales the shim bundle" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# The shim's tests are no input of its bundle: a landing that only adds a test
# case must not rebuild it.
t_committed_change_under_shim_test_keeps_the_shim_fresh() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    commit_change "$root" agent-shim/claude/shim/test/main.test.ts \
                  "test('y', () => {})" "test(shim): another case"
    run_script "$root" shim >/dev/null
    if [ ! -s "$root/stub.log" ]; then
        pass "staleness: a committed change under shim/test leaves the shim bundle fresh"
    else
        fail "staleness: a committed change under shim/test leaves the shim bundle fresh" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# The shared Go logging module is compiled into the daemon, and no part of the
# webapp's build reads it: a change there stales the daemon and leaves the
# webapp fresh.
t_committed_change_in_shared_logging_stales_the_daemon_not_the_webapp() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    commit_change "$root" agent-shim/logging/go/timestamp.go \
                  "// size-capped with N generations" "feat(logging): rotate"
    run_script "$root" webapp daemon >/dev/null
    if grep -q "^go build" "$root/stub.log" && ! grep -q "npm run build" "$root/stub.log"; then
        pass "staleness: a committed change to shared Go logging stales the daemon and leaves the webapp fresh"
    else
        fail "staleness: a committed change to shared Go logging stales the daemon and leaves the webapp fresh" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# CAUSE 2: an mtime is wall-clock metadata, not content. A checkout, a rebase,
# or a copy can hand a genuinely changed file an mtime OLDER than the artifact,
# and the prerequisite-newer-than-target rule then calls it fresh forever.
t_older_mtime_source_change_still_rebuilds() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    commit_change "$root" daemon/cmd/zettel/main.go \
                  "// changed" "fix(daemon): a real change"
    # Backdate the changed source far behind the artifact. Under the old rule
    # this made the daemon read as fresh; under a revision comparison the
    # timestamp is not consulted at all.
    touch -t 200001010000 "$root/daemon/cmd/zettel/main.go"
    run_script "$root" daemon >/dev/null
    if grep -q "^go build" "$root/stub.log"; then
        pass "staleness: a source change with an OLDER mtime than the artifact still rebuilds"
    else
        fail "staleness: a source change with an OLDER mtime than the artifact still rebuilds" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# The converse, and the reason the rule can be trusted to skip: a tree that has
# not moved is not rebuilt, however the artifact's timestamps look.
t_unchanged_tree_skips_even_with_an_older_artifact() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    # An artifact older than every source: stale under the mtime rule, fresh
    # under a revision comparison, and fresh is the honest answer — nothing
    # about the source has changed.
    touch -t 200001010000 "$root/daemon/bin/zettel"
    run_script "$root" daemon >/dev/null
    if [ ! -s "$root/stub.log" ]; then
        pass "staleness: an unchanged source revision skips the build"
    else
        fail "staleness: an unchanged source revision skips the build" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# A dirty working tree always rebuilds. A source-tree id is anchored to
# committed content and cannot describe an uncommitted edit, so the only honest
# answer while one is outstanding is to build.
t_dirty_tree_always_rebuilds() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    printf '// uncommitted\n' >> "$root/daemon/cmd/zettel/main.go"
    run_script "$root" daemon >/dev/null
    if grep -q "^go build" "$root/stub.log"; then
        pass "staleness: an uncommitted edit under the system's sources rebuilds"
    else
        fail "staleness: an uncommitted edit under the system's sources rebuilds" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# A committed change OUTSIDE the system's pathspec leaves it alone. Without
# this, a shared staleness rule would just rebuild everything on every commit
# and the skip would be worthless.
t_change_outside_the_pathspec_leaves_the_system_fresh() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    commit_change "$root" webapp/src/main.ts "export const w = 2" "feat(webapp): edit"
    run_script "$root" daemon >/dev/null
    if [ ! -s "$root/stub.log" ]; then
        pass "staleness: a commit outside the system's pathspec leaves it fresh"
    else
        fail "staleness: a commit outside the system's pathspec leaves it fresh" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# A daemon acts on the deploy config its own build carries (snapshot beside
# the binary), so a config change stales the daemon and the build copies it.
t_committed_lifecycle_config_change_stales_the_daemon() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_fresh_artifacts "$root"
    : > "$root/stub.log"
    mkdir -p "$root/.zettel"
    commit_change "$root" .zettel/lifecycle.yaml "deploy_checks: {}" "lifecycle: deploy checks"
    run_script "$root" daemon >/dev/null
    if grep -q "go build" "$root/stub.log"; then
        pass "staleness: a committed deploy config change stales the daemon"
    else
        fail "staleness: a committed deploy config change stales the daemon" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_daemon_build_snapshots_the_lifecycle_config() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"
    mkdir -p "$root/.zettel"
    printf 'deploy_checks: {}\n' > "$root/.zettel/lifecycle.yaml"
    run_script "$root" daemon >/dev/null
    if cmp -s "$root/.zettel/lifecycle.yaml" "$root/daemon/bin/lifecycle.yaml"; then
        pass "snapshot: the daemon build copies the deploy config beside the binary"
    else
        fail "snapshot: the daemon build copies the deploy config beside the binary" \
             "snapshot: $(cat "$root/daemon/bin/lifecycle.yaml" 2>&1)"
    fi
    rm -rf "$root"
}

t_daemon_build_removes_a_stale_snapshot_when_there_is_no_config() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"
    printf 'stale\n' > "$root/daemon/bin/lifecycle.yaml"
    run_script "$root" daemon >/dev/null
    if [ ! -e "$root/daemon/bin/lifecycle.yaml" ]; then
        pass "snapshot: a build with no deploy config leaves no stale snapshot"
    else
        fail "snapshot: a build with no deploy config leaves no stale snapshot" \
             "snapshot: $(cat "$root/daemon/bin/lifecycle.yaml")"
    fi
    rm -rf "$root"
}

# The stamp is what makes the skip possible, so a build must leave one behind.
t_build_records_the_source_tree_stamp() {
    local root recorded expected; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"
    run_script "$root" daemon >/dev/null
    recorded="$(cat "$root/daemon/bin/.source-tree" 2>/dev/null || echo MISSING)"
    expected="$(PATH="$root/stubs:$PATH" deploy_stamp_source_id daemon "$root" "")"
    if [ "$recorded" = "$expected" ]; then
        pass "stamp: a build records the source-tree id its artifact came from"
    else
        fail "stamp: a build records the source-tree id its artifact came from" \
             "want=$expected got=$recorded"
    fi
    rm -rf "$root"
}


# --- -buildvcs=false on every go build ---------------------------------------
# The deploy decides staleness by each binary's CONTENT HASH, and Go's default
# VCS stamping embeds the commit and dirty flag, so without the flag every
# commit would change every binary and bounce every service for nothing.

# go_builds_all_pass FLAG LOG — true when LOG records at least one go build and
# every one of them carried FLAG.
go_builds_all_pass() {
    local flag="$1" log="$2"
    grep -q '^go build' "$log" || return 1
    ! grep '^go build' "$log" | grep -v -- " $flag " >/dev/null
}

t_in_place_go_builds_pass_buildvcs_false() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"
    : > "$root/stub.log"
    run_script "$root" daemon store sidecar lock >/dev/null
    if [ "$(grep -c '^go build' "$root/stub.log")" -eq 4 ] &&
           go_builds_all_pass -buildvcs=false "$root/stub.log"; then
        pass "buildvcs: every in-place go build passes -buildvcs=false"
    else
        fail "buildvcs: every in-place go build passes -buildvcs=false" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# --- -trimpath on every go build, and the daemon's checkout stamp -------------
# Without -trimpath Go keys each compiled package on its absolute directory, so
# every worktree caches its own copy of every package. -trimpath removes the
# source paths the daemon once found its checkout by, so its build stamps the
# checkout instead, under the symbol zettel/daemon/internal/checkout declares.

t_in_place_go_builds_pass_trimpath() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"
    : > "$root/stub.log"
    run_script "$root" daemon store sidecar lock >/dev/null
    if [ "$(grep -c '^go build' "$root/stub.log")" -eq 4 ] &&
           go_builds_all_pass -trimpath "$root/stub.log"; then
        pass "trimpath: every in-place go build passes -trimpath"
    else
        fail "trimpath: every in-place go build passes -trimpath" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# Every go build goes through build-frontend.sh go_build: a `go build` written
# anywhere else in the script would skip the flags every binary must carry.
t_every_go_build_goes_through_go_build() {
    local sites
    sites="$(grep -n 'go build' "$SCRIPT_UNDER_TEST" | grep -v '^[0-9]*: *#' | grep -c 'go build "${args\[@\]}"')"
    local all
    all="$(grep -n 'go build' "$SCRIPT_UNDER_TEST" | grep -vc '^[0-9]*: *#')"
    if [ "$sites" -eq 1 ] && [ "$all" -eq 1 ]; then
        pass "go_build: the script's one go build command is go_build's"
    else
        fail "go_build: the script's one go build command is go_build's" \
             "$(grep -n 'go build' "$SCRIPT_UNDER_TEST" | grep -v '^[0-9]*: *#')"
    fi
}

# Each go build passes at most one -ldflags: a second one replaces the first,
# so the daemon's checkout stamp would silently vanish beside another.
t_every_go_build_passes_one_ldflags() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"
    : > "$root/stub.log"
    run_script "$root" daemon store sidecar lock >/dev/null
    if [ "$(grep -c '^go build' "$root/stub.log")" -eq 4 ] &&
           ! awk '/^go build/ { n = gsub(/ -ldflags /, "&"); if (n > 1) bad = 1 } END { exit !bad }' "$root/stub.log"; then
        pass "go_build: every go build passes at most one -ldflags"
    else
        fail "go_build: every go build passes at most one -ldflags" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# A checkout under a path that holds a space builds: go splits -ldflags on
# spaces outside quotes, so an unquoted stamp handed the linker half a path.
t_the_checkout_stamp_survives_a_space_in_the_path() {
    local base root; base="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"; root="$base/a b"
    mkdir -p "$root"; root="$(cd "$root" && pwd -P)"
    make_tree "$root"; make_stubs "$root/stubs"
    : > "$root/stub.log"
    run_script "$root" daemon >/dev/null
    if grep -qF -- "-X 'zettel/daemon/internal/checkout.builtFrom=$root'" "$root/stub.log"; then
        pass "go_build: the checkout stamp is quoted, so its path may hold a space"
    else
        fail "go_build: the checkout stamp is quoted, so its path may hold a space" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$base"
}

# A checkout reached through a symlink stamps its real path: git answers that
# one, and a stamp of the other left every source tree unknown.
t_a_symlinked_checkout_builds_under_its_real_path() {
    local base; base="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    mkdir "$base/real"; ln -s "$base/real" "$base/link"
    make_tree "$base/real"; make_stubs "$base/real/stubs"
    : > "$base/real/stub.log"
    run_script "$base/link" daemon >/dev/null
    if grep -qF -- "builtFrom=$base/real'" "$base/real/stub.log"; then
        pass "root: a checkout reached through a symlink builds under its real path"
    else
        fail "root: a checkout reached through a symlink builds under its real path" "stub.log: $(cat "$base/real/stub.log")"
    fi
    rm -rf "$base"
}

# checkout_stamp_symbol — the linker symbol the daemon's checkout package
# declares for its stamp, read from the real source.
checkout_stamp_symbol() {
    sed -n 's/^const builtFromSymbol = "\(.*\)"$/\1/p' \
        "$THIS_DIR/../daemon/internal/checkout/checkout.go"
}

t_daemon_build_stamps_its_checkout() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"
    : > "$root/stub.log"
    run_script "$root" daemon >/dev/null
    local symbol; symbol="$(checkout_stamp_symbol)"
    if [ -n "$symbol" ] &&
           grep '^go build' "$root/stub.log" | grep -F -- "-X '$symbol=$root' " >/dev/null; then
        pass "trimpath: the daemon build stamps the checkout it was built from"
    else
        fail "trimpath: the daemon build stamps the checkout it was built from" \
             "symbol=$symbol stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# --- staging mode (--out DIR) ------------------------------------------------
#
# THE STAGED LAYOUT IS A CONTRACT the daemon's deploy (daemon/internal/deploy)
# reads, so every slot is pinned by path here.
#
# Staging mode never consults staleness, so the fixture's (fake) history feeds
# only the stamps, and their expected content is read back off the same fake.

# new_staging_root — a committed fixture with no live artifacts. Echoes the root.
new_staging_root() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"
    make_stubs "$root/stubs"
    : > "$root/stub.log"
    printf '%s' "$root"
}

# staging_head ROOT — the revision the fixture stands at.
staging_head() { git -C "$1" rev-parse HEAD; }

# fake_source_tree NAME — the source-tree id of NAME in STAGING_ROOT, computed
# by the SAME library function the script stamps with.
fake_source_tree() {
    PATH="$STAGING_ROOT/stubs:$PATH" deploy_stamp_source_id "$1" "$STAGING_ROOT" ""
}

# live_files ROOT — every file standing in the fixture's LIVE artifact
# locations, one per line.
live_files() {
    local root="$1" dir
    for dir in "$root/agent-shim/claude/shim/dist" "$root/webapp/dist" \
               "$root/daemon/bin" "$root/home/Zettel Home/bin"; do
        [ -d "$dir" ] && find "$dir" -type f
    done
    return 0
}

t_out_stages_the_shim() {
    local root out dist; root="$(new_staging_root)"; STAGING_ROOT="$root"
    out="$root/staging"; dist="$out/agent-shim/claude/shim/dist"
    run_script "$root" --out "$out" shim >/dev/null
    if [ "$(cat "$dist/main.js" 2>/dev/null)" = built ] &&
           [ "$(cat "$dist/.built-sha" 2>/dev/null)" = "$(staging_head "$root")" ] &&
           [ "$(cat "$dist/.source-tree" 2>/dev/null)" = "$(fake_source_tree shim)" ]; then
        pass "staging: shim -> DIR/agent-shim/claude/shim/dist/main.js with its stamps"
    else
        fail "staging: shim -> DIR/agent-shim/claude/shim/dist/main.js with its stamps" \
             "staged: $(find "$out" -type f 2>/dev/null)"
    fi
    rm -rf "$root"
}

t_out_stages_the_webapp() {
    local root out dist; root="$(new_staging_root)"; STAGING_ROOT="$root"
    out="$root/staging"; dist="$out/webapp/dist"
    WEBAPP_ENTRY_HASH=StagedHash1 run_script "$root" --out "$out" webapp >/dev/null
    if [ -f "$dist/index.html" ] &&
           [ "$(cat "$dist/.built-sha" 2>/dev/null)" = "$(staging_head "$root")" ] &&
           [ "$(cat "$dist/.source-tree" 2>/dev/null)" = "$(fake_source_tree webapp)" ] &&
           [ "$(cat "$dist/.build-id" 2>/dev/null)" = StagedHash1 ] &&
           grep -qxF "npm run build -- --outDir $dist --emptyOutDir" "$root/stub.log"; then
        pass "staging: webapp -> the whole dist in DIR/webapp/dist with its stamps"
    else
        fail "staging: webapp -> the whole dist in DIR/webapp/dist with its stamps" \
             "staged: $(find "$out" -type f 2>/dev/null) stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_out_stages_the_daemon() {
    local root out bin; root="$(new_staging_root)"; STAGING_ROOT="$root"
    out="$root/staging"; bin="$out/daemon/bin"
    run_script "$root" --out "$out" daemon >/dev/null
    if [ -f "$bin/zettel" ] &&
           [ "$(cat "$bin/.built-sha" 2>/dev/null)" = "$(staging_head "$root")" ] &&
           [ "$(cat "$bin/.source-tree" 2>/dev/null)" = "$(fake_source_tree daemon)" ]; then
        pass "staging: daemon -> DIR/daemon/bin/zettel with its stamps"
    else
        fail "staging: daemon -> DIR/daemon/bin/zettel with its stamps" \
             "staged: $(find "$out" -type f 2>/dev/null)"
    fi
    rm -rf "$root"
}

# t_out_stages_a_cache_bin_service TARGET NAME — one staged cache-bin binary.
t_out_stages_a_cache_bin_service() {
    local target="$1" name="$2" root out bin; root="$(new_staging_root)"; STAGING_ROOT="$root"
    out="$root/staging"; bin="$out/cache-bin"
    run_script "$root" --out "$out" "$target" >/dev/null
    if [ -f "$bin/$name" ] &&
           [ "$(cat "$bin/.$name.built-sha" 2>/dev/null)" = "$(staging_head "$root")" ] &&
           [ "$(cat "$bin/.$name.source-tree" 2>/dev/null)" = "$(fake_source_tree "$name")" ]; then
        pass "staging: $target -> DIR/cache-bin/$name with its stamps"
    else
        fail "staging: $target -> DIR/cache-bin/$name with its stamps" \
             "staged: $(find "$out" -type f 2>/dev/null)"
    fi
    rm -rf "$root"
}

# launcher_case ROOT — a stand-in bin/build-launcher.sh in ROOT that logs its
# argv into the stub log and builds a bundle at its --out, and a swift on PATH.
launcher_case() {
    local root="$1"
    cat > "$root/bin/build-launcher.sh" <<'STUB'
#!/usr/bin/env bash
printf 'build-launcher %s\n' "$*" >> "$STUB_LOG"
mkdir -p "$2/Contents/MacOS" && printf 'learn\n' > "$2/Contents/MacOS/Zettel"
STUB
    chmod +x "$root/bin/build-launcher.sh"
}

# The launcher (macOS only): staged, it is built into cache-bin and NOT
# installed (the deploy installs it); in place, build-launcher.sh installs it.
t_launcher_stages_without_installing_and_installs_in_place() {
    if [ "$(uname)" != Darwin ]; then
        pass "launcher: skipped off macOS, where the target refuses"
        return
    fi
    local root out bin; root="$(new_staging_root)"; STAGING_ROOT="$root"
    launcher_case "$root"
    out="$root/staging"; bin="$out/cache-bin"
    run_script "$root" --out "$out" launcher >/dev/null
    local staged; staged="$(cat "$root/stub.log")"
    : > "$root/stub.log"
    run_script "$root" --force launcher >/dev/null
    local inplace; inplace="$(cat "$root/stub.log")"
    if [ -f "$bin/Zettel.app/Contents/MacOS/Zettel" ] &&
           [ "$(cat "$bin/.Zettel.app.built-sha" 2>/dev/null)" = "$(staging_head "$root")" ] &&
           [ "$(cat "$bin/.Zettel.app.source-tree" 2>/dev/null)" = "$(fake_source_tree launcher)" ] &&
           [ "$staged" = "build-launcher --out $bin/Zettel.app --no-install" ] &&
           [ "$inplace" = "build-launcher --out $root/home/Zettel Home/bin/Zettel.app.staged" ]; then
        pass "launcher: staged without installing, with its stamps; in place it installs"
    else
        fail "launcher: staged without installing, with its stamps; in place it installs" \
             "staged: $staged | in place: $inplace | files: $(find "$out" -type f 2>/dev/null)"
    fi
    rm -rf "$root"
}

t_out_writes_nothing_live() {
    local root live; root="$(new_staging_root)"
    # 8 build lines: shim's npm build, the webapp's testrun build and seeded
    # typecheck line and npm build, and the four Go builds.
    run_script "$root" --out "$root/staging" shim webapp daemon store sidecar lock >/dev/null
    live="$(live_files "$root")"
    if [ -z "$live" ] && [ "$(grep -c 'build' "$root/stub.log")" -eq 8 ]; then
        pass "staging: a staging run writes nothing into the live artifact locations"
    else
        fail "staging: a staging run writes nothing into the live artifact locations" \
             "live: $live stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# In place, a fixture whose stamps match the source revision is fresh and
# nothing builds, services included. This is the control for the staging case
# below it: the same fixture under --out must build every target.
t_in_place_fresh_fixture_builds_nothing() {
    local root; root="$(new_staging_root)"
    make_fresh_artifacts "$root"
    run_script "$root" shim webapp daemon store sidecar lock >/dev/null
    if [ ! -s "$root/stub.log" ]; then
        pass "staleness: in place, fresh stamps still skip every build"
    else
        fail "staleness: in place, fresh stamps still skip every build" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# REUSE. A staging run copies an installed artifact whose stamp is the source
# tree standing now, and builds anything else. The fixture's live artifacts are
# fresh by every stamp (make_fresh_artifacts), so every target is reused.

# outcome_of ROOT-OUTPUT TARGET — the `outcome=` the script reported for TARGET.
outcome_of() {
    printf '%s\n' "$1" | sed -n "s/^\[build-frontend\] outcome target=$2 source_tree=[^ ]* outcome=\(.*\)\$/\1/p"
}

t_out_reuses_every_installed_artifact_of_an_unchanged_tree() {
    local root out log; root="$(new_staging_root)"; STAGING_ROOT="$root"
    make_fresh_artifacts "$root"
    out="$root/staging"
    log="$(run_script "$root" --out "$out" shim webapp daemon store sidecar lock)"
    if ! grep -q '^npm run build' "$root/stub.log" && ! grep -q '^go build' "$root/stub.log" &&
           [ "$(cat "$out/agent-shim/claude/shim/dist/main.js")" = "$(cat "$root/agent-shim/claude/shim/dist/main.js")" ] &&
           cmp -s "$root/daemon/bin/zettel" "$out/daemon/bin/zettel" &&
           cmp -s "$root/home/Zettel Home/bin/shim-lock" "$out/cache-bin/shim-lock" &&
           [ "$(outcome_of "$log" shim)" = reused ] && [ "$(outcome_of "$log" daemon)" = reused ] &&
           [ "$(outcome_of "$log" shim-lock)" = reused ]; then
        pass "reuse: every installed artifact of an unchanged tree is copied, nothing builds"
    else
        fail "reuse: every installed artifact of an unchanged tree is copied, nothing builds" \
             "stub.log: $(cat "$root/stub.log") | log: $log"
    fi
    rm -rf "$root"
}

# The copy's stamps say what a fresh build's would: the source tree standing now,
# and the revision standing now (not the one the installed artifact recorded).
t_out_reuse_stamps_the_staged_artifact_like_a_fresh_build() {
    local root out; root="$(new_staging_root)"; STAGING_ROOT="$root"
    make_fresh_artifacts "$root"
    printf 'oldrevision\n' > "$root/daemon/bin/.built-sha"
    out="$root/staging"
    run_script "$root" --out "$out" daemon store >/dev/null
    if [ "$(cat "$out/daemon/bin/.built-sha")" = "$(staging_head "$root")" ] &&
           [ "$(cat "$out/daemon/bin/.source-tree")" = "$(fake_source_tree daemon)" ] &&
           [ "$(cat "$out/cache-bin/.shim-store.built-sha")" = "$(staging_head "$root")" ] &&
           [ "$(cat "$out/cache-bin/.shim-store.source-tree")" = "$(fake_source_tree shim-store)" ]; then
        pass "reuse: the staged copy is stamped with the revision and source tree standing now"
    else
        fail "reuse: the staged copy is stamped with the revision and source tree standing now" \
             "files: $(find "$out" -type f | sort | tr '\n' ' ')"
    fi
    rm -rf "$root"
}

t_out_reuse_takes_the_webapp_build_id_from_the_copied_dist() {
    local root out; root="$(new_staging_root)"; STAGING_ROOT="$root"
    make_fresh_artifacts "$root"
    write_webapp_index "$root/webapp/dist/index.html" InstalledHash9
    out="$root/staging"
    run_script "$root" --out "$out" webapp >/dev/null
    if ! grep -q '^npm run build' "$root/stub.log" &&
           [ "$(cat "$out/webapp/dist/.build-id")" = InstalledHash9 ] &&
           [ "$(cat "$out/webapp/dist/.source-tree")" = "$(fake_source_tree webapp)" ]; then
        pass "reuse: the webapp's build id is read from the copied dist"
    else
        fail "reuse: the webapp's build id is read from the copied dist" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# The daemon's lifecycle snapshot is not part of the copied binary.
t_out_reuse_snapshots_the_lifecycle_config_beside_the_daemon() {
    local root out; root="$(new_staging_root)"
    mkdir -p "$root/.zettel"; printf 'deploy_checks: {}\n' > "$root/.zettel/lifecycle.yaml"
    git -C "$root" add -A && git -C "$root" commit -qm lifecycle
    STAGING_ROOT="$root"; make_fresh_artifacts "$root"
    out="$root/staging"
    run_script "$root" --out "$out" daemon >/dev/null
    if ! grep -q '^go build' "$root/stub.log" && cmp -s "$root/.zettel/lifecycle.yaml" "$out/daemon/bin/lifecycle.yaml"; then
        pass "reuse: a reused daemon gets the lifecycle config snapshot beside it"
    else
        fail "reuse: a reused daemon gets the lifecycle config snapshot beside it" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# Every reason to build instead. Each one runs the daemon and the store, whose
# builds the stub log shows.
reuse_declines_case() {
    # reuse_declines_case DESCRIPTION SETUP-FUNCTION
    local what="$1" setup="$2" root log; root="$(new_staging_root)"; STAGING_ROOT="$root"
    make_fresh_artifacts "$root"
    "$setup" "$root"
    log="$(run_script "$root" --out "$root/staging" daemon store 2>&1)"
    if [ "$(grep -c '^go build' "$root/stub.log")" -eq 2 ] &&
           [ "$(outcome_of "$log" daemon)" = built ] && [ "$(outcome_of "$log" shim-store)" = built ]; then
        pass "reuse: $what builds"
    else
        fail "reuse: $what builds" "stub.log: $(cat "$root/stub.log") | log: $log"
    fi
    rm -rf "$root"
}
setup_dirty_tree() { echo "// edit" >> "$1/daemon/cmd/zettel/main.go"; echo "// edit" >> "$1/agent-shim/shim-store/main.go"; }
setup_missing_stamp() { rm -f "$1/daemon/bin/.source-tree" "$1/home/Zettel Home/bin/.shim-store.source-tree"; }
setup_mismatched_stamp() {
    printf 'deadbeef\n' > "$1/daemon/bin/.source-tree"
    printf 'deadbeef\n' > "$1/home/Zettel Home/bin/.shim-store.source-tree"
}
setup_missing_artifact() { rm -f "$1/daemon/bin/zettel" "$1/home/Zettel Home/bin/shim-store"; }
setup_other_toolchain() { export FAKE_GO_TOOLCHAIN=go2.0; }
setup_daemon_built_for_another_checkout() {
    fake_go_binary "$1" go1.0 "-w -X zettel/daemon/internal/checkout.builtFrom=/elsewhere" > "$1/daemon/bin/zettel"
    rm -f "$1/home/Zettel Home/bin/.shim-store.source-tree"
}

t_out_reuse_declines_a_dirty_tree() { reuse_declines_case "a dirty tree" setup_dirty_tree; }
t_out_reuse_declines_a_missing_stamp() { reuse_declines_case "a missing stamp" setup_missing_stamp; }
t_out_reuse_declines_a_mismatched_stamp() { reuse_declines_case "a stamp of another source tree" setup_mismatched_stamp; }
t_out_reuse_declines_a_missing_artifact() { reuse_declines_case "a missing installed artifact" setup_missing_artifact; }
t_out_reuse_declines_a_binary_of_another_toolchain() {
    ( reuse_declines_case "a binary linked by another Go toolchain" setup_other_toolchain )
}
t_out_reuse_declines_a_daemon_built_for_another_checkout() {
    # The store is reused here, so only the daemon must build.
    local root log; root="$(new_staging_root)"; STAGING_ROOT="$root"
    make_fresh_artifacts "$root"; setup_daemon_built_for_another_checkout "$root"
    stamp_fresh_source_trees "$root"
    log="$(run_script "$root" --out "$root/staging" daemon store 2>&1)"
    if [ "$(grep -c '^go build' "$root/stub.log")" -eq 1 ] &&
           [ "$(outcome_of "$log" daemon)" = built ] && [ "$(outcome_of "$log" shim-store)" = reused ] &&
           grep -q "builtFrom=$root" "$root/staging/daemon/bin/zettel"; then
        pass "reuse: a daemon linked for another checkout builds, with this checkout's root"
    else
        fail "reuse: a daemon linked for another checkout builds, with this checkout's root" \
             "stub.log: $(cat "$root/stub.log") | log: $log"
    fi
    rm -rf "$root"
}

# --- reuse of a Go binary is the go command's answer, by build ID ----------

t_out_reuse_asks_the_go_command_of_every_go_binary() {
    local root out log; root="$(new_staging_root)"; STAGING_ROOT="$root"
    make_fresh_artifacts "$root"
    out="$root/staging"
    log="$(run_script "$root" --out "$out" daemon store)"
    if grep -q "^go (unchanged) build .* -o $out/daemon/bin/zettel ./cmd/zettel$" "$root/stub.log" &&
           grep -q "^go (unchanged) build .* -o $out/cache-bin/shim-store \.$" "$root/stub.log" &&
           [ "$(outcome_of "$log" daemon)" = reused ] && [ "$(outcome_of "$log" shim-store)" = reused ]; then
        pass "reuse: each installed Go binary is reused only once the go command, building into its staged copy, leaves it untouched"
    else
        fail "reuse: each installed Go binary is reused only once the go command, building into its staged copy, leaves it untouched" \
             "stub.log: $(cat "$root/stub.log") | log: $log"
    fi
    rm -rf "$root"
}

t_out_reuse_declines_a_service_linked_with_debug_information() {
    local root out log; root="$(new_staging_root)"; STAGING_ROOT="$root"
    make_fresh_artifacts "$root"
    fake_go_binary "$root" go1.0 "" > "$root/home/Zettel Home/bin/shim-store"
    out="$root/staging"
    log="$(run_script "$root" --out "$out" store)"
    if [ "$(outcome_of "$log" shim-store)" = built ] &&
           cmp -s <(fake_go_binary "$root" go1.0 "-w") "$out/cache-bin/shim-store"; then
        pass "reuse: an installed service linked with DWARF is rebuilt, linked with -w"
    else
        fail "reuse: an installed service linked with DWARF is rebuilt, linked with -w" \
             "stub.log: $(cat "$root/stub.log") | log: $log"
    fi
    rm -rf "$root"
}

t_out_reuse_declines_a_binary_with_no_build_id() {
    local root out log; root="$(new_staging_root)"; STAGING_ROOT="$root"
    make_fresh_artifacts "$root"
    printf 'not linked by go\n' > "$root/home/Zettel Home/bin/shim-store"
    out="$root/staging"
    log="$(run_script "$root" --out "$out" store)"
    if [ "$(outcome_of "$log" shim-store)" = built ] &&
           cmp -s <(fake_go_binary "$root" go1.0 "-w") "$out/cache-bin/shim-store"; then
        pass "reuse: an installed file with no Go build ID is not reused, and is built"
    else
        fail "reuse: an installed file with no Go build ID is not reused, and is built" \
             "stub.log: $(cat "$root/stub.log") | log: $log"
    fi
    rm -rf "$root"
}

# The check builds into the staged copy, so the installed binary it declines
# is never written, and the build after it links once, not twice.
t_out_reuse_check_writes_nothing_live_and_links_once() {
    local root out log before; root="$(new_staging_root)"; STAGING_ROOT="$root"
    make_fresh_artifacts "$root"; setup_daemon_built_for_another_checkout "$root"
    stamp_fresh_source_trees "$root"
    before="$(cat "$root/daemon/bin/zettel")"
    out="$root/staging"
    log="$(run_script "$root" --out "$out" daemon)"
    if [ "$(cat "$root/daemon/bin/zettel")" = "$before" ] &&
           [ "$(grep -c "^go build .* -o $out/daemon/bin/zettel " "$root/stub.log")" -eq 1 ] &&
           [ "$(grep -c "^go (unchanged) build .* -o $out/daemon/bin/zettel " "$root/stub.log")" -eq 1 ] &&
           [ "$(outcome_of "$log" daemon)" = built ]; then
        pass "reuse: a declined check leaves the installed daemon untouched and the daemon is linked once"
    else
        fail "reuse: a declined check leaves the installed daemon untouched and the daemon is linked once" \
             "stub.log: $(cat "$root/stub.log") | log: $log"
    fi
    rm -rf "$root"
}

t_out_reuse_check_failing_build_fails_the_target() {
    local root out rc log; root="$(new_staging_root)"; STAGING_ROOT="$root"
    make_fresh_artifacts "$root"
    out="$root/staging"
    set +e
    log="$(FAKE_GO_FAIL=build run_script "$root" --out "$out" store 2>&1)"
    rc=$?
    set -e
    if [ "$rc" -ne 0 ] && ! grep -q "outcome target=shim-store .* outcome=reused" <<<"$log" &&
           grep -q "stub: FAKE_GO_FAIL=build" <<<"$log"; then
        pass "reuse: a go build that fails while checking the installed binary fails the target loudly"
    else
        fail "reuse: a go build that fails while checking the installed binary fails the target loudly" \
             "rc $rc | stub.log: $(cat "$root/stub.log") | log: $log"
    fi
    rm -rf "$root"
}

t_out_go_builds_link_without_dwarf() {
    local root; root="$(new_staging_root)"
    run_script "$root" --out "$root/staging" daemon store sidecar lock >/dev/null
    if [ "$(grep -c '^go build' "$root/stub.log")" -eq 4 ] &&
           go_builds_all_pass "-ldflags -w" "$root/stub.log"; then
        pass "link: every staged go build links without DWARF, -w first in its one -ldflags"
    else
        fail "link: every staged go build links without DWARF, -w first in its one -ldflags" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# committed_launcher_case ROOT — launcher_case, with launcher sources the
# fixture's checkout tracks, so the launcher has a source-tree id to stamp.
committed_launcher_case() {
    local root="$1"
    launcher_case "$root"
    mkdir -p "$root/launcher"; echo "// swift package" > "$root/launcher/Package.swift"
    mkdir -p "$root/proto/gen/swift"; echo "// bindings" > "$root/proto/gen/swift/bindings.swift"
    git -C "$root" add -A && git -C "$root" commit -qm launcher
}

# The launcher is installed in the Applications directory with its stamps
# beside it, so that is where a staging run looks.
t_out_reuse_copies_the_installed_launcher() {
    if [ "$(uname)" != Darwin ]; then
        pass "reuse: the launcher is skipped off macOS"
        return
    fi
    local root out apps log; root="$(new_staging_root)"; STAGING_ROOT="$root"
    committed_launcher_case "$root"
    apps="$root/home/Zettel Home/Applications"
    mkdir -p "$apps/Zettel.app/Contents/MacOS"; printf 'installed\n' > "$apps/Zettel.app/Contents/MacOS/Zettel"
    printf '%s\n' "$(fake_source_tree launcher)" > "$apps/.Zettel.app.source-tree"
    out="$root/staging"
    log="$(run_script "$root" --out "$out" launcher)"
    if [ ! -s "$root/stub.log" ] &&
           [ "$(cat "$out/cache-bin/Zettel.app/Contents/MacOS/Zettel")" = installed ] &&
           [ "$(cat "$out/cache-bin/.Zettel.app.source-tree")" = "$(fake_source_tree launcher)" ] &&
           [ "$(outcome_of "$log" launcher)" = reused ]; then
        pass "reuse: the installed launcher is copied, with no build-launcher run"
    else
        fail "reuse: the installed launcher is copied, with no build-launcher run" \
             "stub.log: $(cat "$root/stub.log") | log: $log"
    fi
    rm -rf "$root"
}

# In place, a launcher build stamps the app it installed.
t_in_place_launcher_stamps_the_installed_app() {
    if [ "$(uname)" != Darwin ]; then
        pass "reuse: the launcher is skipped off macOS"
        return
    fi
    local root; root="$(new_staging_root)"; STAGING_ROOT="$root"
    committed_launcher_case "$root"
    run_script "$root" --force launcher >/dev/null
    if [ "$(cat "$root/home/Zettel Home/Applications/.Zettel.app.source-tree" 2>/dev/null)" = "$(fake_source_tree launcher)" ]; then
        pass "reuse: an in-place launcher build stamps the installed app's directory"
    else
        fail "reuse: an in-place launcher build stamps the installed app's directory" \
             "files: $(find "$root/home" -type f 2>/dev/null)"
    fi
    rm -rf "$root"
}

t_out_logs_a_built_target_with_its_source_tree() {
    local root log; root="$(new_staging_root)"; STAGING_ROOT="$root"
    log="$(run_script "$root" --out "$root/staging" store)"
    if grep -qxF "[build-frontend] outcome target=shim-store source_tree=$(fake_source_tree shim-store) outcome=built" <<<"$log"; then
        pass "reuse: a built target's outcome line names the target and its source tree"
    else
        fail "reuse: a built target's outcome line names the target and its source tree" "log: $log"
    fi
    rm -rf "$root"
}

t_out_go_builds_pass_trimpath() {
    local root; root="$(new_staging_root)"
    run_script "$root" --out "$root/staging" daemon store sidecar lock >/dev/null
    if [ "$(grep -c '^go build' "$root/stub.log")" -eq 4 ] &&
           go_builds_all_pass -trimpath "$root/stub.log"; then
        pass "trimpath: every staged go build passes -trimpath"
    else
        fail "trimpath: every staged go build passes -trimpath" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_out_go_builds_pass_buildvcs_false() {
    local root; root="$(new_staging_root)"
    run_script "$root" --out "$root/staging" daemon store sidecar lock >/dev/null
    if [ "$(grep -c '^go build' "$root/stub.log")" -eq 4 ] &&
           go_builds_all_pass -buildvcs=false "$root/stub.log"; then
        pass "buildvcs: every staged go build passes -buildvcs=false"
    else
        fail "buildvcs: every staged go build passes -buildvcs=false" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_out_refuses_a_relative_dir() {
    local root rc out; root="$(new_staging_root)"
    set +e
    out="$(run_script "$root" --out relative/staging daemon 2>&1)"
    rc=$?
    set -e
    if [ "$rc" -eq 1 ] && grep -q "must be an absolute directory" <<<"$out" &&
           [ ! -s "$root/stub.log" ]; then
        pass "staging: a relative --out dir is refused with exit 1 before any build"
    else
        fail "staging: a relative --out dir is refused with exit 1 before any build" \
             "rc=$rc out=$out stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_out_creates_an_absent_dir() {
    local root; root="$(new_staging_root)"
    run_script "$root" --out "$root/not/yet/there" deps >/dev/null
    if [ -d "$root/not/yet/there" ]; then
        pass "staging: an absent --out dir is created"
    else
        fail "staging: an absent --out dir is created" "no $root/not/yet/there"
    fi
    rm -rf "$root"
}

# ---------------------------------------------------------------------------
# ensure-deps.sh — never installs through a shared-store symlink.
#
# The npm stub models what real `npm ci` did to the store on 2026-09-23: it
# empties whatever node_modules NAMES before installing, so installing
# through a link wipes the store entry. `npm ls` passes only when the tree
# carries its `.ok` marker.
ENSURE_DEPS="$THIS_DIR/ensure-deps.sh"

# ed_complete_tree DIR — make DIR a node_modules tree the stubs' `npm ls`
# accepts (its `.ok` marker) that a finished `npm ci` wrote (its
# .package-lock.json): the complete install lib-node-store.sh's
# node_tree_complete requires.
ed_complete_tree() {
    mkdir -p "$1" && echo ok > "$1/.ok" && : > "$1/.package-lock.json"
}

ed_fixture() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    mkdir -p "$root/bin" "$root/pkg" "$root/store/node_modules"
    echo '{"name":"pkg"}' > "$root/pkg/package.json"
    echo '{"lockfileVersion":3,"packages":{}}' > "$root/pkg/package-lock.json"
    ed_complete_tree "$root/store/node_modules"
    cat > "$root/bin/npm" <<'EOF'
#!/usr/bin/env bash
echo "npm $*" >> "$ED_LOG"
case "${1:-}" in
    ls) [ -f node_modules/.ok ] ;;
    ci)
        if [ -L node_modules ]; then
            find "$(readlink node_modules)" -mindepth 1 -delete
        else
            rm -rf node_modules
        fi
        mkdir -p node_modules && echo ok > node_modules/.ok && : > node_modules/.package-lock.json ;;
esac
EOF
    chmod +x "$root/bin/npm"
    echo "$root"
}

# ed_run ROOT [PKG] — ensure-deps over ROOT/pkg (or PKG), its shared store
# ROOT/nstore.
ed_run() {
    local root="$1"
    ED_LOG="$root/npm.log" ZETTEL_NODE_STORE="$root/nstore" PATH="$root/bin:$PATH" \
        bash "$ENSURE_DEPS" "${2:-$root/pkg}" 2>"$root/stderr"
}

# ed_entry ROOT — the store entry ROOT/pkg's manifest keys.
ed_entry() {
    echo "$1/nstore/pkg-$(store_key_of "$1/pkg/package-lock.json")"
}

t_ensure_deps_leaves_a_satisfied_link_alone() {
    local root; root="$(ed_fixture)"
    ln -s "$root/store/node_modules" "$root/pkg/node_modules"
    ed_run "$root"
    if [ -L "$root/pkg/node_modules" ] && ! grep -q '^npm ci' "$root/npm.log"; then
        pass "ensure-deps: a link whose tree satisfies the package is left alone"
    else
        fail "ensure-deps: a link whose tree satisfies the package is left alone" "$(cat "$root/npm.log")"
    fi
    rm -rf "$root"
}

t_ensure_deps_never_empties_the_store_through_a_link() {
    local root; root="$(ed_fixture)"
    rm "$root/store/node_modules/.ok"
    echo other > "$root/store/node_modules/other-worktrees-dep"
    ln -s "$root/store/node_modules" "$root/pkg/node_modules"
    ed_run "$root"
    if [ -f "$root/store/node_modules/other-worktrees-dep" ]; then
        pass "ensure-deps: an unsatisfied link never has its store entry emptied"
    else
        fail "ensure-deps: an unsatisfied link never has its store entry emptied" "the store entry was wiped"
    fi
    rm -rf "$root"
}

t_ensure_deps_installs_privately_in_place_of_an_unsatisfied_link() {
    local root; root="$(ed_fixture)"
    rm "$root/store/node_modules/.ok"
    ln -s "$root/store/node_modules" "$root/pkg/node_modules"
    ed_run "$root"
    if [ -d "$root/pkg/node_modules" ] && [ ! -L "$root/pkg/node_modules" ] &&
        [ -f "$root/pkg/node_modules/.ok" ] && grep -q 'removing the LINK only' "$root/stderr"; then
        pass "ensure-deps: an unsatisfied link is replaced by a private install, loudly"
    else
        fail "ensure-deps: an unsatisfied link is replaced by a private install, loudly" "$(cat "$root/stderr")"
    fi
    rm -rf "$root"
}

t_ensure_deps_links_an_absent_tree_into_the_store() {
    local root entry; root="$(ed_fixture)"; entry="$(ed_entry "$root")"
    ed_run "$root"
    if [ -L "$root/pkg/node_modules" ] && [ "$(readlink "$root/pkg/node_modules")" = "$entry/node_modules" ] &&
           [ -f "$root/pkg/node_modules/.ok" ] && grep -q '^npm ci' "$root/npm.log"; then
        pass "ensure-deps: an absent node_modules is installed once in the store and linked"
    else
        fail "ensure-deps: an absent node_modules is installed once in the store and linked" "$(cat "$root/stderr")"
    fi
    rm -rf "$root"
}

t_ensure_deps_links_a_second_checkout_without_installing() {
    local root; root="$(ed_fixture)"
    mkdir -p "$root/second/pkg" && cp "$root/pkg/package.json" "$root/pkg/package-lock.json" "$root/second/pkg/"
    ed_run "$root"
    : > "$root/npm.log"
    ed_run "$root" "$root/second/pkg"
    if [ -L "$root/second/pkg/node_modules" ] && ! grep -q '^npm ci' "$root/npm.log"; then
        pass "ensure-deps: a second checkout on the same lockfile links the store entry and installs nothing"
    else
        fail "ensure-deps: a second checkout links without installing" "$(cat "$root/npm.log")"
    fi
    rm -rf "$root"
}

t_ensure_deps_fails_loudly_when_the_store_install_fails() {
    local root rc=0; root="$(ed_fixture)"
    printf '#!/usr/bin/env bash\necho "npm $*" >> "$ED_LOG"\n[ "${1:-}" = ci ] && exit 7\nexit 1\n' > "$root/bin/npm"
    ed_run "$root" || rc=$?
    if [ "$rc" -ne 0 ] && [ ! -e "$root/pkg/node_modules" ] && [ ! -L "$root/pkg/node_modules" ] &&
           grep -q 'could not be installed' "$root/stderr" && grep -q 'could not be linked into the shared store' "$root/stderr"; then
        pass "ensure-deps: a store install that fails fails loudly and links nothing"
    else
        fail "ensure-deps: a failed store install fails loudly" "rc=$rc $(cat "$root/stderr")"
    fi
    rm -rf "$root"
}

# ed_hung_npm ROOT — an npm stub whose install never ends: it reads a fifo
# nobody writes.
ed_hung_npm() {
    mkfifo "$1/never"
    printf '#!/usr/bin/env bash\necho "npm $*" >> "$ED_LOG"\ncase "${1:-}" in ci) read -r _ < "%s/never" ;; ls) exit 1 ;; esac\n' "$1" > "$1/bin/npm"
}

t_ensure_deps_kills_an_install_past_its_bound() {
    local root rc=0; root="$(ed_fixture)"
    ed_hung_npm "$root"
    # A private tree an install was cut short in, so the install is private.
    mkdir -p "$root/pkg/node_modules"
    ZETTEL_NODE_INSTALL_SECS=1 ed_run "$root" || rc=$?
    if [ "$rc" -eq 124 ] && grep -q "npm ci of $root/pkg ran past its 1s bound" "$root/stderr" &&
           ! pgrep -f "$root/never" >/dev/null; then
        pass "ensure-deps: an install past its bound is killed with every process under it, loudly"
    else
        fail "ensure-deps: an install past its bound is killed" "rc=$rc $(cat "$root/stderr")"
    fi
    rm -rf "$root"
}

t_a_store_install_past_its_bound_fails_and_links_nothing() {
    local root rc=0; root="$(ed_fixture)"
    ed_hung_npm "$root"
    ZETTEL_NODE_INSTALL_SECS=1 ed_run "$root" || rc=$?
    if [ "$rc" -ne 0 ] && grep -q "ran past its 1s bound" "$root/stderr" && [ ! -L "$root/pkg/node_modules" ] &&
           [ -z "$(ls -A "$(ed_entry "$root")/.trees" 2>/dev/null)" ]; then
        pass "store: an install past its bound fails the link and leaves no tree behind"
    else
        fail "store: an install past its bound fails the link" "rc=$rc $(cat "$root/stderr")"
    fi
    rm -rf "$root"
}

t_ensure_deps_installs_nothing_a_lock_holder_already_installed() {
    local root; root="$(ed_fixture)"
    # Arrange: another installer holds the package's install lock, alive.
    mkdir "$root/pkg/.node_modules.lock" && echo "$$" > "$root/pkg/.node_modules.lock/pid"
    ED_LOG="$root/npm.log" ZETTEL_NODE_STORE="$root/nstore" PATH="$root/bin:$PATH" bash "$ENSURE_DEPS" "$root/pkg" 2>"$root/stderr" &
    local waiter=$!
    # Act: once the waiter has seen the deps unsatisfied, the holder finishes
    # its install and releases the lock.
    until grep -q '^npm ls' "$root/npm.log" 2>/dev/null; do :; done
    ed_complete_tree "$root/pkg/node_modules"
    rm -rf "$root/pkg/.node_modules.lock"
    local rc=0
    wait "$waiter" || rc=$?
    # Assert
    if [ "$rc" -eq 0 ] && ! grep -q '^npm ci' "$root/npm.log"; then
        pass "ensure-deps: a caller waiting on the install lock installs nothing the holder installed"
    else
        fail "ensure-deps: a caller waiting on the install lock installs nothing the holder installed" "rc=$rc $(cat "$root/npm.log")"
    fi
    rm -rf "$root"
}

t_ensure_deps_fails_at_once_when_the_install_lock_cannot_be_made() {
    local root rc=0; root="$(ed_fixture)"
    # Arrange: the package directory takes no new entry, as a confined run's.
    chmod a-w "$root/pkg"
    # Act
    ZETTEL_NODE_STORE_REPAIR_WAIT_SECS=1 ed_run "$root" || rc=$?
    chmod u+w "$root/pkg"
    # Assert
    if [ "$rc" -ne 0 ] && grep -q "could not take the repair lock .*Permission denied" "$root/stderr" &&
           ! grep -q "waiting for the repair" "$root/stderr"; then
        pass "ensure-deps: a lock that cannot be made fails at once"
    else
        fail "ensure-deps: a lock that cannot be made fails at once" "rc=$rc $(cat "$root/stderr")"
    fi
    rm -rf "$root"
}

t_ensure_deps_reinstalls_a_tree_an_install_was_cut_short_in() {
    local root; root="$(ed_fixture)"
    # Arrange: a private tree `npm ls` accepts, but with no .package-lock.json,
    # as a killed `npm ci` leaves it.
    mkdir -p "$root/pkg/node_modules" && echo ok > "$root/pkg/node_modules/.ok"
    # Act
    ed_run "$root"
    # Assert
    if grep -q '^npm ci' "$root/npm.log" && [ -f "$root/pkg/node_modules/.package-lock.json" ]; then
        pass "ensure-deps: a tree an install was cut short in is reinstalled"
    else
        fail "ensure-deps: a tree an install was cut short in is reinstalled" "$(cat "$root/npm.log")"
    fi
    rm -rf "$root"
}

t_ensure_deps_releases_the_install_lock() {
    local root; root="$(ed_fixture)"
    ed_run "$root"
    if [ -f "$root/pkg/node_modules/.ok" ] && [ ! -e "$root/pkg/.node_modules.lock" ]; then
        pass "ensure-deps: the install lock is released once the install ends"
    else
        fail "ensure-deps: the install lock is released once the install ends" "$(ls -a "$root/pkg")"
    fi
    rm -rf "$root"
}

t_ensure_deps_releases_the_install_lock_when_the_install_fails() {
    local root; root="$(ed_fixture)"
    printf '#!/usr/bin/env bash\necho "npm $*" >> "$ED_LOG"\n[ "${1:-}" = ci ] && exit 7\nexit 1\n' > "$root/bin/npm"
    ed_run "$root" || true
    if [ ! -e "$root/pkg/.node_modules.lock" ]; then
        pass "ensure-deps: a failed install releases the install lock"
    else
        fail "ensure-deps: a failed install releases the install lock" "$(ls -a "$root/pkg")"
    fi
    rm -rf "$root"
}

t_ensure_deps_fails_when_the_install_fails() {
    local root; root="$(ed_fixture)"
    # A private tree an install was cut short in, so the install is private.
    mkdir -p "$root/pkg/node_modules"
    printf '#!/usr/bin/env bash\necho "npm $*" >> "$ED_LOG"\n[ "${1:-}" = ci ] && exit 7\nexit 1\n' > "$root/bin/npm"
    local rc=0
    ed_run "$root" || rc=$?
    if [ "$rc" -eq 7 ]; then
        pass "ensure-deps: a failed install fails with npm's own status"
    else
        fail "ensure-deps: a failed install fails with npm's own status" "rc=$rc"
    fi
    rm -rf "$root"
}

# ---------------------------------------------------------------------------
# ensure-e2e-deps.sh — the e2e suite provisions its own npm deps.
#
# The fixture is a copy of the Zettel bin/ beside a stub ensure-deps.sh
# that logs the package it was handed and exits EED_FAIL_STATUS for the
# package named by EED_FAIL_PACKAGE.
eed_fixture() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    # THE ROOT IS NORMALIZED, because the scripts under test name packages by
    # a path they resolved with cd: a TMPDIR ending in "/" (macOS's own
    # /var/folders/.../T/) made this root carry a "//" the scripts' paths do
    # not, and EED_ROOT then stripped nothing.
    root="$(cd "$root" && pwd)"
    mkdir -p "$root/bin" "$root/agent-shim/claude/shim" "$root/webapp" "$root/e2e"
    cp "$THIS_DIR/ensure-e2e-deps.sh" "$THIS_DIR/test-e2e.sh" "$root/bin/"
    cat > "$root/bin/ensure-deps.sh" <<'EOF'
#!/usr/bin/env bash
echo "ensure-deps ${1#"$EED_ROOT"/}" >> "$EED_LOG"
[ "${1#"$EED_ROOT"/}" = "${EED_FAIL_PACKAGE:-}" ] && exit "$EED_FAIL_STATUS"
exit 0
EOF
    mkdir -p "$root/stubs"
    cat > "$root/stubs/go" <<'EOF'
#!/usr/bin/env bash
echo "go $* in ${PWD##*/}" >> "$EED_LOG"
EOF
    chmod +x "$root/bin/ensure-deps.sh" "$root/stubs/go"
    echo "$root"
}

eed_run() {
    local root="$1"; shift
    EED_ROOT="$root" EED_LOG="$root/log" ZETTEL_BACKGROUND_PRIORITY=1 \
        PATH="$root/stubs:$PATH" "$@" 2>"$root/stderr"
}

t_ensure_e2e_deps_ensures_every_e2e_package() {
    local root; root="$(eed_fixture)"
    local rc=0
    eed_run "$root" bash "$root/bin/ensure-e2e-deps.sh" || rc=$?
    if [ "$rc" -eq 0 ] &&
        [ "$(cat "$root/log")" = "$(printf 'ensure-deps agent-shim/claude/shim\nensure-deps webapp')" ]; then
        pass "ensure-e2e-deps: the shim and the webapp are both ensured through ensure-deps.sh"
    else
        fail "ensure-e2e-deps: the shim and the webapp are both ensured through ensure-deps.sh" "rc=$rc log=$(cat "$root/log")"
    fi
    rm -rf "$root"
}

t_ensure_e2e_deps_fails_naming_the_package() {
    local root; root="$(eed_fixture)"
    local rc=0
    EED_FAIL_PACKAGE=agent-shim/claude/shim EED_FAIL_STATUS=5 \
        eed_run "$root" bash "$root/bin/ensure-e2e-deps.sh" || rc=$?
    if [ "$rc" -eq 5 ] &&
        grep -q 'ERROR: ensuring the npm deps of agent-shim/claude/shim .* failed with exit 5' "$root/stderr" &&
        ! grep -q 'ensure-deps webapp' "$root/log"; then
        pass "ensure-e2e-deps: a failed package fails with its status, named, and stops there"
    else
        fail "ensure-e2e-deps: a failed package fails with its status, named, and stops there" "rc=$rc stderr=$(cat "$root/stderr")"
    fi
    rm -rf "$root"
}

t_test_e2e_ensures_deps_before_the_suite() {
    local root; root="$(eed_fixture)"
    local rc=0
    eed_run "$root" bash "$root/bin/test-e2e.sh" >/dev/null || rc=$?
    if [ "$rc" -eq 0 ] &&
        [ "$(cat "$root/log")" = "$(printf 'ensure-deps agent-shim/claude/shim\nensure-deps webapp\ngo test ./... in e2e')" ]; then
        pass "test-e2e: the suite's npm deps are ensured before go test runs"
    else
        fail "test-e2e: the suite's npm deps are ensured before go test runs" "rc=$rc log=$(cat "$root/log")"
    fi
    rm -rf "$root"
}

t_test_e2e_never_runs_the_suite_without_its_deps() {
    local root; root="$(eed_fixture)"
    local rc=0
    EED_FAIL_PACKAGE=webapp EED_FAIL_STATUS=4 \
        eed_run "$root" bash "$root/bin/test-e2e.sh" >/dev/null || rc=$?
    if [ "$rc" -eq 4 ] && ! grep -q '^go ' "$root/log"; then
        pass "test-e2e: deps that cannot be ensured fail the suite before go test runs"
    else
        fail "test-e2e: deps that cannot be ensured fail the suite before go test runs" "rc=$rc log=$(cat "$root/log")"
    fi
    rm -rf "$root"
}

# Every unsandboxed e2e runner provisions deps through the one helper, never
# by hand-rolling its own package list.
t_e2e_runners_share_ensure_e2e_deps() {
    local runner bad=""
    for runner in test-e2e.sh e2e-perf.sh; do
        grep -q '"\$THIS_DIR/ensure-e2e-deps.sh"' "$THIS_DIR/$runner" || bad="$bad $runner(no helper)"
        grep -Eq '/ensure-deps\.sh"|^[[:space:]]*npm[[:space:]]' "$THIS_DIR/$runner" && bad="$bad $runner(hand-rolled)"
    done
    if [ -z "$bad" ]; then
        pass "e2e runners: every runner provisions npm deps through ensure-e2e-deps.sh"
    else
        fail "e2e runners: every runner provisions npm deps through ensure-e2e-deps.sh" "$bad"
    fi
}

# --- the self-healing store ---------------------------------------------------
#
# A store entry that EXISTS but does not satisfy its lockfile (emptied through a
# link on 2026-09-23, or left partial) is repaired in place, under a per-entry
# mkdir lock, into a fresh tree swapped in by rename. The npm stub here judges a
# tree by its `.ok` marker, records every call with its cwd, and REFUSES to
# install through a symlinked node_modules, recording the violation.

# make_heal_npm BINDIR — the store-aware npm stub. NPM_FAIL_IN_TREES=1 makes an
# install inside a store entry's fresh tree fail, so the repair itself fails.
make_heal_npm() {
    cat > "$1/npm" <<'NPM'
#!/usr/bin/env bash
echo "npm $* @ $PWD" >> "$STUB_LOG"
case "${1:-}" in
    ls) [ -f node_modules/.ok ]; exit $? ;;
    ci|install)
        if [ -L node_modules ]; then
            echo "INSTALL-THROUGH-LINK $PWD" >> "$STUB_LOG"
            exit 70
        fi
        case "$PWD" in
            */.trees/*) [ "${NPM_FAIL_IN_TREES:-0}" = 1 ] && exit 9 ;;
        esac
        rm -rf node_modules
        mkdir -p node_modules && echo ok > node_modules/.ok && : > node_modules/.package-lock.json ;;
esac
exit 0
NPM
    chmod +x "$1/npm"
}

# heal_fixture — a tree whose webapp links a store entry that EXISTS, keyed by
# the webapp's own manifest, with an EMPTY node_modules. Echoes the root.
heal_fixture() {
    local root key entry
    root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; make_heal_npm "$root/stubs"
    key="$(store_key_of "$root/webapp/package.json")"
    entry="$root/store/webapp-$key"
    mkdir -p "$entry/node_modules"
    cp "$root/webapp/package.json" "$entry/package.json"
    rm -rf "$root/webapp/node_modules"
    ln -s "$entry/node_modules" "$root/webapp/node_modules"
    : > "$root/stub.log"
    echo "$root"
}

# heal_entry ROOT — the store entry heal_fixture's webapp links.
heal_entry() {
    echo "$1/store/webapp-$(store_key_of "$1/webapp/package.json")"
}

# heal_lock ENTRY — the entry's repair lock, as lib-node-store.sh names it.
heal_lock() {
    echo "$(dirname "$1")/.$(basename "$1").lock"
}

t_heal_empty_entry_repaired() {
    local root entry; root="$(heal_fixture)"; entry="$(heal_entry "$root")"
    run_script "$root" deps >/dev/null 2>"$root/err"
    if [ -f "$root/webapp/node_modules/.ok" ] && [ -L "$root/webapp/node_modules" ] &&
           [ "$(readlink "$root/webapp/node_modules")" = "$entry/node_modules" ] &&
           grep -q 'REPAIRING' "$root/err"; then
        pass "heal: an EMPTY store entry is repaired in place, loudly, and the link is kept"
    else
        fail "heal: an EMPTY store entry is repaired in place" "err: $(cat "$root/err") log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_heal_partial_entry_repaired() {
    local root entry; root="$(heal_fixture)"; entry="$(heal_entry "$root")"
    echo half > "$entry/node_modules/half-installed"
    run_script "$root" deps >/dev/null 2>"$root/err"
    if [ -f "$entry/node_modules/.ok" ] && [ ! -e "$entry/node_modules/half-installed" ] &&
           [ -z "$(find "$entry/.trees" -maxdepth 1 -name 'retired-*')" ]; then
        pass "heal: a PARTIAL store entry is replaced by a whole fresh tree, the broken one retired"
    else
        fail "heal: a PARTIAL store entry is repaired" "err: $(cat "$root/err") trees: $(ls -a "$entry/.trees" 2>&1)"
    fi
    rm -rf "$root"
}

t_heal_never_installs_through_a_link() {
    local root; root="$(heal_fixture)"
    run_script "$root" deps >/dev/null 2>"$root/err"
    if grep -qE 'npm (ci|install)' "$root/stub.log" && ! grep -q 'INSTALL-THROUGH-LINK' "$root/stub.log"; then
        pass "heal: the repair installs into a fresh tree, never through a symlink"
    else
        fail "heal: the repair never installs through a symlink" "log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_heal_repairs_a_tree_it_swapped_in_before() {
    local root entry; root="$(heal_fixture)"; entry="$(heal_entry "$root")"
    run_script "$root" deps >/dev/null 2>"$root/err"
    # The swapped-in tree breaks too; the second repair replaces the LINK.
    rm "$entry/node_modules/.ok"
    run_script "$root" deps >/dev/null 2>"$root/err"
    if [ -L "$entry/node_modules" ] && [ -f "$entry/node_modules/.ok" ] &&
           [ "$(find "$entry/.trees" -mindepth 1 -maxdepth 1 | wc -l | tr -d ' ')" = 1 ]; then
        pass "heal: a broken tree an earlier repair swapped in is replaced, and the old one removed"
    else
        fail "heal: a previously swapped tree is repaired" "err: $(cat "$root/err") trees: $(ls -a "$entry/.trees" 2>&1)"
    fi
    rm -rf "$root"
}

t_heal_healthy_entry_untouched() {
    local root entry; root="$(heal_fixture)"; entry="$(heal_entry "$root")"
    ed_complete_tree "$entry/node_modules"
    echo mine > "$entry/node_modules/sentinel"
    run_script "$root" deps >/dev/null 2>"$root/err"
    if [ -f "$entry/node_modules/sentinel" ] && [ ! -L "$entry/node_modules" ] &&
           ! grep -qE 'npm (ci|install)' "$root/stub.log" && ! grep -q 'node-store' "$root/err"; then
        pass "heal: a HEALTHY store entry is left exactly as it is"
    else
        fail "heal: a healthy store entry is untouched" "err: $(cat "$root/err") log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_heal_waits_for_a_concurrent_repair_then_skips() {
    local root entry lock fifo line pid rc=0 saw=0
    root="$(heal_fixture)"; entry="$(heal_entry "$root")"; lock="$(heal_lock "$entry")"
    # A live holder: this harness itself.
    mkdir -p "$lock"; echo "$$" > "$lock/pid"
    fifo="$root/err.fifo"; mkfifo "$fifo"
    run_script "$root" deps >/dev/null 2>"$fifo" &
    pid=$!
    exec 3<"$fifo"
    # The waiter's own announcement is the synchronization point: no sleeps.
    while IFS= read -r -t 30 -u 3 line; do
        echo "$line" >> "$root/err"
        case "$line" in *waiting*) saw=1; break ;; esac
    done
    # The holder finishes ITS repair and releases the lock.
    ed_complete_tree "$entry/node_modules"
    rm -rf "$lock"
    cat <&3 >> "$root/err"
    exec 3<&-
    wait "$pid" || rc=$?
    if [ "$saw" -eq 1 ] && [ "$rc" -eq 0 ] && grep -q 'repaired concurrently; skipping' "$root/err" &&
           ! grep -qE 'npm (ci|install)' "$root/stub.log"; then
        pass "heal: a second repairer waits for the holder's lock, re-checks, and skips"
    else
        fail "heal: a concurrent repair waits then skips" "saw=$saw rc=$rc err: $(cat "$root/err")"
    fi
    rm -rf "$root"
}

t_heal_breaks_a_dead_holders_lock() {
    local root entry lock dead
    root="$(heal_fixture)"; entry="$(heal_entry "$root")"; lock="$(heal_lock "$entry")"
    true & dead=$!
    wait "$dead"
    mkdir -p "$lock"; echo "$dead" > "$lock/pid"
    run_script "$root" deps >/dev/null 2>"$root/err"
    if grep -q "breaking .*pid $dead" "$root/err" && [ -f "$entry/node_modules/.ok" ] && [ ! -d "$lock" ]; then
        pass "heal: a lock whose holder is dead is broken, loudly, and the repair proceeds"
    else
        fail "heal: a dead holder's lock is broken" "err: $(cat "$root/err")"
    fi
    rm -rf "$root"
}

t_heal_gives_up_a_wait_that_times_out() {
    local root entry lock rc=0
    root="$(heal_fixture)"; entry="$(heal_entry "$root")"; lock="$(heal_lock "$entry")"
    mkdir -p "$lock"; echo "$$" > "$lock/pid"
    ZETTEL_NODE_STORE_REPAIR_WAIT_SECS=0 run_script "$root" deps >/dev/null 2>"$root/err" || rc=$?
    if [ "$rc" -ne 0 ] && grep -q 'gave up waiting' "$root/err" && ! grep -qE 'npm (ci|install)' "$root/stub.log"; then
        pass "heal: a repair that cannot get the lock in time fails loudly and installs nothing"
    else
        fail "heal: a timed-out wait fails loudly" "rc=$rc err: $(cat "$root/err")"
    fi
    rm -rf "$root"
}

t_heal_failed_repair_fails_the_build_loudly() {
    local root entry rc=0
    root="$(heal_fixture)"; entry="$(heal_entry "$root")"
    echo half > "$entry/node_modules/half-installed"
    NPM_FAIL_IN_TREES=1 run_script "$root" deps >/dev/null 2>"$root/err" || rc=$?
    if [ "$rc" -ne 0 ] && grep -q 'FAILED' "$root/err" && grep -q 'could not be repaired' "$root/err" &&
           [ -f "$entry/node_modules/half-installed" ] && [ -z "$(ls -A "$entry/.trees" 2>/dev/null)" ] &&
           [ ! -d "$(heal_lock "$entry")" ]; then
        pass "heal: a failed repair fails deps loudly, leaves the live tree as it was, and releases the lock"
    else
        fail "heal: a failed repair fails loudly" "rc=$rc err: $(cat "$root/err")"
    fi
    rm -rf "$root"
}

# heal_ensure_deps ROOT — ensure-deps over heal_fixture: the package is the
# webapp, the store is the fixture's, and npm is the store-aware stub.
heal_ensure_deps() {
    local root="$1"
    STUB_LOG="$root/stub.log" ZETTEL_NODE_STORE="$root/store" \
        PATH="$root/stubs:$PATH" bash "$THIS_DIR/ensure-deps.sh" "$root/webapp" 2>"$root/err"
}

t_ensure_deps_repairs_a_broken_entry_keeping_the_link() {
    local root entry; root="$(heal_fixture)"; entry="$(heal_entry "$root")"
    heal_ensure_deps "$root"
    if [ -L "$root/webapp/node_modules" ] && [ -f "$entry/node_modules/.ok" ] &&
           grep -q 'repaired the store entry' "$root/err" && ! grep -q 'INSTALL-THROUGH-LINK' "$root/stub.log"; then
        pass "ensure-deps: a broken store entry is repaired in place and the link is kept"
    else
        fail "ensure-deps: a broken store entry is repaired keeping the link" "err: $(cat "$root/err")"
    fi
    rm -rf "$root"
}

t_ensure_deps_falls_back_loudly_when_the_repair_fails() {
    local root; root="$(heal_fixture)"
    NPM_FAIL_IN_TREES=1 heal_ensure_deps "$root"
    if [ -d "$root/webapp/node_modules" ] && [ ! -L "$root/webapp/node_modules" ] &&
           [ -f "$root/webapp/node_modules/.ok" ] && grep -q 'REPAIRING the store entry .* FAILED' "$root/err" &&
           grep -q 'removing the LINK only' "$root/err"; then
        pass "ensure-deps: a failed repair falls back to a private install, loudly"
    else
        fail "ensure-deps: a failed repair falls back loudly" "err: $(cat "$root/err")"
    fi
    rm -rf "$root"
}

t_ensure_deps_goes_private_for_a_healthy_entry_on_another_lockfile() {
    local root entry; root="$(heal_fixture)"; entry="$(heal_entry "$root")"
    ed_complete_tree "$entry/node_modules"
    echo mine > "$entry/node_modules/sentinel"
    # The entry is whole, yet this package's `npm ls` fails through the link:
    # its lockfile moved on. The marker in the package is how the stub says so.
    touch "$root/webapp/moved-on"
    cat > "$root/stubs/npm" <<'NPM'
#!/usr/bin/env bash
echo "npm $* @ $PWD" >> "$STUB_LOG"
case "${1:-}" in
    ls)
        if [ -f moved-on ]; then [ -f node_modules/.private ]; else [ -f node_modules/.ok ]; fi
        exit $? ;;
    ci)
        if [ -L node_modules ]; then echo "INSTALL-THROUGH-LINK $PWD" >> "$STUB_LOG"; exit 70; fi
        mkdir -p node_modules && touch node_modules/.private node_modules/.package-lock.json ;;
esac
exit 0
NPM
    chmod +x "$root/stubs/npm"
    heal_ensure_deps "$root"
    if [ -f "$entry/node_modules/sentinel" ] && [ ! -L "$root/webapp/node_modules" ] &&
           grep -q 'on a different one' "$root/err"; then
        pass "ensure-deps: a healthy entry on another lockfile is left alone and the package goes private"
    else
        fail "ensure-deps: a healthy entry on another lockfile goes private" "err: $(cat "$root/err")"
    fi
    rm -rf "$root"
}

build_group_core() {
    t_all_fresh
    t_one_stale
    t_missing_artifact
    t_force
    t_deps_linked_from_store
    t_deps_links_every_npm_package
    t_deps_store_shared_across_worktrees
}

build_group_store_gc() {
    t_deps_lockfile_change_rekeys_store
    t_gc_collects_stranded_keeps_referenced
    t_gc_protects_symlink_target
    t_gc_protects_other_worktrees
    t_gc_skips_when_lock_held
    t_gc_releases_lock
    t_gc_dry_run_deletes_nothing
    t_gc_respects_grace_window
    t_gc_runs_after_minting_an_entry
    t_gc_not_run_when_nothing_minted
}

build_group_stamps() {
    t_stamp_written_on_build
    t_stamp_marks_a_dirty_tree
    t_stamp_untouched_by_a_skipped_build
    t_no_git_leaves_no_stamp
    t_stale_source_with_space_in_name
    t_stale_source_with_glob_chars
    t_undeterminable_source_set_rebuilds
}

build_group_components() {
    t_services_fresh_then_shared_dependency_stales_both
    t_services_shared_logging_edit_rebuilds_both
    t_services_missing_shared_source_fails_loudly
    t_daemon_shared_proto_edit_rebuilds
    t_shim_bundle_and_stamp_share_one_revision
    t_build_mjs_stales_the_shim
    t_webapp_build_id_is_the_entry_hash
    t_webapp_build_id_written_by_a_skipped_build
    t_webapp_build_id_missing_entry_fails_loudly
    t_shim_helper_is_in_the_default_target_set lock shim-lock
    t_shim_helper_is_in_the_default_target_set vendor-holder vendor-holder
    t_shim_helper_installs_beside_shim_store lock shim-lock
    t_shim_helper_installs_beside_shim_store vendor-holder vendor-holder
}

build_group_revision_staleness() {
    t_committed_change_in_the_shim_sources_stales_the_shim
    t_committed_change_under_shim_test_keeps_the_shim_fresh
    t_committed_change_in_shared_logging_stales_the_daemon_not_the_webapp
    t_older_mtime_source_change_still_rebuilds
    t_unchanged_tree_skips_even_with_an_older_artifact
    t_dirty_tree_always_rebuilds
    t_change_outside_the_pathspec_leaves_the_system_fresh
    t_build_records_the_source_tree_stamp
    t_committed_lifecycle_config_change_stales_the_daemon
    t_daemon_build_snapshots_the_lifecycle_config
    t_daemon_build_removes_a_stale_snapshot_when_there_is_no_config
    t_in_place_go_builds_pass_buildvcs_false
    t_in_place_go_builds_pass_trimpath
    t_daemon_build_stamps_its_checkout
    t_every_go_build_goes_through_go_build
    t_every_go_build_passes_one_ldflags
    t_the_checkout_stamp_survives_a_space_in_the_path
    t_a_symlinked_checkout_builds_under_its_real_path
}

build_group_healing() {
    t_heal_empty_entry_repaired
    t_heal_partial_entry_repaired
    t_heal_never_installs_through_a_link
    t_heal_repairs_a_tree_it_swapped_in_before
    t_heal_healthy_entry_untouched
    t_heal_waits_for_a_concurrent_repair_then_skips
    t_heal_breaks_a_dead_holders_lock
    t_heal_gives_up_a_wait_that_times_out
    t_heal_failed_repair_fails_the_build_loudly
    t_ensure_deps_repairs_a_broken_entry_keeping_the_link
    t_ensure_deps_falls_back_loudly_when_the_repair_fails
    t_ensure_deps_goes_private_for_a_healthy_entry_on_another_lockfile
}

build_group_dependencies() {
    t_ensure_deps_leaves_a_satisfied_link_alone
    t_ensure_deps_never_empties_the_store_through_a_link
    t_ensure_deps_installs_privately_in_place_of_an_unsatisfied_link
    t_ensure_deps_links_an_absent_tree_into_the_store
    t_ensure_deps_links_a_second_checkout_without_installing
    t_ensure_deps_fails_loudly_when_the_store_install_fails
    t_ensure_deps_kills_an_install_past_its_bound
    t_a_store_install_past_its_bound_fails_and_links_nothing
    t_ensure_deps_fails_when_the_install_fails
    t_ensure_deps_installs_nothing_a_lock_holder_already_installed
    t_ensure_deps_reinstalls_a_tree_an_install_was_cut_short_in
    t_ensure_deps_fails_at_once_when_the_install_lock_cannot_be_made
    t_ensure_deps_releases_the_install_lock
    t_ensure_deps_releases_the_install_lock_when_the_install_fails
    t_ensure_e2e_deps_ensures_every_e2e_package
    t_ensure_e2e_deps_fails_naming_the_package
    t_test_e2e_ensures_deps_before_the_suite
    t_test_e2e_never_runs_the_suite_without_its_deps
    t_e2e_runners_share_ensure_e2e_deps
}

build_group_staging() {
    t_out_stages_the_shim
    t_out_stages_the_webapp
    t_out_stages_the_daemon
    t_out_stages_a_cache_bin_service store shim-store
    t_out_stages_a_cache_bin_service sidecar shim-claude-sidecar
    t_out_stages_a_cache_bin_service lock shim-lock
    t_out_stages_a_cache_bin_service vendor-holder vendor-holder
    t_out_stages_a_cache_bin_service learn learn
    t_out_stages_a_cache_bin_service tests zettel-tests
    t_out_stages_a_cache_bin_service persistent-wifi zettel-wifi
    t_out_stages_a_cache_bin_service watcher zettel-watcher
    t_out_stages_a_cache_bin_service login zettel-login
    t_out_stages_a_cache_bin_service chessboard zettel-chessboard
    t_out_stages_a_cache_bin_service news-digest zettel-newsdigest
    t_out_stages_a_cache_bin_service resources zettel-resources
    t_launcher_stages_without_installing_and_installs_in_place
    t_out_writes_nothing_live
    t_in_place_fresh_fixture_builds_nothing
    t_out_reuses_every_installed_artifact_of_an_unchanged_tree
    t_out_reuse_stamps_the_staged_artifact_like_a_fresh_build
    t_out_reuse_takes_the_webapp_build_id_from_the_copied_dist
    t_out_reuse_snapshots_the_lifecycle_config_beside_the_daemon
    t_out_reuse_declines_a_dirty_tree
    t_out_reuse_declines_a_missing_stamp
    t_out_reuse_declines_a_mismatched_stamp
    t_out_reuse_declines_a_missing_artifact
    t_out_reuse_declines_a_binary_of_another_toolchain
    t_out_reuse_declines_a_daemon_built_for_another_checkout
    t_out_reuse_asks_the_go_command_of_every_go_binary
    t_out_reuse_declines_a_service_linked_with_debug_information
    t_out_reuse_declines_a_binary_with_no_build_id
    t_out_reuse_check_writes_nothing_live_and_links_once
    t_out_reuse_check_failing_build_fails_the_target
    t_out_reuse_copies_the_installed_launcher
    t_in_place_launcher_stamps_the_installed_app
    t_out_logs_a_built_target_with_its_source_tree
    t_out_go_builds_pass_buildvcs_false
    t_out_go_builds_pass_trimpath
    t_out_go_builds_link_without_dwarf
    t_out_refuses_a_relative_dir
    t_out_creates_an_absent_dir
}

# --- the proto target: generation only when proto's sources changed ---------

# generator_stamp_of ID — the generator stamp build-frontend.sh writes when the
# stub make's generator-id target answers ID.
generator_stamp_of() {
    printf '%s\n' "$1" | deploy_stamp_hash
}

# stamp_fresh_proto ROOT — record that the fixture's bindings were generated
# from the proto tree standing there now, by the stub's default generators.
stamp_fresh_proto() {
    write_source_tree "$1/proto/.source-tree" "$(deploy_stamp_source_id proto "$1" "")"
    write_source_tree "$1/proto/.generators" "$(generator_stamp_of generators-1)"
}

# proto_case ROOT — a fixture whose stub log is empty.
proto_case() {
    make_tree "$1"; make_stubs "$1/stubs"; : > "$1/stub.log"
}

# proto_generated ROOT / proto_gated_only ROOT — what the proto target ran.
proto_generated() { grep -q "^make -C .*/proto all$" "$1/stub.log"; }
proto_gated_only() {
    grep -q "^make -C .*/proto codegen-gate$" "$1/stub.log" && ! proto_generated "$1"
}

t_proto_without_a_stamp_generates_and_stamps() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    proto_case "$root"
    local want; want="$(deploy_stamp_source_id proto "$root" "")"
    if run_script "$root" proto >/dev/null && proto_generated "$root" &&
           [ "$(read_source_tree "$root/proto/.source-tree")" = "$want" ]; then
        pass "proto: with no stamp it generates, then stamps the proto tree"
    else
        fail "proto: with no stamp it generates, then stamps the proto tree" \
             "stub.log: $(cat "$root/stub.log"); stamp: $(cat "$root/proto/.source-tree" 2>&1); want $want"
    fi
    rm -rf "$root"
}

t_proto_unchanged_tree_runs_only_the_gate() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    proto_case "$root"; stamp_fresh_proto "$root"
    if run_script "$root" proto >/dev/null && proto_gated_only "$root"; then
        pass "proto: an unchanged proto tree skips generation and still runs the codegen gate"
    else
        fail "proto: an unchanged proto tree skips generation and still runs the codegen gate" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_proto_committed_schema_change_regenerates() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    proto_case "$root"; stamp_fresh_proto "$root"
    commit_change "$root" proto/src/conversation/v1/entry.proto "message M {}" "proto: add M"
    if run_script "$root" proto >/dev/null && proto_generated "$root"; then
        pass "proto: a committed schema change regenerates"
    else
        fail "proto: a committed schema change regenerates" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_proto_dirty_tree_regenerates() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    proto_case "$root"; stamp_fresh_proto "$root"
    printf '// uncommitted\n' >> "$root/proto/gen/go/proto.go"
    if run_script "$root" proto >/dev/null && proto_generated "$root"; then
        pass "proto: an uncommitted edit under proto, bindings included, regenerates"
    else
        fail "proto: an uncommitted edit under proto, bindings included, regenerates" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_proto_change_outside_the_pathspec_runs_only_the_gate() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    proto_case "$root"; stamp_fresh_proto "$root"
    commit_change "$root" daemon/cmd/zettel/main.go "// edit" "daemon: edit"
    if run_script "$root" proto >/dev/null && proto_gated_only "$root"; then
        pass "proto: a commit outside proto skips generation and still runs the codegen gate"
    else
        fail "proto: a commit outside proto skips generation and still runs the codegen gate" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_proto_force_regenerates() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    proto_case "$root"; stamp_fresh_proto "$root"
    if run_script "$root" --force proto >/dev/null && proto_generated "$root"; then
        pass "proto: --force regenerates an unchanged tree"
    else
        fail "proto: --force regenerates an unchanged tree" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# The bindings are never staged, so a staging run consults the stamp too: the
# staging rule (every target built unconditionally) would regenerate on every
# deploy.
t_proto_staging_run_consults_the_stamp() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    proto_case "$root"; stamp_fresh_proto "$root"
    if run_script "$root" --out "$root/staging" proto >/dev/null && proto_gated_only "$root"; then
        pass "proto: a staging run skips generation of an unchanged tree"
    else
        fail "proto: a staging run skips generation of an unchanged tree" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_proto_failed_generation_fails_and_stamps_nothing() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    proto_case "$root"
    if ! FAKE_MAKE_FAIL=all run_script "$root" proto >/dev/null 2>&1 &&
           [ ! -e "$root/proto/.source-tree" ]; then
        pass "proto: a failed generation fails the build and writes no stamp"
    else
        fail "proto: a failed generation fails the build and writes no stamp" \
             "stub.log: $(cat "$root/stub.log"); stamp: $(cat "$root/proto/.source-tree" 2>&1)"
    fi
    rm -rf "$root"
}

t_proto_failed_gate_fails_an_unchanged_tree() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    proto_case "$root"; stamp_fresh_proto "$root"
    if ! FAKE_MAKE_FAIL=codegen-gate run_script "$root" proto >/dev/null 2>&1; then
        pass "proto: a failed codegen gate fails the build of an unchanged tree"
    else
        fail "proto: a failed codegen gate fails the build of an unchanged tree" \
             "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_proto_generation_stamps_the_generators() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    proto_case "$root"
    local want; want="$(generator_stamp_of generators-1)"
    if run_script "$root" proto >/dev/null && proto_generated "$root" &&
           [ "$(read_source_tree "$root/proto/.generators")" = "$want" ]; then
        pass "proto: a generation stamps the identity of the generators it ran"
    else
        fail "proto: a generation stamps the identity of the generators it ran" \
             "stub.log: $(cat "$root/stub.log"); stamp: $(cat "$root/proto/.generators" 2>&1); want $want"
    fi
    rm -rf "$root"
}

t_proto_changed_generator_regenerates() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    proto_case "$root"; stamp_fresh_proto "$root"
    local want; want="$(generator_stamp_of generators-2)"
    if FAKE_GENERATOR_ID=generators-2 run_script "$root" proto >/dev/null && proto_generated "$root" &&
           [ "$(read_source_tree "$root/proto/.generators")" = "$want" ]; then
        pass "proto: a changed generator regenerates an unchanged tree and stamps the new generators"
    else
        fail "proto: a changed generator regenerates an unchanged tree and stamps the new generators" \
             "stub.log: $(cat "$root/stub.log"); stamp: $(cat "$root/proto/.generators" 2>&1); want $want"
    fi
    rm -rf "$root"
}

t_proto_missing_generator_stamp_regenerates() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    proto_case "$root"; stamp_fresh_proto "$root"
    rm -f "$root/proto/.generators"
    if run_script "$root" proto >/dev/null && proto_generated "$root"; then
        pass "proto: bindings with no generator stamp regenerate"
    else
        fail "proto: bindings with no generator stamp regenerate" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

# FAKE_MAKE_FAIL=generator-id fails both askings, the one before generation
# and the one after it, so the stamp is removed rather than kept.
t_proto_unknown_generators_regenerate_and_stamp_nothing() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    proto_case "$root"; stamp_fresh_proto "$root"
    local err
    if err="$(FAKE_MAKE_FAIL=generator-id run_script "$root" proto 2>&1 >/dev/null)" &&
           proto_generated "$root" && [ ! -e "$root/proto/.generators" ] &&
           grep -q "the generators' identity cannot be determined" <<<"$err"; then
        pass "proto: generators whose identity cannot be determined regenerate, say so, and leave no generator stamp"
    else
        fail "proto: generators whose identity cannot be determined regenerate, say so, and leave no generator stamp" \
             "stub.log: $(cat "$root/stub.log"); stderr: $err; stamp: $(cat "$root/proto/.generators" 2>&1)"
    fi
    rm -rf "$root"
}

t_proto_failed_generation_keeps_the_generator_stamp() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    proto_case "$root"; stamp_fresh_proto "$root"
    local want; want="$(generator_stamp_of generators-1)"
    if ! FAKE_GENERATOR_ID=generators-2 FAKE_MAKE_FAIL=all run_script "$root" proto >/dev/null 2>&1 &&
           [ "$(read_source_tree "$root/proto/.generators")" = "$want" ]; then
        pass "proto: a failed generation by changed generators fails and leaves the old generator stamp, so the next build regenerates"
    else
        fail "proto: a failed generation by changed generators fails and leaves the old generator stamp, so the next build regenerates" \
             "stub.log: $(cat "$root/stub.log"); stamp: $(cat "$root/proto/.generators" 2>&1); want $want"
    fi
    rm -rf "$root"
}

build_group_proto() {
    t_proto_without_a_stamp_generates_and_stamps
    t_proto_generation_stamps_the_generators
    t_proto_changed_generator_regenerates
    t_proto_missing_generator_stamp_regenerates
    t_proto_unknown_generators_regenerate_and_stamp_nothing
    t_proto_failed_generation_keeps_the_generator_stamp
    t_proto_unchanged_tree_runs_only_the_gate
    t_proto_committed_schema_change_regenerates
    t_proto_dirty_tree_regenerates
    t_proto_change_outside_the_pathspec_runs_only_the_gate
    t_proto_force_regenerates
    t_proto_staging_run_consults_the_stamp
    t_proto_failed_generation_fails_and_stamps_nothing
    t_proto_failed_gate_fails_an_unchanged_tree
}

# --- the webapp's production typecheck: incremental and seeded -------------

t_webapp_build_runs_under_the_seeded_typecheck() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; : > "$root/stub.log"
    if run_script "$root" --out "$root/staging" webapp >/dev/null &&
           grep -q "^testrun typecheck -name webapp -- npm run build -- --outDir $root/staging/webapp/dist --emptyOutDir (in .*/webapp)$" "$root/stub.log" &&
           grep -q "^npm run build -- --outDir" "$root/stub.log"; then
        pass "webapp: the build runs in the webapp under testrun's seeded typecheck"
    else
        fail "webapp: the build runs in the webapp under testrun's seeded typecheck" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_webapp_build_leaves_no_testrun_binary_behind() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; : > "$root/stub.log"
    mkdir -p "$root/tmp"
    if TMPDIR="$root/tmp" run_script "$root" webapp >/dev/null &&
           [ -z "$(ls -A "$root/tmp")" ]; then
        pass "webapp: the seeded typecheck removes the testrun binary it built"
    else
        fail "webapp: the seeded typecheck removes the testrun binary it built" "left: $(ls -A "$root/tmp")"
    fi
    rm -rf "$root"
}

t_webapp_failed_typecheck_fails_the_build() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; : > "$root/stub.log"
    if ! FAKE_TYPECHECK_FAIL=1 run_script "$root" webapp >/dev/null 2>&1 &&
           [ ! -e "$root/webapp/dist/.source-tree" ]; then
        pass "webapp: a failed seeded typecheck fails the build and stamps nothing"
    else
        fail "webapp: a failed seeded typecheck fails the build and stamps nothing" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

t_webapp_failed_testrun_build_fails_the_build() {
    local root; root="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
    make_tree "$root"; make_stubs "$root/stubs"; : > "$root/stub.log"
    if ! FAKE_GO_FAIL=testrun run_script "$root" webapp >/dev/null 2>&1 &&
           ! grep -q "^npm run build" "$root/stub.log"; then
        pass "webapp: a testrun binary that fails to build fails the build before it runs"
    else
        fail "webapp: a testrun binary that fails to build fails the build before it runs" "stub.log: $(cat "$root/stub.log")"
    fi
    rm -rf "$root"
}

build_group_webapp_typecheck() {
    t_webapp_build_runs_under_the_seeded_typecheck
    t_webapp_build_leaves_no_testrun_binary_behind
    t_webapp_failed_typecheck_fails_the_build
    t_webapp_failed_testrun_build_fails_the_build
}

test_split_run core build_group_core
test_split_run store-gc build_group_store_gc
test_split_run stamps build_group_stamps
test_split_run components build_group_components
test_split_run revision-staleness build_group_revision_staleness
test_split_run healing build_group_healing
test_split_run dependencies build_group_dependencies
test_split_run staging build_group_staging
test_split_run proto build_group_proto
test_split_run webapp-typecheck build_group_webapp_typecheck

harness_finish
