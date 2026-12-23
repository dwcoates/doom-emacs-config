#!/usr/bin/env bash
# Hermetic tests for bin/lib-home.sh, asserted against proto/vocab/home.json,
# the contract every runtime's resolver shares, and the scan that keeps every
# default path in those resolvers.

# shellcheck disable=SC2329
# SC2329: the tests are found and run by name (declare -F), so shellcheck sees
# no caller for them or their helpers.

# Tests run only at background priority: re-exec once through bin/background.sh.
[[ -n ${ZETTEL_BACKGROUND_PRIORITY:-} ]] || exec "$(dirname "${BASH_SOURCE[0]}")/background.sh" bash "${BASH_SOURCE[0]}" "$@"

set -euo pipefail

THIS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
MODULE_DIR="$(cd "$THIS_DIR/.." && pwd -P)"
CONTRACT="$MODULE_DIR/proto/vocab/home.json"

# shellcheck source=lib-home.sh
. "$THIS_DIR/lib-home.sh"
# shellcheck source=lib-harness-report.sh
. "$THIS_DIR/lib-harness-report.sh"

# as_case CASE FUNCTION: FUNCTION's answer in the world the contract's CASE
# (its JSON) names.
as_case() {
    (
        ZETTEL_SERVICE_PLATFORM="$(jq -r .platform <<<"$1")"
        HOME="$(jq -r .user_home <<<"$1")"
        ZETTEL_HOME="$(jq -r .env <<<"$1")"
        unset ZETTEL_STATE_DIR
        "${@:2}"
    )
}

test_every_case_of_the_contract_resolves_or_is_refused() {
    local item name got rc want
    while IFS= read -r item; do
        name="$(jq -r .name <<<"$item")"
        rc=0
        got="$(as_case "$item" zettel_home 2>/dev/null)" || rc=$?
        if [ "$(jq -r '.refused // false' <<<"$item")" = true ]; then
            if [ "$rc" -ne 0 ] && [ -z "$got" ]; then pass "home: $name"; else fail "home: $name" "exit $rc: $got"; fi
            continue
        fi
        want="$(jq -r .home <<<"$item")"
        if [ "$rc" -eq 0 ] && [ "$got" = "$want" ]; then pass "home: $name"; else fail "home: $name" "exit $rc: $got" "want $want"; fi
        got="$(as_case "$item" zettel_label_suffix)"
        want="$(jq -r .label_suffix <<<"$item")"
        [ "$(as_case "$item" zettel_app /Applications/E.app)" = "$(jq -r .app <<<"$item")" ] || got="app $(as_case "$item" zettel_app /Applications/E.app)"
        [ "$(as_case "$item" zettel_metrics_port)" = "$(jq -r .metrics_port <<<"$item")" ] || got="port $(as_case "$item" zettel_metrics_port)"
        if [ "$got" = "$want" ]; then pass "label suffix: $name"; else fail "label suffix: $name" "$got" "want $want"; fi
        got="$(as_case "$item" zettel_state_dir)"
        want="$(jq -r .home <<<"$item")/$(jq -r .state_dir "$CONTRACT")"
        if [ "$got" = "$want" ]; then pass "state: $name"; else fail "state: $name" "$got" "want $want"; fi
    done < <(jq -c '.cases[]' "$CONTRACT")
}

test_the_state_directory_follows_its_own_variable() {
    local got
    got="$(ZETTEL_HOME=/h ZETTEL_STATE_DIR=/s zettel_state_dir)"
    if [ "$got" = /s ]; then pass "ZETTEL_STATE_DIR names the state directory"; else fail "state override" "$got"; fi
}

test_a_relative_state_directory_is_refused() {
    local got rc=0
    got="$(ZETTEL_HOME=/h ZETTEL_STATE_DIR=s zettel_state_dir 2>&1)" || rc=$?
    if [ "$rc" -ne 0 ] && grep -q "not an absolute path" <<<"$got"; then
        pass "a relative ZETTEL_STATE_DIR is refused"
    else
        fail "relative state" "exit $rc: $got"
    fi
}

# Only the resolvers and the contract spell a default path. The rename tooling
# the investigations and the changelog describe the old layout. Generated output is not
# read: node_modules, dist, and every dot-directory, which in this module is
# only ever a tool's cache or build output (.build, .vite-cache,
# .typecheck-cache). Vite's cache names modules by their absolute path in the
# node store, which failed this scan on a merge gate (2026-12-23).
test_no_other_file_joins_a_default_path_of_its_own() {
    local hits
    hits="$(grep -rnE '\.claude-emacs|\.cache/zettel|"\.cache", "zettel"|XDG_CACHE_HOME[^_]*zettel|Application Support/Zettel|\.local/share/zettel' "$MODULE_DIR" \
        --include='*.go' --include='*.ts' --include='*.mjs' --include='*.el' --include='*.sh' --include='*.swift' --include='*.json' \
        --include='*.yml' --include='*.md' --include='*.org' \
        --exclude-dir=node_modules --exclude-dir=dist --exclude-dir='.[!.]*' --exclude-dir=rename --exclude-dir=investigations --exclude=REMEDIATION-CHANGELOG.md \
        | grep -vE '/(proto/vocab/home\.json|agent-shim/logging/(go/zettelhome/[a-z_]+\.go|ts/home\.ts)|bin/(test-)?lib-home\.sh|lisp/home\.el|launcher/Sources/ZettelLauncher/Home\.swift):' || true)"
    if [ -z "$hits" ]; then
        pass "every default path is resolved by the runtime's one resolver"
    else
        fail "files that spell a default path:" "$hits"
    fi
}

for t in $(declare -F | awk '{print $3}' | grep '^test_'); do
  "$t"
done

harness_finish
