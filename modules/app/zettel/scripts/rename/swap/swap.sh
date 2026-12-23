#!/usr/bin/env bash
# swap.sh: move this machine from the installed app under its old name to
# Zettel, once. Run it outside the app (a terminal), because it stops
# every service, session and Emacs.
#
#   swap.sh BRANCH VERSION "CHANGELOG LINE"
#
# State is COPIED into ~/.cache/zettel, and the state both builds share
# (~/.claude-emacs, ~/zettel) is cloned to ~/.cache/zettel-swap-backup first,
# so rollback.sh returns to the old build with everything it had.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
# shellcheck source=lib.sh
. "$HERE/lib.sh"
[ "$#" -eq 3 ] || die "usage: swap.sh BRANCH VERSION \"CHANGELOG LINE\""
BRANCH="$1" VERSION="$2" LINE="$3"
trap 'stopped "$?"' EXIT
stopped() { [ "$1" -eq 0 ] || say "STOPPED with status $1. Roll back with $HERE/rollback.sh"; }

# ---- 0. nothing is touched until all of this holds ----
[ -d "$OLD_MODULE/daemon" ] || die "$OLD_MODULE is not there; is the swap already done?"
[ ! -e "$BACKUP" ] || die "$BACKUP exists; a swap already ran"
[ "$(git -C "$CHECKOUT" branch --show-current)" = master ] || die "$CHECKOUT is not on master"
git -C "$CHECKOUT" merge-base --is-ancestor master "$BRANCH" || die "$BRANCH does not contain master"
git -C "$CHECKOUT" rev-parse -q --verify "refs/tags/$VERSION" >/dev/null && die "tag $VERSION exists"
[ "$(git -C "$CHECKOUT" diff --cached --name-only | wc -l)" -eq 0 ] || die "$CHECKOUT has staged changes"
# `doom env` records this shell's environment for Emacs, so a setting only the
# last record holds is carried into this shell, or it would be lost.
SETTINGS='AGENT_REPL_(PERSISTENT_WIFI_[A-Z_]+|SLACK_TEAMS|GITHUB_OWNERS|WORKSPACE_PREFIX|CHESSCOM|SLACK)'
DOOM_ENV="$HOME/.config/emacs/.local/env"
while IFS='=' read -r name value; do
    [ -n "$name" ] && [ -z "${!name+set}" ] || continue
    export "$name=$value"
    say "kept $name from the last recorded environment"
done < <(jq -rRn --arg re "^ *\"(?<s>$SETTINGS=.*)\"$" 'inputs | capture($re)? | "\"\(.s)\"" | fromjson' "$DOOM_ENV")
BEFORE="$(git -C "$CHECKOUT" rev-parse master)"
REPOS="$(sqlite3 -readonly "$STATE/wsm.db" "select distinct dir from repositories" 2>/dev/null || true)"

# The settings the shell exports, under their new names.
while IFS='=' read -r name value; do
    [[ $name =~ ^$SETTINGS$ ]] && export "ZETTEL_${name#AGENT_REPL_}=$value"
done < <(env | grep '^AGENT_REPL_' || true)
for name in $(env | sed -n 's/^\(AGENT_REPL_[A-Z_]*\)=.*/\1/p'); do unset "$name"; done
# The certificate this machine's apps are already signed with stays the one they
# are signed with, so macOS keeps the permissions it gave them.
export ZETTEL_SIGNING_IDENTITY="${ZETTEL_SIGNING_IDENTITY:-agent-repl local signing}"
grep -qF "\"$ZETTEL_SIGNING_IDENTITY\"" <<<"$(security find-identity -p codesigning)" || die "the login keychain holds no \"$ZETTEL_SIGNING_IDENTITY\""
PATH="$(printf '%s' "$PATH" | tr ':' '\n' | grep -v 'modules/app/agent-repl' | paste -sd: -)"
export PATH

# ---- 1. stop the old app ----
quit_emacs
"$OLD_MODULE/daemon/bin/agent-repld" call UpdateShutdownSchedule '{"now":{}}' || say "the daemon did not take the stand-down; it is ended below"
wait_until 45 "the daemon stood down" no_processes 'agent-repl/daemon/bin/agent-repld' || true
mkdir -p "$BACKUP"
echo "$BEFORE" > "$BACKUP/master"
cp -c -R "$OLD_CACHE/bin" "$BACKUP/bin"
cp -c -R "$EMACS_APP" "$BACKUP/"
mkdir "$BACKUP/LaunchAgents"
cp "$AGENTS"/com.agentrepl.*.plist "$AGENTS"/app.zettel.*.plist "$BACKUP/LaunchAgents/"
"$OLD_MODULE/bin/requirements.sh" uninstall 2>&1 | sed 's/^/    /'
for plist in "$AGENTS"/com.agentrepl.*.plist "$AGENTS"/app.zettel.*.plist; do
    [ -f "$plist" ] || continue
    label="$(basename "$plist" .plist)"
    launchctl bootout "gui/$UID/$label" 2>/dev/null || true
    rm -f "$plist"
    say "unloaded $label"
done
# The persistent-wifi service's guard outlives it to thaw what it froze and
# restore the energy mode. It is given the time to finish.
wait_until 30 "the thaw guard finished" no_processes 'agent-repl-wifi thaw-guard' || say "the thaw guard did not finish; the new service settles its records"
stop_processes "$(install_pattern agent-repl)"

# ---- 2. copy the state ----
say "cloning the shared state to $BACKUP"
mkdir "$BACKUP/state" "$BACKUP/zettel-home"
for f in "$STATE"/*.db "$STATE"/*.db-wal "$STATE"/*.db-shm; do [ -e "$f" ] && cp -c "$f" "$BACKUP/state/"; done
cp -c -R "$HOME/zettel/." "$BACKUP/zettel-home/"
mkdir -p "$NEW_CACHE"
for part in store metrics ssm src dictionaries tree-sitter profiles tests test-passes test-impact log; do
    [ -e "$OLD_CACHE/$part" ] || continue
    # A source tree already there holds the renamed Emacs, built ahead of this.
    if [ "$part" = src ] && [ -e "$NEW_CACHE/src" ]; then continue; fi
    # What the renamed tree's own test runs left there is no state.
    if [ -e "$NEW_CACHE/$part" ]; then mv "$NEW_CACHE/$part" "$BACKUP/pre-swap-$part"; fi
    cp -c -R "$OLD_CACHE/$part" "$NEW_CACHE/$part"
    say "copied $part"
done
cp -c "$OLD_CACHE"/test-history*.json "$NEW_CACHE/"

# ---- 3. the names stored state carries ----
sqlite3 -bail "$STATE/wsm.db" <<'SQL'
BEGIN;
ALTER TABLE agent_repl_session RENAME TO zettel_session;
UPDATE deploy_ignored_records SET operation = replace(operation, 'agent-repl.elisp-', 'zettel.elisp-');
UPDATE workspaces SET parent_branch = replace(parent_branch, 'refs/agent-repl/', 'refs/zettel/');
COMMIT;
SQL
for suffix in "" -wal -shm; do
    if [ -e "$HOME/zettel/zettel.db$suffix" ]; then mv "$HOME/zettel/zettel.db$suffix" "$HOME/zettel/learn.db$suffix"; fi
done
printf '%s\n' "$REPOS" > "$BACKUP/repositories"
while IFS= read -r repo; do
    [ -n "$repo" ] && [ -e "$repo/.git" ] || continue
    move_refs "$repo" agent-repl zettel
done <<<"$REPOS"

# ---- 4. land the branch ----
git -C "$CHECKOUT" merge --no-ff -q -m "merge(master): $BRANCH" "$BRANCH"
printf -- '- %s %s (landed by the swap, outside the merge queue): %s\n' "$(date +%F)" "$BRANCH" "$LINE" \
    >> "$NEW_MODULE/docs/REMEDIATION-CHANGELOG.md"
git -C "$CHECKOUT" commit -q -m "docs: changelog line for the landing of $BRANCH" -- modules/app/zettel/docs/REMEDIATION-CHANGELOG.md
git -C "$CHECKOUT" tag "$VERSION"
say "master is $(git -C "$CHECKOUT" rev-parse --short master), $VERSION"

# ---- 5. install Zettel ----
for link in "$HOME"/.claude*/skills/agent-repl-* "$HOME/.local/bin/agent-repld"; do
    if [ -L "$link" ] && [ ! -e "$link" ]; then rm "$link"; say "removed the dead link $link"; fi
done
"$NEW_MODULE/bin/build-frontend.sh" --force
"$NEW_MODULE/bin/requirements.sh" install --profile run || say "some requirement is unmet; it is named above"
"$DOOM" env
"$DOOM" sync

# ---- 6. start it ----
open -a "$EMACS_APP"
serving() { "$NEW_MODULE/daemon/bin/zettel" workspace list >/dev/null 2>&1; }
wait_until 240 "Zettel's daemon serves" serving || die "the daemon did not serve within 240s"
"$NEW_MODULE/daemon/bin/zettel" workspace prompt "$BRANCH" "The swap to Zettel $VERSION finished. Read its output, verify the running system, and continue the extraction." \
    || say "the workspace could not be prompted; prompt it by hand"
say "DONE"
