#!/usr/bin/env bash
# move.sh: move this machine's Zettel from its three old directories into its
# one home (bin/lib-home.sh), and land the branch that reads it there, once.
# The two go together: the landed code looks only in the new home.
#
#   move.sh BRANCH GATED_COMMIT PART "CHANGELOG LINE"
#
# Run it outside Zettel (a terminal): it stops every service, session and
# Emacs. It first builds and runs the branch as a second install beside the
# running one (verify.sh), so a build that does not come up stops nothing.
# Running turns are drained, never cut off. Everything is CLONED, and
# the old directories are left as they stand, so rollback.sh returns to them.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
# shellcheck source=lib.sh
. "$HERE/lib.sh"
[ "$#" -eq 4 ] || die "usage: move.sh BRANCH GATED_COMMIT minor|patch \"CHANGELOG LINE\""
BRANCH="$1" GATED="$2" PART="$3" LINE="$4"
SCHEDULED=
trap 'stopped "$?"' EXIT
stopped() {
    [ "$1" -ne 0 ] || return 0
    if [ -e "$BACKUP" ]; then
        say "STOPPED with status $1. Roll back with $HERE/rollback.sh"
    else
        [ -z "$SCHEDULED" ] || ask "$ZETTEL" call UpdateShutdownSchedule '{"cancel":{}}' || say "the drain could not be cancelled"
        say "STOPPED with status $1. Nothing was moved."
    fi
}
ZETTEL="$MODULE/daemon/bin/zettel"

# ---- 0. nothing is touched until all of this holds ----
# What a session of the running install exports is not this machine's setting.
unset ZETTEL_HOME ZETTEL_STATE_DIR ZETTEL_OWNED ZETTEL_WORKSPACE_DIR ZETTEL_SESSION_ID
NEW="$(zettel_home)"
[ ! -e "$NEW" ] || die "$NEW exists; is the move already done?"
[ ! -e "$BACKUP" ] || die "$BACKUP exists; a move already ran"
[ "$(git -C "$CHECKOUT" branch --show-current)" = master ] || die "$CHECKOUT is not on master"
[ "$(git -C "$CHECKOUT" rev-parse "$BRANCH")" = "$GATED" ] || die "$BRANCH is not at $GATED, which the full suite passed on"
git -C "$CHECKOUT" merge-base --is-ancestor master "$BRANCH" || die "$BRANCH does not contain master"
[ -z "$(git -C "$CHECKOUT" diff --cached --name-only)" ] || die "$CHECKOUT has staged changes"
queue="$(ask "$ZETTEL" merge-queue status -repository "$CHECKOUT")" || die "the merge queue's status could not be read"
[ "$(jq '[.success.queues[].size | .[]?] | add // 0' <<<"$queue")" -eq 0 ] || die "the merge queue holds merges; let them land first"
no_unsaved_files
# The services are installed with the settings Doom's recorded environment
# holds, which this shell may not.
while IFS='=' read -r name value; do
    [ -n "$name" ] && [ -z "${!name+set}" ] || continue
    export "$name=$value"
    say "kept $name from the recorded environment"
done < <(jq -rRn '[inputs | capture("^ *\"(?<s>ZETTEL_[A-Z_]+=.*)\"\\)?$")? | "\"\(.s)\"" | fromjson][]' "$HOME/.config/emacs/.local/env")

# ---- 1. prove the new build beside the running one ----
[ "$(git -C "$HERE_MODULE" rev-parse HEAD)" = "$GATED" ] || die "$HERE_MODULE is not at $GATED"
"$HERE/verify.sh" || die "the new build did not come up in a home of its own; the running install was not touched"

# ---- 2. drain, then stop ----
daemon_gone() { [ -z "$(daemon_processes "$MODULE")" ]; }
# The sidebar states of work under way (daemon/internal/resolve/ladder). What
# else the drain waits for is the daemon's to say, by exiting.
BUSY="submitting thinking vendor_silent awaiting_response clearing compacting api_retrying merging init finishing"
at_rest() {
    local found
    found="$(ask "$ZETTEL" workspace find 2>/dev/null)" || { daemon_gone; return; }
    [ "$(jq --arg busy "$BUSY" '[.success[].workspaces[]? | select(.standing.open and (.roster.status.arm as $arm | $busy | split(" ") | index($arm)))] | length' <<<"$found")" -eq 0 ]
}
ask "$ZETTEL" call UpdateShutdownSchedule "{\"schedule\":{\"atMs\":\"$(date +%s)000\",\"reason\":{\"maintenance\":{}}}}"
SCHEDULED=1
say "draining: running turns finish, and new prompts are held"
wait_until 2700 "no workspace is mid-turn" at_rest || die "turns were still running after 45 minutes; the drain is cancelled"
quit_emacs
wait_until 300 "the daemon exited" daemon_gone || die "the daemon did not finish its drain within 300s; open Emacs again"
SCHEDULED=
mkdir -p "$BACKUP/LaunchAgents"
git -C "$CHECKOUT" rev-parse master > "$BACKUP/master"
while IFS= read -r label; do cp "$(service_definition_path "$label")" "$BACKUP/LaunchAgents/"; done <<<"$(installed_labels)"
unload_services
stop_processes "$OLD_CACHE"

# ---- 3. clone everything into the one home ----
cp -c -R "$OLD_LIBRARY" "$BACKUP/library"
# A run directory holds locks and build stamps, and an armed profile names a
# process: none outlives the processes just ended.
clone_entries "$OLD_CACHE" "$NEW" run sock '*.lock'
rm -rf "$NEW/profiles/armed"
clone_entries "$OLD_STATE" "$NEW/state" sock vendor '*.lock' '*.addr' daemon.serving 'wsm.db.*' 'claude-[r]epld*' 'Agent[R]epl*' 'doom-*.log' .DS_Store
# The library stays where the user's own threads name it.
ln -s "$OLD_LIBRARY" "$NEW/library"
rewrite_paths "$NEW/state/wsm.db" "$OLD_CACHE" "$OLD_STATE" "$NEW"
say "cloned into $NEW"

# ---- 4. land the branch ----
land() { "$HERE_MODULE/bin/land-direct.sh" --gated-at "$GATED" "$CHECKOUT" "$PART" "$LINE" "$BRANCH"; }
status=0
land || status=$?
# 5 is landed without the daemon's record, which step 6 makes.
[ "$status" -eq 0 ] || [ "$status" -eq 5 ] || die "the branch did not land (land-direct.sh exited $status)"
git -C "$CHECKOUT" rev-parse master > "$BACKUP/landed"

# ---- 5. install from the new home ----
"$MODULE/bin/build-frontend.sh" --force
"$MODULE/bin/requirements.sh" install --profile run || say "some requirement is unmet; it is named above"

# ---- 6. start it ----
open -a "$EMACS_APP"
serving() { ask "$ZETTEL" workspace list >/dev/null 2>&1; }
wait_until 240 "Zettel's daemon serves" serving || die "the daemon did not serve within 240s"
land || say "the daemon did not record the landing; the command that does is above"
ask "$ZETTEL" workspace prompt "$BRANCH" "The move into Zettel's one home finished. Read its output, verify the running system, and continue the extraction." \
    || say "the workspace could not be prompted; prompt it by hand"
say "DONE"
