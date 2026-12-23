#!/usr/bin/env bash
# rollback.sh: undo move.sh, back to the build and directories it began from.
# What Zettel recorded since is kept in the backup, not merged.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
# shellcheck source=lib.sh
. "$HERE/lib.sh"
unset ZETTEL_HOME ZETTEL_STATE_DIR
NEW="$(zettel_home)"
[ -f "$BACKUP/master" ] || die "$BACKUP holds no move to undo"
BEFORE="$(cat "$BACKUP/master")"
NOW="$(git -C "$CHECKOUT" rev-parse master)"
if [ "$NOW" != "$BEFORE" ] && { [ ! -f "$BACKUP/landed" ] || [ "$NOW" != "$(cat "$BACKUP/landed")" ]; }; then
    die "master holds more than the move landed ($NOW), which a reset would drop; bring it back by hand"
fi
quit_emacs
unload_services
stop_processes "$NEW"
stop_processes "$OLD_CACHE"
STAMP="$(date +%Y%m%dT%H%M%S)"
if [ -e "$NEW" ]; then mv "$NEW" "$BACKUP/after-$STAMP"; fi
if [ "$NOW" != "$BEFORE" ]; then
    git -C "$CHECKOUT" branch "move-undone-$STAMP" master
    git -C "$CHECKOUT" reset -q --keep "$BEFORE"
fi
while IFS= read -r label; do
    if [ -n "$label" ]; then rm -f "$(service_definition_path "$label")"; fi
done <<<"$(installed_labels)"
if [ -n "$(ls "$BACKUP/LaunchAgents")" ]; then cp "$BACKUP/LaunchAgents/"*.plist "$SERVICE_LAUNCH_AGENTS_DIR/"; fi
"$MODULE/bin/build-frontend.sh" --force
"$MODULE/bin/requirements.sh" install --profile run || say "some requirement is unmet; it is named above"
mv "$BACKUP" "$BACKUP-undone-$STAMP"
open -a "$EMACS_APP"
say "ROLLED BACK"
