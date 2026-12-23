#!/usr/bin/env bash
# rollback.sh: undo swap.sh, back to the build and state it began from.
# What Zettel recorded since the swap is kept aside in the backup, not merged.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
# shellcheck source=lib.sh
. "$HERE/lib.sh"
[ -f "$BACKUP/master" ] || die "$BACKUP holds no swap to undo"
emacs_down || quit_emacs
for plist in "$AGENTS"/com.zettel.*.plist "$AGENTS"/app.zettel.*.plist; do
    [ -f "$plist" ] || continue
    launchctl bootout "gui/$UID/$(basename "$plist" .plist)" 2>/dev/null || true
    rm -f "$plist"
done
stop_processes "$(install_pattern zettel)"
stop_processes "$(install_pattern agent-repl)"
if [ -d "$BACKUP/$(basename "$EMACS_APP")" ]; then
    rm -rf "$EMACS_APP"
    cp -c -R "$BACKUP/$(basename "$EMACS_APP")" "$EMACS_APP"
fi
AFTER="$BACKUP/after-$(date +%Y%m%dT%H%M%S)"
mkdir -p "$AFTER"
if [ -n "$(ls "$BACKUP/state" 2>/dev/null)" ]; then
    for f in "$STATE"/*.db "$STATE"/*.db-wal "$STATE"/*.db-shm; do [ -e "$f" ] && mv "$f" "$AFTER/"; done
    cp -c "$BACKUP/state/"* "$STATE/"
fi
for suffix in "" -wal -shm; do
    if [ -e "$HOME/zettel/learn.db$suffix" ]; then mv "$HOME/zettel/learn.db$suffix" "$HOME/zettel/zettel.db$suffix"; fi
done
if [ -f "$BACKUP/repositories" ]; then
    while IFS= read -r repo; do
        [ -n "$repo" ] && [ -e "$repo/.git" ] || continue
        move_refs "$repo" zettel agent-repl
    done < "$BACKUP/repositories"
fi
git -C "$CHECKOUT" branch "swap-undone-$(date +%s)" master
git -C "$CHECKOUT" reset -q --keep "$(cat "$BACKUP/master")"
mkdir -p "$OLD_CACHE/bin"
cp -c -R "$BACKUP/bin/." "$OLD_CACHE/bin/"
"$OLD_MODULE/bin/build-frontend.sh"
"$OLD_MODULE/bin/requirements.sh" install --profile run || say "some requirement is unmet; it is named above"
"$DOOM" env
"$DOOM" sync
mv "$BACKUP" "$BACKUP-undone-$(date +%s)"
open -a "$EMACS_APP"
say "ROLLED BACK"
