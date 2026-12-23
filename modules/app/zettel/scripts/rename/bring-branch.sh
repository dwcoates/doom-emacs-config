#!/usr/bin/env bash
# bring-branch.sh: bring a branch cut before the Zettel rename onto master.
#
# Usage: bring-branch.sh WORKTREE
#
# The branch is committed, and has merged the last commit before the rename
# (LAST_OLD). Its tree is renamed (apply.sh) and committed, and master is then
# merged with THE RENAMED LAST_OLD as the merge base (BASE_REF). An ordinary
# merge compares both sides with the tree before the rename, so every line the
# rename touched and master has touched since conflicts, whoever wrote it: 44
# files on the first branch tried, against none with this base (2026-12-23).
#
# THE RESULT IS ONE COMMIT ON MASTER holding the merged tree. The merge queue
# rebases a branch onto master, which drops a merge commit and replays every
# commit made under the old names onto a master that has the new ones
# (2026-12-23: 57 files conflicted there). The branch as it was stays at
# refs/zettel/before-rename/BRANCH.
#
# A clean merge is committed. One with conflicts, which are then the branch's
# own, is left in the worktree with its markers, the commit's message prepared:
# fix them, `git add` them, and `git commit`.
#
# BASE_REF is made once per repository: apply.sh on a worktree at LAST_OLD,
# committed.
set -euo pipefail

THIS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
APPLY="${ZETTEL_RENAME_APPLY:-$THIS_DIR/apply.sh}"
readonly LAST_OLD=5185a23580
readonly BASE_REF=refs/zettel/rename-base
readonly TARGET=master
readonly OLD_MODULE=modules/app/agent-repl

refuse() { printf 'bring-branch.sh: %s\n' "$*" >&2; exit 2; }

[ "$#" -eq 1 ] || { echo "usage: bring-branch.sh WORKTREE" >&2; exit 2; }
[ -d "$1" ] || refuse "$1 is no directory"
cd "$1"
git rev-parse -q --verify "$BASE_REF^{commit}" >/dev/null || refuse "$BASE_REF does not exist; make it as this script's header says"
git merge-base --is-ancestor "$LAST_OLD" HEAD \
    || refuse "the branch does not contain $LAST_OLD, the last commit before the rename; git merge it first"

branch="$(git symbolic-ref --short HEAD)" || refuse "$1 is on no branch"
before="refs/zettel/before-rename/$branch"
git update-ref "$before" HEAD
message="$(git rev-parse --git-path SQUASH_MSG)"
subjects="$(git log --no-merges --reverse --format='- %s' "$TARGET..HEAD")"

"$APPLY" "$PWD"
# The renamed files took their .gitignore rules with them, so the build output
# still under the old path is ignored no longer: only the tracked files' own
# changes are staged there, never a new file (2026-12-23: 12,010 build files
# were committed on the first branch brought through).
git add -u -- :/
git add -A -- :/ ":(top,exclude)$OLD_MODULE"
git commit -q -m "rename: this branch's tree, renamed (scripts/rename/apply.sh)"

rc=0
merged="$(git merge-tree --write-tree --name-only --no-messages --merge-base="$BASE_REF" HEAD "$TARGET")" || rc=$?
# 0 is a clean merge and 1 one with conflicts; anything else merged nothing.
[ "$rc" -le 1 ] || { echo "bring-branch.sh: git merge-tree failed (exit $rc)" >&2; exit "$rc"; }
tree="$(sed -n 1p <<<"$merged")"
git read-tree -u --reset "$tree"
git update-ref "refs/heads/$branch" "$TARGET"
printf '%s, brought through the Zettel rename\n\n%s\n' "$branch" "$subjects" >"$message"
if [ "$rc" -eq 1 ]; then
    echo "bring-branch.sh: these files hold conflicts; fix them, git add them, and git commit:" >&2
    sed 1d <<<"$merged" | sort -u >&2
    exit 1
fi
git commit -q -F "$message"
echo "bring-branch.sh: $branch is renamed and is one commit on $TARGET; run its tests ($before is the branch as it was)"
