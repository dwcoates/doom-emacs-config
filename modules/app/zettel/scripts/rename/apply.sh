#!/usr/bin/env bash
# apply.sh: carry one worktree's tree through the whole Zettel rename.
#
# Usage: apply.sh WORKTREE
#
# For a branch cut before the rename landed. In its worktree, with everything
# committed, first merge the last commit before the rename (`git merge
# <REV>`), then run this, commit what it changed, and merge the main branch:
# both sides then hold the same rename, so only the branch's own work can
# conflict.
#
# It runs the two passes (rename.mjs `learn`, then `product`), then what the
# new names make stale: gofmt's alignment, the docstrings the longer names push
# past 80 columns, and the generated protobuf bindings.
#
# A tree already renamed is refused: the `learn` pass reads "zettel" as the
# feature's old name, and would rename the product's new one.
set -euo pipefail

THIS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"

[ "$#" -eq 1 ] || { echo "usage: apply.sh WORKTREE" >&2; exit 2; }
[ -d "$1" ] || { echo "apply.sh: $1 is no directory" >&2; exit 2; }
ROOT="$(cd "$1" && pwd -P)"
OLD="$ROOT/modules/app/agent-repl"
MODULE="$ROOT/modules/app/zettel"
[ ! -d "$MODULE/daemon" ] || { echo "apply.sh: $ROOT is already renamed" >&2; exit 2; }
[ -d "$OLD/daemon" ] || { echo "apply.sh: $ROOT holds no modules/app/agent-repl to rename" >&2; exit 2; }
if [ -n "$(git -C "$ROOT" status --porcelain --untracked-files=no)" ]; then
    echo "apply.sh: $ROOT has uncommitted changes; commit them first" >&2
    exit 2
fi

node "$THIS_DIR/rename.mjs" learn --root "$ROOT"
node "$THIS_DIR/rename.mjs" product --root "$ROOT"
git -C "$ROOT" ls-files -z -- '*.go' | (cd "$ROOT" && xargs -0 gofmt -w)
git -C "$ROOT" ls-files -z -- '*.el' |
    (cd "$ROOT" && xargs -0 emacs -batch -Q -l "$THIS_DIR/reflow-docstrings.el" -f zettel-rename-reflow-files)
make -C "$MODULE/proto" all
echo "apply.sh: $ROOT is renamed; review it with git diff, commit it, then merge the main branch"
