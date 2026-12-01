#!/usr/bin/env bash
# land-direct.sh — land branches straight on a repository's main branch, for a
# workspace holding the repository's queue bypass mode
# (agentrepl.v1.UpdateQueueBypassMode), and for the deploy mediator. The
# workspace's agent has paused the queue before landing
# (metaprompt-queue-bypass.md); this script gates and lands.
#
# Usage: land-direct.sh [--gated-at COMMIT] REPO PART LINE BRANCH
#   --gated-at COMMIT: the caller's own full suite already passed on BRANCH at
#   COMMIT (the daemon's gate of a deploy remediation or escalation), so the
#   gate checks the tip is exactly COMMIT and does not run the suite again.
#   Gate BRANCH (lib-land-gate.sh: checked out and clean in a worktree,
#   rebased onto REPO's main branch, the full suite passing on it), then merge
#   it into REPO's main branch in its main worktree (one --no-ff merge
#   commit), append LINE to the repository's remediation changelog (committed
#   on main), tag main with the next version (PART is minor or patch; LINE is
#   the tag's message), report the landing to the daemon, which records the
#   path it took (lib-land-record.sh), and print the new head and its version.
#   PART is `none` only for a repository whose lifecycle config versions
#   nothing.
#
#   ONE BRANCH A LANDING: the suite passed on BRANCH's own tree, which is
#   what its merge lands only while it is the one branch merged.
#
#   A LANDING CUT AFTER ITS MERGE IS COMPLETED, NEVER MERGED AGAIN: when
#   BRANCH's tip is already merged into the main worktree's head (an ancestor
#   of it off its first-parent chain, which only a --no-ff merge makes, or
#   the head itself), the gate and the merge are skipped (with --gated-at,
#   the tip must still be COMMIT),
#   the changelog line is appended only when it is not there already (and a
#   line appended but never committed is committed), the head is tagged only
#   when no version tag points at it (the standing tag is printed as the
#   version), and the landing is reported again, which the daemon records
#   once. So running the script again finishes what a cut run left undone
#   (2026-11-27: a landing killed by its caller's bound after its merge left
#   no tag and no record).
#   A STALE BRANCH, an older commit on the first-parent chain with no
#   commits of its own, is not merged: the gate refuses it as not rebased.
#
# Exit codes:
#   0  landed
#   1  the branch did not merge cleanly; the merge was aborted and main is left
#      at its prior head (printed)
#   3  PART does not match whether the repository is versioned
#   4  the gate refused the branch (why is printed); nothing was merged
#   2  usage or operational error
#   5  landed, but the daemon did not record the landing
#      (lib-land-record.sh); the command that records it is printed
set -uo pipefail

# shellcheck source=lib-land-gate.sh
source "$(dirname "${BASH_SOURCE[0]}")/lib-land-gate.sh"
# shellcheck source=lib-land-record.sh
source "$(dirname "${BASH_SOURCE[0]}")/lib-land-record.sh"

die() { echo "land-direct: $*" >&2; exit 2; }
# Each step's line carries the seconds since the script began, so a kept log
# measures every step of a landing (the daemon's bound on it is sized from them).
log() { echo "[land-direct] (+${SECONDS}s) $*" >&2; }

gated=""
if [[ "${1:-}" == --gated-at ]]; then
  gated="${2:-}"
  [[ "$gated" =~ ^[0-9a-f]{40}$ ]] || die "--gated-at names the full commit the caller's suite passed on, not '$gated'"
  shift 2
fi
repo="${1:-}"; part="${2:-}"; line="${3:-}"
[[ -n "$repo" && -d "$repo" ]] || die "usage: land-direct.sh REPO PART LINE BRANCH"
git -C "$repo" rev-parse --git-dir >/dev/null 2>&1 || die "$repo is not a git repository"
shift 3 2>/dev/null || die "usage: land-direct.sh REPO PART LINE BRANCH"
(( $# == 1 )) || die "name exactly one branch to land, not $#: the suite passes one branch's tree"
branch="$1"
[[ -n "$line" ]] || die "name the changelog line"

main=$(main_worktree "$repo")
[[ -n "$main" ]] || die "could not find the main worktree of $repo"
versioned=false
grep -q 'version_tag:' "$main/.agent-repl/lifecycle.yaml" 2>/dev/null && versioned=true
case "$part" in
  minor|patch) $versioned || { echo "the lifecycle config of $main versions nothing; land with PART none"; exit 3; } ;;
  none) $versioned && { echo "the lifecycle config of $main versions every landing on main; land with PART minor or patch"; exit 3; } ;;
  *) die "PART is minor, patch or none, not '$part'" ;;
esac

target=$(git -C "$main" rev-parse --abbrev-ref HEAD) || die "could not read the branch of the main worktree $main"
[[ "$target" != HEAD ]] || die "the main worktree $main has no branch checked out"
tip=$(git -C "$main" rev-parse --verify --quiet "refs/heads/$branch") || die "no such branch: $branch"
# A BRANCH ALREADY MERGED is a landing a cut run left undone: it completes.
completing=false
merged=0
git -C "$main" merge-base --is-ancestor "$tip" HEAD || merged=$?
case "$merged" in
  0) completing=true ;;
  1) ;;
  *) die "could not read whether $branch is merged into $target" ;;
esac
# A STALE BRANCH IS NO LANDING: a landing merges --no-ff, so a merged
# branch's tip is never on main's first-parent chain, while a branch that is
# an older commit of main with none of its own is, and the gate refuses it as
# not rebased. A tip that IS main's head merges nothing either way, and
# completes, so a mediator that brought its landed branch to main's tip
# finishes its landing without a second changelog line.
if $completing; then
  head=$(git -C "$main" rev-parse HEAD) || die "could not read the head of $target"
  chain=$(git -C "$main" rev-list --first-parent HEAD) || die "could not read the first-parent history of $target"
  if [[ "$tip" != "$head" ]] && grep -qxF -- "$tip" <<<"$chain"; then
    completing=false
  fi
fi
if $completing; then
  if [[ -n "$gated" && "$tip" != "$gated" ]]; then
    echo "$branch's tip $tip is not the commit $gated its gate passed on; gate it again and land again"
    exit 4
  fi
  log "$branch's tip is already merged into $target; completing its landing"
else
  gate=0
  refusal=$(land_gate "$main" "$branch" "$gated") || gate=$?
  case "$gate" in
    0) ;;
    "$LAND_GATE_REFUSED") echo "$refusal"; exit 4 ;;
    *) die "the gate could not judge $branch" ;;
  esac
  before=$(git -C "$main" rev-parse --short HEAD)
  if ! git -C "$main" merge --no-ff -q -m "merge($target): $branch" "$branch"; then
    git -C "$main" merge --abort 2>/dev/null
    git -C "$main" reset -q --keep "$before" || die "could not restore $target to $before"
    echo "$branch did not merge cleanly into $target; $target is back at $before"
    exit 1
  fi
  log "merged $branch into $target"
fi

# commit_changelog CHANGELOG — commit the changelog line standing in
# CHANGELOG on main.
commit_changelog() {
  git -C "$main" add -- "$1" || die "could not stage $1"
  git -C "$main" commit -q -m "docs: changelog line for the queue-bypass landing of $branch" -- "$1" \
    || die "could not commit the changelog line to $1"
}

# THE CHANGELOG LINE: the repository's remediation changelog, when it keeps
# one. A completed landing appends it only when a cut run did not.
changelogs=$(git -C "$main" ls-files '*REMEDIATION-CHANGELOG.md') || die "could not list the changelogs of $main"
changelog=$(sed -n 1p <<<"$changelogs")
entry="$branch (landed in queue bypass mode): $line"
standing=1
if [[ -n "$changelog" ]] && $completing; then
  standing=0
  grep -qF -- "$entry" "$main/$changelog" || standing=$?
  (( standing <= 1 )) || die "could not read $changelog"
fi
if [[ -z "$changelog" ]]; then
  log "the repository keeps no remediation changelog; the line rides the version tag only"
elif (( standing == 0 )); then
  pending=$(git -C "$main" status --porcelain -- "$changelog") || die "could not read the status of $changelog"
  if [[ -n "$pending" ]]; then
    commit_changelog "$changelog"
    log "committed the changelog line a cut landing appended to $changelog"
  else
    log "the changelog line stands in $changelog"
  fi
else
  printf -- '- %s %s\n' "$(date +%Y-%m-%d)" "$entry" >>"$main/$changelog"
  commit_changelog "$changelog"
  log "appended the changelog line to $changelog"
fi

# THE LANDING'S RECORD (lib-land-record.sh), once main stands at the head
# the landing ends on: the tag below moves no branch.
record=0
unrecorded=$(land_record "$main" "$branch") || record=$?
log "reported the landing to the daemon (exit $record)"

version=""
# version_tags — the version tags on stdin, oldest version first.
version_tags() { grep -E '^[0-9]+\.[0-9]+\.[0-9]+$' | sort -t. -k1,1n -k2,2n -k3,3n; }
if [[ "$part" != none ]]; then
  # A HEAD A CUT RUN TAGGED ALREADY keeps its tag.
  at_head=$(git -C "$main" tag --points-at HEAD) || die "could not read the tags at $target's head"
  version=$(version_tags <<<"$at_head" | tail -1)
  if [[ -n "$version" ]]; then
    log "$target's head is tagged $version already; the landing keeps it"
  else
    reachable=$(git -C "$main" tag --merged HEAD) || die "could not read the tags reachable from $target"
    previous=$(version_tags <<<"$reachable" | tail -1)
    [[ -n "$previous" ]] || die "no version tag is reachable from $target; tag it by hand"
    IFS=. read -r major minor patch <<<"$previous"
    if [[ "$part" == minor ]]; then version="$major.$((minor + 1)).0"; else version="$major.$minor.$((patch + 1))"; fi
    git -C "$main" tag -a "$version" -m "$line" HEAD || die "could not tag $target with $version"
    log "tagged $target $version (from $previous)"
  fi
fi
echo "$(git -C "$main" rev-parse --short HEAD) ${version:-unversioned}"
if (( record != 0 )); then
  echo "land-direct: $unrecorded" >&2
  exit "$LAND_RECORD_UNRECORDED"
fi
