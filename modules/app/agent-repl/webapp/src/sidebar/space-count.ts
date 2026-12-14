/**
 * space-count — THE SPACE'S COUNT: how many members a subsection's, the
 * one-shots' or the merge queue's space holds, drawn bare after the header's
 * name, folded or not ("Release notes 2", "One-shots 2", "Merge queue 6"). A
 * repository's header draws none.
 *
 * IT IS NO FOLD INDICATOR. A folded workspace row's "(N)" (`fold-hides.ts`)
 * says how many its fold hides and shows only while folded; the space's count
 * is its own element in its own class, so the fold's show rule never reaches
 * it. The box's `data-fold-hides` stays only as what the strike-through reads.
 *
 * THE DAEMON COUNTS (frontend.v1.RosterOpenRowSpaceSubsection.count,
 * RosterOpenRowSpaceOneShots.count, RosterOpenRowSpaceMergeQueue.count,
 * RosterBacklogSubsectionHeader.count), so every header draws its number
 * through this one drawer and nothing here counts.
 */

/** The class of a space header's member count. */
export const SPACE_COUNT_CLASS = "sb-space-count";

/** A space header's bare count of MEMBERS. */
export function drawSpaceCount(members: number): HTMLElement {
  const count = document.createElement("span");
  count.className = SPACE_COUNT_CLASS;
  count.textContent = String(members);
  return count;
}
