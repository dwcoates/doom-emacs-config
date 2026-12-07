/**
 * space-count — THE SPACE'S COUNT (stage 10's comparison with the mocks): how
 * many members a subsection's, the one-shots' or the merge queue's space
 * holds, drawn bare after the header's name, folded or not ("Release notes
 * 2", "One-shots 2", "Merge queue 6"). A repository's header draws none.
 *
 * THE DAEMON COUNTS (frontend.v1.RosterOpenRowSpaceSubsection.count,
 * RosterOpenRowSpaceOneShots.count, RosterOpenRowSpaceMergeQueue.count,
 * RosterBacklogSubsectionHeader.count), so every header draws its number
 * through this one drawer and nothing here counts.
 */

/** The class of a space header's bare count. */
export const SPACE_COUNT_CLASS = "sb-space-count";

/** A space header's bare count of MEMBERS. */
export function drawSpaceCount(members: number): HTMLElement {
  const count = document.createElement("span");
  count.className = SPACE_COUNT_CLASS;
  count.textContent = String(members);
  return count;
}
