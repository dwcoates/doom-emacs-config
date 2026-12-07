/**
 * space-count — THE SPACE'S COUNT: how many members a subsection's, the
 * one-shots' or the merge queue's space holds, drawn after the header's name
 * as the very "(N)" a folded workspace row draws (`drawFoldCount` in
 * `fold-hides.ts`), so format, class, styling and show rule are shared
 * ("Release notes (2)", "One-shots (2)", "Merge queue (6)"). A repository's
 * header draws none.
 *
 * THE DAEMON COUNTS (frontend.v1.RosterOpenRowSpaceSubsection.count,
 * RosterOpenRowSpaceOneShots.count, RosterOpenRowSpaceMergeQueue.count,
 * RosterBacklogSubsectionHeader.count), so every header draws its number
 * through this one drawer and nothing here counts.
 */
import { drawFoldCount } from "./fold-hides.js";

/** A space header's "(N)" of MEMBERS. */
export function drawSpaceCount(members: number): HTMLElement {
  return drawFoldCount(members);
}
