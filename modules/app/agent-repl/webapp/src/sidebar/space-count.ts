/**
 * space-count — THE SPACE'S COUNT: how many workspaces under a subsection's,
 * the one-shots' or the merge queue's space the sidebar does not draw, at
 * every depth, drawn as "(N)" after the header's name, folded or not
 * ("Release notes (2)", "One-shots (2)", "Merge queue (6)"). A space whose
 * every workspace is drawn draws no "(N)". A repository's header draws none.
 * A Backlog subsection group's header draws its rows' count through it too.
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

import { drawHiddenCount } from "./hidden-count.js";

/** The class of a space header's count. */
export const SPACE_COUNT_CLASS = "sb-space-count";

/** A space header's "(N)" count of N workspaces (`hidden-count.ts`), or null for none: a space that hides nothing draws no "(N)". */
export function drawSpaceCount(n: number): HTMLElement | null {
  return n === 0 ? null : drawHiddenCount(n, SPACE_COUNT_CLASS);
}
