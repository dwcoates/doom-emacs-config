/**
 * The names a fold gesture paints and the roster draws rows with.
 *
 * A LEAF MODULE, importing nothing, because `fold-cover.ts` reads them and
 * `row.ts` and `subsections.ts` import `fold.ts`, which imports `fold-cover.ts`:
 * a module that imports nothing is never in a cycle.
 */

/**
 * The class of a row a fold covers (frontend.v1.RosterOpenRowFoldCover's
 * `hidden` and `surfaced` arms): the stylesheet hides it unless it, or a row
 * beneath it, is surfaced.
 */
export const COVERED_ROW_CLASS = "covered";

/**
 * The class of a row drawn inside a fold that covers it (the `surfaced` arm):
 * the stylesheet draws it, and a covered row of its family that stands
 * between the fold and it keeps only its `.kids` box.
 */
export const SURFACED_ROW_CLASS = "surfaced";

/**
 * The attribute a row carries, valueless, when a fold covering it would draw
 * it anyway (frontend.v1.RosterOpenRowFoldCover.drawn_if_covered): what a
 * fold gesture paints the rows beneath its box from, at once (`fold-cover.ts`).
 */
export const DRAWN_IF_COVERED_ATTRIBUTE = "data-drawn-if-covered";

/** The class of one subsection-kind space's box: a subsection, the one-shots or the merge queue's space. */
export const SUBSECTION_CLASS = "sb-subsection";
