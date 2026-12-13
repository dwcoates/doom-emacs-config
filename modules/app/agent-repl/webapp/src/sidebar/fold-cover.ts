/**
 * fold-cover — what a fold gesture paints on the rows beneath the box it
 * folds, at once, before the push that carries the fold.
 *
 * THE DAEMON DECIDES WHICH ROWS A FOLD DRAWS ANYWAY (`row.ts`, `foldCoverOf`):
 * a collapsed fold covers every row beneath it and the stylesheet hides the
 * covered ones the daemon did not surface. The covering classes arrive with
 * the push, so a click that only toggled the box's fold class hid every row
 * (nothing was surfaced yet) and the spared rows came back when the push
 * landed. Each row therefore carries the daemon's answer to "would a fold
 * covering you draw you?" (`frontend.v1.RosterOpenRowFoldCover.drawn_if_covered`,
 * `DRAWN_IF_COVERED_ATTRIBUTE` in `row.ts`), and the gesture paints the covering classes
 * from it: the spared rows stay drawn through the click, and the push finds
 * them as they are. This module derives no rule of its own: it applies the
 * daemon's per-row answer.
 *
 * WHICH ROWS A FOLD COVERS is its box's nesting, as the proto states it
 * (`frontend.v1.RosterOpenRowFoldCover`): every row beneath the box at every
 * depth, EXCEPT the rows of a nested space, which answer to their own fold,
 * and the rows beneath a row whose own children are folded, which that fold
 * already covers.
 */
import { FOLDED_CLASS } from "./folded-class.js";
import { COVERED_ROW_CLASS, DRAWN_IF_COVERED_ATTRIBUTE, SURFACED_ROW_CLASS } from "./row.js";
import { SUBSECTION_CLASS } from "./subsections.js";

/** Whether ELEMENT is a space's box, which answers to its own fold. */
function isNestedSpace(element: HTMLElement): boolean {
  return element.hasAttribute("data-section") || element.classList.contains(SUBSECTION_CLASS);
}

/** The rows BOX's fold covers, in document order. */
export function rowsCoveredBy(box: HTMLElement): HTMLElement[] {
  const rows: HTMLElement[] = [];
  const visit = (parent: Element): void => {
    for (const child of parent.children) {
      if (!(child instanceof HTMLElement) || isNestedSpace(child)) continue;
      if (child.classList.contains("ws")) {
        rows.push(child);
        if (child.classList.contains(FOLDED_CLASS)) continue;
      }
      visit(child);
    }
  };
  visit(box);
  return rows;
}

/**
 * Paint the covering classes BOX's fold gives the rows beneath it, FOLDED the
 * fold now asked: collapsed covers every row and surfaces the ones the daemon
 * says a fold would draw, expanded uncovers them all.
 */
export function paintFoldCover(box: HTMLElement, folded: boolean): void {
  for (const row of rowsCoveredBy(box)) {
    row.classList.toggle(COVERED_ROW_CLASS, folded);
    row.classList.toggle(SURFACED_ROW_CLASS, folded && row.hasAttribute(DRAWN_IF_COVERED_ATTRIBUTE));
  }
}
