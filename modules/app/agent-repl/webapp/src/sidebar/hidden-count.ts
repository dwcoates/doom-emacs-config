/**
 * hidden-count — THE ONE ANNOTATION that says how many member workspaces a
 * sidebar container holds or hides: "(N)", in parentheses, in the size and ink
 * of the subsections' names. A folded workspace row (`fold-hides.ts`) and a
 * space's header (`space-count.ts`: a subsection's, the one-shots' or the merge
 * queue's) both draw it here, each under its own class only so the stylesheet
 * can give them their own show rule: the row's shows while folded, the
 * space's folded or not.
 */

/** The "(N)" text of N members. */
export const hiddenCountText = (n: number): string => `(${n})`;

/** The "(N)" annotation of N members, wearing CLASS_NAME. */
export function drawHiddenCount(n: number, className: string): HTMLElement {
  const count = document.createElement("span");
  count.className = className;
  count.textContent = hiddenCountText(n);
  return count;
}
