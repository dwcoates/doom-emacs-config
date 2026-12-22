/**
 * fold-hides — THE FOLD INDICATOR (owner ruling, 2026-12-01): a folded
 * workspace row strikes its name ONLY while its fold actually hides a
 * workspace, and draws "(N)" beside its name then too, N being how many it
 * hides at every depth. A row whose fold hides nothing (every workspace under
 * it is drawn anyway) draws neither.
 *
 * A SPACE'S HEADER IS STRUCK WHENEVER ITS BOX IS FOLDED, hiding nothing
 * included (owner request, 2026-12-19): the stylesheet reads the folded class
 * alone there, not this indicator. A space's header draws no "(N)" of this
 * indicator: a subsection's, the one-shots' and the merge queue's draw their
 * own count of hidden workspaces instead (`space-count.ts`), in the same "(N)"
 * (`hidden-count.ts`), and a repository's none.
 *
 * THE DAEMON COUNTS (frontend.v1.RosterFoldHides), so this module only draws
 * its number: a workspace row paints it through `paintFoldHides` (the box
 * wears `data-fold-hides`, under which the stylesheet strikes a folded row's
 * name, and the name carries the "(N)"), a space's header through
 * `paintFoldHidesMark` (the attribute alone). The fold itself is still the
 * box's folded class (`folded-class.ts`).
 */
import type { RosterFoldHides } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { MalformedView } from "../rpc/malformed.js";
import { drawHiddenCount, hiddenCountText } from "./hidden-count.js";

/** The attribute a box wears while its fold hides a workspace; the stylesheet strikes a folded workspace row's name under it. */
export const FOLD_HIDES_ATTRIBUTE = "data-fold-hides";

/** The class of the "(N)" a box's header draws while its fold hides a workspace. */
export const FOLD_HIDES_CLASS = "sb-fold-hides";

/**
 * A folded workspace row's "(N)": how many its fold hides. The stylesheet
 * shows it while its row is folded and hides a workspace. A space header's
 * count is no such indicator, though it draws the same "(N)" (`hidden-count.ts`).
 */
export function drawFoldCount(n: number): HTMLElement {
  return drawHiddenCount(n, FOLD_HIDES_CLASS);
}

/**
 * How many workspaces the fold indicator U at PATH says the fold hides, or
 * undefined for none. An indicator hiding no workspace is malformed: the
 * daemon sends none instead.
 */
export function drawRosterFoldHides(u: RosterFoldHides | undefined, path: string): number | undefined {
  if (u === undefined) return undefined;
  if (u.workspaces === 0) throw new MalformedView(`${path}.workspaces`, "a fold indicator hides no workspace");
  return u.workspaces;
}

/**
 * Paint a space header's fold indicator U, at PATH, on BOX: its
 * `data-fold-hides` alone, never a "(N)". Answers whether the drawing
 * changed; an unchanged indicator is left untouched.
 */
export function paintFoldHidesMark(box: HTMLElement, u: RosterFoldHides | undefined, path: string): boolean {
  const hides = drawRosterFoldHides(u, path) !== undefined;
  if (box.hasAttribute(FOLD_HIDES_ATTRIBUTE) === hides) return false;
  box.toggleAttribute(FOLD_HIDES_ATTRIBUTE, hides);
  return true;
}

/**
 * Paint a workspace row's fold indicator U, at PATH, on BOX: its `data-fold-hides`, and the
 * "(N)" right after NAME, the box's name in its header. Answers whether the
 * drawing changed; an unchanged indicator is left untouched.
 */
export function paintFoldHides(box: HTMLElement, name: HTMLElement, u: RosterFoldHides | undefined, path: string): boolean {
  const hides = drawRosterFoldHides(u, path);
  const text = hides === undefined ? null : hiddenCountText(hides);
  const next = name.nextElementSibling;
  const drawn = next !== null && next.classList.contains(FOLD_HIDES_CLASS) ? next : null;
  if ((drawn?.textContent ?? null) === text) return false;
  box.toggleAttribute(FOLD_HIDES_ATTRIBUTE, text !== null);
  drawn?.remove();
  if (text !== null) {
    name.after(drawFoldCount(hides as number));
  }
  return true;
}
