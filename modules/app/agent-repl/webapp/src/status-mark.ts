/**
 * status-mark — THE ONE DRAWING OF A WORKSPACE'S STATUS MARK: the dot, or the
 * glyph that replaces it, in the workspace's tone and the mark's own ink.
 *
 * Two surfaces draw a workspace's mark, and both call `drawStatusMark`: the
 * sidebar's row (`sidebar/row.ts`) and a child workspace's bubble head in its
 * parent's feed (`feed/child.ts`). What the mark IS for an arm and its markers
 * is `sidebar/tones.ts`'s `rosterRowMark`, read only here, so the two surfaces
 * cannot draw one workspace two ways (test/status-mark.test.ts pins both
 * callers to this function).
 *
 * The color and the ink are the shared vocabulary's, through `tones.ts`. The
 * mark itself NEVER MOVES (owner request, 2026-10-14): the breath that says
 * something is in progress is the sidebar row's NAME's.
 */
import { createLogger } from "./log.js";
import { rosterRowMark, type RosterStatusCase, type RowMarkers } from "./sidebar/tones.js";

const log = createLogger("webapp.status-mark");

/** The class every status mark wears. */
export const STATUS_MARK_CLASS = "st";

/** Draw the status mark of a workspace standing on ARM with MARKERS; PATH names the wire field it came from. */
export function drawStatusMark(arm: RosterStatusCase, path: string, markers: RowMarkers): HTMLElement {
  const mark = rosterRowMark(arm, markers);
  log.debug("drawing a status mark", {
    operation: "status-mark.draw",
    context: {
      path,
      arm,
      one_shot: markers.oneShot,
      merge_turn: markers.mergeTurn,
      merge_paused: markers.mergePaused,
      glyph: mark.glyph,
      tone: mark.toneClass,
      ink: mark.ink ?? "",
    },
  });
  const dot = document.createElement("span");
  dot.className = `${STATUS_MARK_CLASS} ${mark.toneClass}`;
  dot.setAttribute("data-glyph", mark.glyph);
  // The picture is bundled markup from images/glyphs/, never data off the wire.
  if (mark.image !== "") dot.innerHTML = mark.image;
  if (mark.glyph !== "dot") dot.classList.add("st-glyph");
  if (mark.ink !== undefined) dot.classList.add(`ink-${mark.ink}`);
  return dot;
}
