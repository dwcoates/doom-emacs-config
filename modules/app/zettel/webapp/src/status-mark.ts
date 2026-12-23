/**
 * status-mark — THE ONE DRAWING OF A WORKSPACE'S STATUS MARK: the dot, or the
 * glyph that replaces it, in the workspace's tone and the mark's own ink.
 *
 * Three surfaces draw a workspace's mark, and all call `drawStatusMark`: the
 * sidebar's row (`sidebar/row.ts`), a child workspace's bubble head in its
 * parent's feed (`feed/child.ts`) and a child's or subscription's row in the
 * expanded footer (`footer/expanded.ts`). What the mark IS for an arm and its
 * markers is `sidebar/tones.ts`'s `rosterRowMark`, read only here, so the
 * surfaces cannot draw one workspace two ways (test/status-mark.test.ts pins
 * each caller to this function). The two wire-fed surfaces read the mark's
 * facts through `markFacts`, and the footer inks its name with
 * `statusNameTone`.
 *
 * The color and the ink are the shared vocabulary's, through `tones.ts`. The
 * mark itself NEVER MOVES (owner request, 2026-10-14): the breath that says
 * something is in progress is the sidebar row's NAME's.
 */
import { createLogger } from "./log.js";
import { nameTint } from "./sidebar/name-tint.js";
import {
  oneShotMark,
  rosterRowMark,
  rosterStatusCaseOf,
  type RosterArmMark,
  type RosterStatusCase,
  type RowMarkers,
} from "./sidebar/tones.js";
import { requireMessage } from "./rpc/strict.js";
import type { FeedChildMark } from "../../proto/gen/ts/frontend/v1/feed_pb";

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
  return drawMark(mark);
}

/** THE ONE ELEMENT a mark is drawn as: its box, its glyph's picture, its tone and its ink. */
function drawMark(mark: RosterArmMark): HTMLElement {
  const dot = document.createElement("span");
  dot.className = STATUS_MARK_CLASS;
  if (mark.toneClass !== "") dot.classList.add(mark.toneClass);
  dot.setAttribute("data-glyph", mark.glyph);
  // The picture is bundled markup from images/glyphs/, never data off the wire.
  if (mark.image !== "") dot.innerHTML = mark.image;
  if (mark.glyph !== "dot") dot.classList.add("st-glyph");
  if (mark.ink !== undefined) dot.classList.add(`ink-${mark.ink}`);
  return dot;
}

/**
 * THE ONE-SHOTS SPACE'S ICON (owner ruling B22): the one-shot mark a working
 * one-shot's row draws (`tones.ts` `oneShotMark`), drawn as that row's mark is
 * but in no workspace's tone, so it wears its header's ink.
 */
export function drawOneShotIcon(): HTMLElement {
  return drawMark(oneShotMark(""));
}

/** The arm and markers a workspace's status mark is drawn from. */
export interface MarkFacts {
  arm: RosterStatusCase;
  markers: RowMarkers;
}

/**
 * The facts of a `frontend.v1.FeedChildMark`, the wire shape every surface
 * but the sidebar's own row receives a workspace's status mark in; PATH names
 * the mark's wire field.
 */
export function markFacts(u: FeedChildMark, path: string): MarkFacts {
  return {
    arm: rosterStatusCaseOf(requireMessage(u.arm, `${path}.arm`).name, `${path}.arm.name`),
    markers: {
      oneShot: u.oneShot !== undefined,
      mergeTurn: u.mergeTurn !== undefined,
      mergePaused: u.mergePaused !== undefined,
    },
  };
}

/**
 * The `.tone-<color>` class a workspace's NAME wears beside its mark, or
 * undefined for the resting ink: the sidebar's own name-ink rules
 * (`sidebar/name-tint.ts`) for a row not yet viewed and with no unread turn
 * end, which is all a surface outside the roster knows of a workspace.
 */
export function statusNameTone(facts: MarkFacts): string | undefined {
  const tint = nameTint({
    shown: "",
    arm: facts.arm,
    tone: rosterRowMark(facts.arm, facts.markers).toneClass,
    mergeTurn: facts.markers.mergeTurn,
    viewed: false,
    unreadTurnEnd: undefined,
  });
  switch (tint.kind) {
    case "toned":
      return tint.tone;
    case "steady":
      return rosterRowMark(facts.arm, facts.markers).toneClass;
    default:
      return undefined;
  }
}
