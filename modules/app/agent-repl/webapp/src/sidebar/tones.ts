/**
 * tones — the rail's ONE table from a `RosterRow.status` arm to what the row
 * draws for it: a color class, a glyph name, the picture (if any) that
 * glyph is drawn with, the ink the mark takes, and its motion.
 *
 * THIS TABLE IS A THIN WRAPPER, NEVER A SECOND OPINION. The colors live in
 * `proto/vocab/render-colors.json`, which Go, TypeScript and elisp all read,
 * and `src/vocab.ts` is this renderer's one reader of it. The table below
 * exists so the rail has a single enumerated home for its arms — and so
 * `test/sidebar/tones.test.ts` can assert it ROW FOR ROW against the file and
 * against `RosterRowSchema`'s own oneof. That assertion is the whole point: an
 * arm added to the proto without a color, or a color added to the file without
 * a row here, fails loudly in the suite instead of drawing a quiet grey dot.
 *
 * ONE SIZE FOR EVERY MARK (owner ruling, 2026-10-13): the dot and every glyph
 * draw at the dot's visible size, so no mark reads bigger than another. Every
 * glyph -- the merge glyph's three bars, the three gates' exclamation mark,
 * question mark and snowflake, the exchange arrows of an active merge, and a
 * working one-shot's target -- is a
 * picture, images/glyphs/<name>.svg, the SAME file the Emacs tab bar draws
 * before the workspace name (lisp/status.el, "The glyph's image"). Each
 * picture is cropped to fill its file's full height, so drawn at the dot's
 * height it is exactly as tall as the dot.
 */
import {
  toneClass,
  rosterStatusColor,
  mergeGlyph,
  gateGlyph,
  glyphInk,
  oneShotGlyphArm,
  pausedMergeMark,
  protoArmName,
} from "../vocab.js";
import { MalformedView } from "../rpc/malformed.js";
import mergePicture from "../../../images/glyphs/merge.svg?raw";
import exchangePicture from "../../../images/glyphs/exchange.svg?raw";
import exclaimPicture from "../../../images/glyphs/exclaim.svg?raw";
import askPicture from "../../../images/glyphs/ask.svg?raw";
import snowflakePicture from "../../../images/glyphs/snowflake.svg?raw";
import targetPicture from "../../../images/glyphs/target.svg?raw";
import { oneofArms } from "../rpc/oneof.js";
import { RosterRowSchema, type RosterRow } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";

/** One arm of the status oneof, as the generated code spells it. */
export type RosterStatusCase = NonNullable<RosterRow["status"]["case"]>;

/**
 * Every arm of `frontend.v1.RosterRow.status`, in the generated lowerCamel
 * spelling a received row carries, read off the SCHEMA (`rpc/oneof.ts`) in
 * the proto's declaration order. An arm added to the proto reaches the colour
 * table below by itself, and `ROSTER_ARM_CLASS` then fails at import for an
 * arm the shared vocabulary has no colour for.
 */
export const ROSTER_STATUS_CASES = oneofArms(RosterRowSchema, "status") as readonly RosterStatusCase[];

/**
 * The arm the shared vocabulary's `roster_status` key NAME spells
 * ("merge_queued" is `mergeQueued`), as a wire field naming an arm by its
 * vocabulary key carries it (`frontend.v1.FeedChildMarkArm.name`). A name no
 * arm of the schema spells is a MalformedView at PATH: a build that has never
 * heard of a status cannot honestly draw one.
 */
export function rosterStatusCaseOf(name: string, path: string): RosterStatusCase {
  const arm = ROSTER_STATUS_CASES.find((c) => protoArmName(c) === name);
  if (arm === undefined) {
    throw new MalformedView(path, `'${name}' names no arm of RosterRow.status`);
  }
  return arm;
}

/**
 * The color class each arm paints, resolved through the shared vocabulary.
 *
 * Derived rather than transcribed: transcribing the five colors here would
 * create the second table the vocabulary file exists to prevent. What the
 * rail owns is the LIST of arms above; what a listed arm is worth in color is
 * the file's, every time.
 */
export const ROSTER_ARM_CLASS: Readonly<Record<RosterStatusCase, string>> = Object.freeze(
  Object.fromEntries(
    ROSTER_STATUS_CASES.map((arm) => [arm, toneClass(rosterStatusColor(arm))]),
  ) as Record<RosterStatusCase, string>,
);

/**
 * The picture each shared glyph NAME is drawn with: the SVG markup of
 * images/glyphs/<name>.svg, which the Emacs tab bar draws too.
 *
 * The names are the vocabulary file's (`merge_glyphs`, `gate_glyphs`); the file
 * ships names rather than pictures, and this surface and the tab bar map each
 * name to the one shared file. A name mapped to "" is drawn by the stylesheet
 * alone: the dot's disc. `merge` and the dot are drawn in `currentColor`, so
 * the tone or the ink colors them; the other pictures carry their own colors.
 */
export const GLYPH_IMAGES: Readonly<Record<string, string>> = Object.freeze({
  // EVERY MERGE ARM BUT AN ACTIVE ONE (owner ruling, 2026-10-13): three bars.
  // Its ink says which arm.
  merge: mergePicture,
  // AN ACTIVE MERGE (owner request, 2026-11-27): the exchange arrows the feed's
  // merge heads draw, and `merging` breathes the row's name.
  exchange: exchangePicture,
  // A GATE ON YOU (owner requests, 2026-10-11 and 2026-10-13): the picture
  // replaces the dot.
  exclaim: exclaimPicture,
  ask: askPicture,
  // A COLD GATE (owner ruling, 2026-10-13): the session has gone cold.
  snowflake: snowflakePicture,
  // A ONE-SHOT AT WORK (owner ruling, 2026-10-13): the picture replaces the dot
  // while the one-shot works.
  target: targetPicture,
  dot: "",
  none: "",
});

/**
 * How a row moves: the rail's one animation, or none. The mark itself never
 * moves (owner request, 2026-10-14): row.ts puts the breath on the row's NAME.
 */
export type MarkMotion = "breathes" | "still";

/** What a row draws for its status. */
export interface RosterArmMark {
  /** The `.tone-<color>` class from the shared vocabulary: the WORKSPACE's color. */
  toneClass: string;
  /** The `data-glyph` name: a merge, gate or one-shot glyph, or `dot` / `none`. */
  glyph: string;
  /** The SVG picture drawn inside the mark; "" leaves the stylesheet's shape. */
  image: string;
  /** The mark's own ink where it differs from the tone (`glyph_inks`), or undefined. */
  ink: string | undefined;
  /** The mark's motion. */
  motion: MarkMotion;
}

/**
 * The mark for ARM.
 *
 * ARM IS DRAWN AS IT ARRIVES. The daemon has already applied the vendor-wait
 * hold (render-colors.json#vendor_wait_grace): a wait on the vendor still
 * inside it arrives as `thinking`, and the row and every status mark are
 * republished with `submitting` or `awaitingResponse` when it ends, so this
 * renderer maps no arm onto another.
 *
 * An arm with no row in `ROSTER_ARM_CLASS` is a MalformedView rather than a
 * default: a build that has never heard of a status cannot honestly draw one,
 * and the vocabulary check in the suite is what keeps that unreachable.
 */
export function rosterArmMark(arm: string): RosterArmMark {
  const tone = ROSTER_ARM_CLASS[arm as RosterStatusCase];
  if (tone === undefined) {
    throw new MalformedView(
      "RosterRow.status",
      `arm '${arm}' has no drawn mark in the rail's table`,
    );
  }
  const glyph = glyphName(arm as RosterStatusCase);
  return {
    toneClass: tone,
    glyph,
    image: GLYPH_IMAGES[glyph] ?? "",
    ink: glyphInk(arm),
    motion: armMotion(arm as RosterStatusCase),
  };
}

/**
 * The row's markers that change its status MARK, each read off its own
 * `frontend.v1.RosterRow` field by presence: `one_shot`
 * (`RosterRowOneShot`), `merge_turn` (`RosterRowMergeTurn`) and
 * `merge_paused` (`RosterRowMergePaused`).
 */
export interface RowMarkers {
  oneShot: boolean;
  mergeTurn: boolean;
  mergePaused: boolean;
  /**
   * The row is a member of a merge queue's space (frontend.v1.RosterRow.queue,
   * `queue-space.ts`), standing as this says: its merge is the queue's
   * business, drawn by its one word, so its mark is never the merge glyph,
   * which stays on the queue's header (owner ruling A9). Absent for any
   * other row.
   */
  queueMember?: QueueMemberMark;
}

/**
 * What a queue member's standing makes of its mark: a WAITING member is
 * grey, dot and name, whatever its session does; an ACTIVE member draws the
 * status its session stands on beneath its merge
 * (frontend.v1.RosterRowQueueSessionStatus), or, from a daemon that names
 * none, its ordinary mark; an EVICTED member draws its ordinary mark.
 */
export type QueueMemberMark =
  | { case: "waiting" }
  | { case: "active"; session: RosterStatusCase | undefined }
  | { case: "evicted" };

/** A waiting queue member's mark: the grey dot, still. */
export const QUEUE_WAITING_MARK: RosterArmMark = Object.freeze({
  toneClass: toneClass("none"),
  glyph: "dot",
  image: "",
  ink: undefined,
  motion: "still",
});

/**
 * The arm a row's name is inked from (`name-tint.ts`): an active queue
 * member's session arm when the daemon names one, so its name follows the
 * dot, and the row's own ARM otherwise.
 */
export function nameArmOf(arm: RosterStatusCase, markers: RowMarkers): RosterStatusCase {
  const q = markers.queueMember;
  return q?.case === "active" && q.session !== undefined ? q.session : arm;
}

/** A row carrying no marker. */
export const NO_MARKERS: RowMarkers = Object.freeze({ oneShot: false, mergeTurn: false, mergePaused: false });

/** The status arms that draw the row's OWN merge: a merge running or waiting. */
const OWN_MERGE_ARMS: ReadonlySet<string> = new Set(["merging", "mergeQueued"]);

/**
 * The mark for a row standing on ARM with MARKERS.
 *
 * A MERGE IN FLIGHT RUNNING A TURN (`merge_turn`, owner request 2026-11-15)
 * draws the merge glyph the `merging` arm draws, in the `merging` arm's ink
 * and the `merging` arm's tone (purple, owner request 2026-12-01), in place
 * of whatever mark the turn's arm draws, the one-shot glyph included. The
 * row keeps the turn's motion, so its name breathes with the turn, and
 * `name-tint.ts` inks that name in the turn's red.
 *
 * A one-shot draws its glyph in place of the arm's own mark ONLY while it
 * works (`render-colors.json#one_shot_glyph_arms`, owner ruling 2026-10-13):
 * submitting, awaiting the vendor's answer, thinking or clearing, never
 * compacting, a gate, a merge or any
 * other arm. The row's name breathes, as the work it stands for does, and
 * the row keeps the arm's tone.
 *
 * A PAUSED QUEUE (`merge_paused`, owner ruling 2026-10-14) inks every merge
 * indicator the row draws, in `render-colors.json#paused_merge_mark`'s ink,
 * and takes the merge's breath off the row's name. The merge glyph of a
 * `merging` or `merge_queued` arm takes the section's motion. The tone
 * stands, so the name keeps its color. The marker on a row drawing no merge
 * of its own breaks the contract and is refused.
 */
export function rosterRowMark(arm: string, markers: RowMarkers): RosterArmMark {
  const mark = rosterArmMark(arm);
  const ownMerge = OWN_MERGE_ARMS.has(arm) || markers.mergeTurn;
  if (markers.mergePaused && !ownMerge) {
    throw new MalformedView(
      "RosterRow.merge_paused",
      `the marker stands on arm '${arm}' with no merge_turn marker, so the row draws no merge for it to pause`,
    );
  }
  const paused = pausedMergeMark();
  // A WAITING MEMBER IS GREY, and an active one draws its session's status
  // beneath the merge: the queue's ring and the member's word say the merge.
  if (markers.queueMember?.case === "waiting") return QUEUE_WAITING_MARK;
  if (markers.queueMember?.case === "active" && markers.queueMember.session !== undefined) {
    return rosterArmMark(markers.queueMember.session);
  }
  // A QUEUE MEMBER DRAWS ITS ORDINARY MARK: a turn it runs draws the turn's
  // own mark, and its merge alone the merge's tone on the dot.
  if (markers.queueMember !== undefined) {
    const dot = OWN_MERGE_ARMS.has(arm) ? { ...mark, glyph: "dot", image: "" } : mark;
    return markers.mergePaused && ownMerge ? { ...dot, ink: paused.ink, motion: paused.motion as MarkMotion } : dot;
  }
  if (markers.mergeTurn) {
    const glyph = glyphName("merging");
    const drawn = { ...mark, toneClass: rosterArmMark("merging").toneClass, glyph, image: GLYPH_IMAGES[glyph], ink: rosterStatusColor("merging") };
    return markers.mergePaused ? { ...drawn, ink: paused.ink } : drawn;
  }
  if (markers.oneShot && oneShotGlyphArm(arm)) return oneShotMark(mark.toneClass);
  if (markers.mergePaused && ownMerge) {
    return { ...mark, ink: paused.ink, motion: paused.motion as MarkMotion };
  }
  return mark;
}

/** The glyph a one-shot draws: a working one-shot's mark, and the one-shots space's icon. */
export const ONE_SHOT_GLYPH = "target";

/**
 * THE ONE-SHOT MARK in TONE_CLASS: the one-shot glyph (`ONE_SHOT_GLYPH`) a
 * working one-shot's row draws in place of its dot (`rosterRowMark`), and the
 * one-shots space's header draws before its name (owner ruling B22,
 * `status-mark.ts` `drawOneShotIcon`), so the two are one picture.
 */
export function oneShotMark(toneClass: string): RosterArmMark {
  return { toneClass, glyph: ONE_SHOT_GLYPH, image: GLYPH_IMAGES[ONE_SHOT_GLYPH], ink: undefined, motion: "breathes" };
}

/**
 * Whether ARM is a merge's own arm (`merging`, `merge_queued`,
 * `merge_failed`, `merged`): the arms the merge glyphs draw, and the arms no
 * session stands on beneath its merge.
 */
export function isMergeArm(arm: RosterStatusCase): boolean {
  return arm.startsWith("merg");
}

/**
 * The glyph NAME an arm reports itself with.
 *
 * The merge and gate families ask the shared vocabulary (so the rail and the
 * tab bar name the same mark); `none` draws nothing, and every other arm,
 * `inactive` and `init` included, is simply the dot.
 */
export function glyphName(arm: RosterStatusCase): string {
  if (arm === "none") return "none";
  if (isMergeArm(arm)) return mergeGlyph(arm);
  return gateGlyph(arm) ?? "dot";
}

/**
 * How the arm's row MOVES. The rail has ONE animation, the breath on the
 * row's name (owner request, 2026-10-14: never on the mark), and it
 * makes ONE claim everywhere (owner ruling, 2026-10-13): something is in
 * progress. A turn in flight, its context cuts, detached work, a session
 * booting and a merge running breathe (and a row with an async merge, through
 * `rosterRowMark`). A gate (permission, question, cold
 * gate) and an interrupt landing wait on the user, so nothing is in progress
 * and they hold still, as everything else does.
 */
export function armMotion(arm: RosterStatusCase): MarkMotion {
  switch (arm) {
    // A SILENT VENDOR (`vendorSilent`) still breathes (owner ruling,
    // 2026-11-08): the turn is still trying, though its dot is inked blue.
    // A request awaiting the vendor's answer (`awaitingResponse`) is a turn
    // underway too, drawn blue.
    case "submitting":
    case "awaitingResponse":
    case "thinking":
    case "vendorSilent":
    case "clearing":
    case "compacting":
    case "idleAsync":
    case "init":
    case "merging":
      return "breathes";
    default:
      return "still";
  }
}
