// @vitest-environment jsdom
import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { describe, expect, it } from "vitest";
import renderColors from "../../../proto/vocab/render-colors.json";
import { RosterRowSchema } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { toneClass, rosterStatusColor, protoArmName } from "../../src/vocab.js";
import { MalformedView } from "../../src/rpc/malformed.js";
import { oneofArms } from "../../src/rpc/oneof.js";
import {
  GLYPH_IMAGES,
  isMergeArm,
  ONE_SHOT_GLYPH,
  oneShotMark,
  ROSTER_ARM_CLASS,
  ROSTER_STATUS_CASES,
  armMotion,
  glyphName,
  rosterArmMark,
  rosterRowMark,
  rosterStatusCaseOf,
  NO_MARKERS,
  type RosterStatusCase,
  type RowMarkers,
} from "../../src/sidebar/tones.js";
import { readGlyphPicture } from "../glyph-pictures";

const ROSTER_STATUS = renderColors.roster_status as Record<string, string>;
const MERGE_GLYPHS = renderColors.merge_glyphs as Record<string, string>;
const GATE_GLYPHS = renderColors.gate_glyphs as Record<string, string>;
const GLYPH_INKS = renderColors.glyph_inks as Record<string, string>;
/** A one-shot row carrying no other marker. */
const ONE_SHOT: RowMarkers = { oneShot: true, mergeTurn: false, mergePaused: false };
/** The arms a one-shot's glyph replaces the mark on, in the generated spelling. */
const ONE_SHOT_ARMS: string[] = ROSTER_STATUS_CASES.filter((arm) =>
  renderColors.one_shot_glyph_arms.includes(protoArmName(arm)),
);

describe("the rail's arm table against the schema", () => {
  it("reads its arms off the schema through the one oneof reader", () => {
    expect(ROSTER_STATUS_CASES).toEqual(oneofArms(RosterRowSchema, "status"));
  });
});

describe("rosterStatusCaseOf", () => {
  it.each([...ROSTER_STATUS_CASES])("reads %s back from its vocabulary key", (arm) => {
    expect(rosterStatusCaseOf(protoArmName(arm), "P")).toBe(arm);
  });

  it("refuses a name no arm spells, at the path it came from", () => {
    expect(() => rosterStatusCaseOf("chartreuse", "FeedChild.head.mark.arm.name")).toThrow(/FeedChild\.head\.mark\.arm\.name/);
  });

  it("refuses the generated spelling, which is no vocabulary key", () => {
    expect(() => rosterStatusCaseOf("mergeQueued", "P")).toThrow(MalformedView);
  });
});

describe("the rail's arm table against the shared vocabulary", () => {
  it.each([...ROSTER_STATUS_CASES])("paints %s the color the file assigns", (arm) => {
    expect(ROSTER_ARM_CLASS[arm]).toBe(toneClass(rosterStatusColor(arm)));
  });

  it.each(Object.keys(ROSTER_STATUS))("has a row for the file's %s key", (key) => {
    const arms = ROSTER_STATUS_CASES.map((arm) => protoArmName(arm));
    expect(arms).toContain(key);
  });
});

describe("the status mark", () => {
  it.each(Object.entries({ ...MERGE_GLYPHS, ...GATE_GLYPHS }))("gives the %s arm its shared glyph name %s", (key, name) => {
    const arm = ROSTER_STATUS_CASES.find((c) => protoArmName(c) === key) as RosterStatusCase;
    expect(glyphName(arm)).toBe(name);
  });

  it.each([...ROSTER_STATUS_CASES])("draws a glyph picture for %s", (arm) => {
    const mark = rosterArmMark(arm);
    expect(mark.image).toBe(GLYPH_IMAGES[mark.glyph]);
  });

  // ONE PICTURE PER NAME FOR BOTH SURFACES: every glyph the rail draws as a
  // picture is the file the Emacs tab bar draws, byte for byte.
  it.each(Object.entries(GLYPH_IMAGES).filter(([, image]) => image !== ""))(
    "draws the %s glyph from the shared images/glyphs file",
    (name, image) => {
      expect(image).toBe(readGlyphPicture(name));
    },
  );

  it("draws the merge picture in currentColor, so the tone or the ink colors it", () => {
    expect(GLYPH_IMAGES.merge).toContain('fill="currentColor"');
  });

  it("draws the exchange picture in currentColor, so the tone or the ink colors it", () => {
    expect(GLYPH_IMAGES.exchange).toContain('fill="currentColor"');
  });

  it.each([...Object.values(MERGE_GLYPHS), ...Object.values(GATE_GLYPHS), "target"])(
    "has a picture for the shared glyph name %s",
    (name) => {
      expect(GLYPH_IMAGES[name]).toMatch(/^<svg /);
    },
  );

  it.each(Object.entries(GLYPH_INKS))("inks the %s arm's mark %s, apart from its tone", (key, ink) => {
    const arm = ROSTER_STATUS_CASES.find((c) => protoArmName(c) === key) as RosterStatusCase;
    expect(rosterArmMark(arm).ink).toBe(ink);
  });

  it("draws the lifecycle arms as the plain still dot", () => {
    expect(rosterArmMark("ready")).toEqual({ toneClass: "tone-green", glyph: "dot", image: "", ink: undefined, motion: "still" });
  });

  // A GATE IS READY FOR YOU (owner ruling, 2026-10-08): the green of a
  // finished turn, with the gate's emoji in place of the dot (owner requests,
  // 2026-10-11 and 2026-10-13).
  it("draws a permission gate as a still green exclamation emoji", () => {
    expect(rosterArmMark("permission")).toEqual({ toneClass: "tone-green", glyph: "exclaim", image: GLYPH_IMAGES.exclaim, ink: undefined, motion: "still" });
  });

  it("draws a question gate as a still green question emoji", () => {
    expect(rosterArmMark("question")).toEqual({ toneClass: "tone-green", glyph: "ask", image: GLYPH_IMAGES.ask, ink: undefined, motion: "still" });
  });

  it("draws a cold gate as a still green snowflake", () => {
    expect(rosterArmMark("coldGate")).toEqual({ toneClass: "tone-green", glyph: "snowflake", image: GLYPH_IMAGES.snowflake, ink: undefined, motion: "still" });
  });

  it("draws an interrupt landing as the still green dot, since it is no gate", () => {
    expect(rosterArmMark("waiting")).toEqual({ toneClass: "tone-green", glyph: "dot", image: "", ink: undefined, motion: "still" });
  });

  it("draws a compaction as a red workspace with an orange dot", () => {
    expect(rosterArmMark("compacting")).toEqual({ toneClass: "tone-red", glyph: "dot", image: "", ink: "orange", motion: "breathes" });
  });

  // A SILENT VENDOR (owner rulings, 2026-11-08 and 2026-11-30): every wait on
  // the vendor is blue and progress is still attempted, so the row breathes.
  it("draws a silent vendor as a breathing blue workspace", () => {
    expect(rosterArmMark("vendorSilent")).toEqual({ toneClass: "tone-blue", glyph: "dot", image: "", ink: undefined, motion: "breathes" });
  });

  // THE VENDOR-WAIT HOLD IS THE DAEMON'S (owner ruling, 2026-12-01): a wait
  // inside it arrives as `thinking`, so the wait arms are always drawn blue.
  it.each(["submitting", "awaitingResponse"] as const)("draws %s as a breathing blue workspace", (arm) => {
    expect(rosterArmMark(arm)).toEqual({ toneClass: "tone-blue", glyph: "dot", image: "", ink: undefined, motion: "breathes" });
  });

  it("draws a request awaiting the vendor's answer as a breathing blue workspace", () => {
    expect(rosterArmMark("awaitingResponse")).toEqual({ toneClass: "tone-blue", glyph: "dot", image: "", ink: undefined, motion: "breathes" });
  });

  it("keeps a silent vendor's blue dot on a one-shot, rather than the target", () => {
    expect(rosterRowMark("vendorSilent", ONE_SHOT)).toEqual(rosterArmMark("vendorSilent"));
  });

  it("draws a failed turn end as a turquoise dot", () => {
    expect(rosterArmMark("turnFailed")).toEqual({ toneClass: "tone-turquoise", glyph: "dot", image: "", ink: undefined, motion: "still" });
  });

  it("draws a degraded view as a turquoise dot", () => {
    expect(rosterArmMark("degraded")).toEqual({ toneClass: "tone-turquoise", glyph: "dot", image: "", ink: undefined, motion: "still" });
  });

  // THE MERGE GLYPH (owner ruling, 2026-10-13): its ink and motion say which
  // arm, and an active merge draws the exchange arrows (owner request,
  // 2026-11-27).
  it("draws a queued merge as the still purple merge glyph", () => {
    expect(rosterArmMark("mergeQueued")).toEqual({ toneClass: "tone-purple", glyph: "merge", image: GLYPH_IMAGES.merge, ink: undefined, motion: "still" });
  });

  it("draws a running merge as the breathing purple exchange glyph", () => {
    expect(rosterArmMark("merging")).toEqual({ toneClass: "tone-purple", glyph: "exchange", image: GLYPH_IMAGES.exchange, ink: undefined, motion: "breathes" });
  });

  it("draws a failed merge as a green workspace with a red merge glyph", () => {
    expect(rosterArmMark("mergeFailed")).toEqual({ toneClass: "tone-green", glyph: "merge", image: GLYPH_IMAGES.merge, ink: "red", motion: "still" });
  });

  it("draws a landed merge as the green merge glyph", () => {
    expect(rosterArmMark("merged")).toEqual({ toneClass: "tone-green", glyph: "merge", image: GLYPH_IMAGES.merge, ink: undefined, motion: "still" });
  });

  it("draws an incidentally inactive workspace as the grey dot", () => {
    expect(rosterArmMark("inactive")).toEqual({ toneClass: "tone-none", glyph: "dot", image: "", ink: undefined, motion: "still" });
  });

  it("draws a booting session as the same grey dot, breathing", () => {
    expect(rosterArmMark("init")).toEqual({ ...rosterArmMark("inactive"), motion: "breathes" });
  });

  it("draws nothing at all for a workspace with no session", () => {
    expect(rosterArmMark("none")).toEqual({ toneClass: "tone-none", glyph: "none", image: "", ink: undefined, motion: "still" });
  });

  it("refuses an arm this build has no mark for", () => {
    expect(() => rosterArmMark("teleporting")).toThrow(MalformedView);
  });
});

// ONE ANIMATION, ONE CLAIM (owner ruling, 2026-10-13): a breath is something
// in progress; a gate or an interrupt landing waits on the user and is still.
describe("the rail's one animation", () => {
  it.each(["submitting", "awaitingResponse", "thinking", "vendorSilent", "clearing", "compacting", "idleAsync", "init", "merging"] as const)(
    "breathes on %s",
    (arm) => {
      expect(armMotion(arm)).toBe("breathes");
    },
  );

  it.each(["permission", "question", "coldGate", "waiting", "ready", "done", "interrupted", "turnFailed", "dead", "none", "inactive", "closing", "daemonImpaired", "mergeQueued", "mergeFailed", "merged"] as const)(
    "is still on %s",
    (arm) => {
      expect(armMotion(arm)).toBe("still");
    },
  );
});

describe("a row's mark with its one-shot mark", () => {
  it.each(ONE_SHOT_ARMS)("draws a breathing target in place of the %s mark, on the arm's own tone", (arm) => {
    expect(rosterRowMark(arm, ONE_SHOT)).toEqual({
      toneClass: rosterArmMark(arm).toneClass,
      glyph: "target",
      image: GLYPH_IMAGES.target,
      ink: undefined,
      motion: "breathes",
    });
  });

  it.each(
    ROSTER_STATUS_CASES.filter((arm) => !ONE_SHOT_ARMS.includes(arm)),
  )("draws the %s arm's own mark for a one-shot", (arm) => {
    expect(rosterRowMark(arm, ONE_SHOT)).toEqual(rosterArmMark(arm));
  });

  it("draws the arm's own mark for a row that is no one-shot", () => {
    expect(rosterRowMark("thinking", NO_MARKERS)).toEqual(rosterArmMark("thinking"));
  });

  it("refuses an arm the rail cannot draw even for a one-shot", () => {
    expect(() => rosterRowMark("notAnArm", ONE_SHOT)).toThrow(MalformedView);
  });
});

// A MERGE IN FLIGHT RUNNING A TURN (owner request, 2026-11-15): the merge
// glyph the `merging` arm draws stands in place of the turn's mark, in the
// merging ink, while the row keeps the turn's tone and breath.
describe("a row's mark with its merge-turn marker", () => {
  const MERGE_TURN: RowMarkers = { oneShot: false, mergeTurn: true, mergePaused: false };
  const TURN_ARMS = ["submitting", "thinking", "vendorSilent", "clearing", "compacting"] as const;

  it.each(TURN_ARMS)("draws the merging glyph in the merging ink over the %s arm's mark on the merging tone and its own motion", (arm) => {
    expect(rosterRowMark(arm, MERGE_TURN)).toEqual({
      ...rosterArmMark(arm),
      toneClass: rosterArmMark("merging").toneClass,
      glyph: rosterArmMark("merging").glyph,
      image: rosterArmMark("merging").image,
      ink: "purple",
    });
  });

  it("keeps the turn's breath", () => {
    expect(rosterRowMark("thinking", MERGE_TURN).motion).toBe("breathes");
  });

  it("takes the merging arm's purple tone for the dot", () => {
    expect(rosterRowMark("thinking", MERGE_TURN).toneClass).toBe(rosterArmMark("merging").toneClass);
  });

  it("outranks a working one-shot's target", () => {
    expect(rosterRowMark("thinking", { ...MERGE_TURN, oneShot: true }).glyph).toBe("exchange");
  });

  it("inks the merge-turn glyph amber under a paused queue and keeps the turn's breath", () => {
    const mark = rosterRowMark("thinking", { ...MERGE_TURN, mergePaused: true });
    expect([mark.glyph, mark.ink, mark.motion]).toEqual(["exchange", renderColors.paused_merge_mark.ink, "breathes"]);
  });
});

// A PAUSED QUEUE (owner ruling, 2026-10-14): every merge indicator the row
// draws takes the shared vocabulary's paused ink, the merge's breath stops,
// and the arm's tone stands.
describe("a row's mark with its merge-paused marker", () => {
  const PAUSED: RowMarkers = { oneShot: false, mergeTurn: false, mergePaused: true };

  it.each(["merging", "mergeQueued"] as const)("inks the paused %s glyph amber and holds it still on its own tone", (arm) => {
    expect(rosterRowMark(arm, PAUSED)).toEqual({ ...rosterArmMark(arm), ink: "amber", motion: "still" });
  });

  it("reads its ink and motion from the shared vocabulary", () => {
    const mark = rosterRowMark("merging", PAUSED);
    expect([mark.ink, mark.motion]).toEqual([renderColors.paused_merge_mark.ink, renderColors.paused_merge_mark.motion]);
  });

  it("refuses the marker on a row that draws no merge", () => {
    expect(() => rosterRowMark("ready", PAUSED)).toThrow(MalformedView);
  });

  it("refuses the marker on a failed merge", () => {
    expect(() => rosterRowMark("mergeFailed", PAUSED)).toThrow(MalformedView);
  });
});

describe("oneShotMark", () => {
  it("is the one-shot glyph's picture in the tone it is given", () => {
    expect(oneShotMark("tone-red")).toEqual({ toneClass: "tone-red", glyph: ONE_SHOT_GLYPH, image: GLYPH_IMAGES.target, ink: undefined, motion: "breathes" });
  });

  it("is the mark a working one-shot's row draws", () => {
    expect(rosterRowMark("thinking", { ...NO_MARKERS, oneShot: true })).toEqual(oneShotMark(rosterRowMark("thinking", NO_MARKERS).toneClass));
  });
});

describe("isMergeArm", () => {
  it.each(["merging", "mergeQueued", "mergeFailed", "merged"] as const)("names %s a merge's own arm", (arm) => {
    expect(isMergeArm(arm)).toBe(true);
  });

  it.each(["ready", "thinking", "done", "inactive"] as const)("names %s no merge's arm", (arm) => {
    expect(isMergeArm(arm)).toBe(false);
  });

  // THE ONE TEST of a merge's arm: the glyph and the queue's session parse share it.
  it.each([
    ["tones.ts", 'startsWith("merg")', 1],
    ["queue-space.ts", "isMergeArm(", 1],
  ] as const)("is the only merge-arm test in %s", (file, needle, want) => {
    const source = readFileSync(resolve(process.cwd(), "src/sidebar", file), "utf8");
    expect(source.split(needle).length - 1).toBe(want);
  });
});
