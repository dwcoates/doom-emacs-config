// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { create } from "@bufbuild/protobuf";
import type { DescField } from "@bufbuild/protobuf";
import {
  FooterStatusSchema,
  FooterStripSchema,
  type FooterStatus,
} from "../../../proto/gen/ts/frontend/v1/footer_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import {
  FOOTER_STATUS_CASES,
  statusArmClass,
} from "../../src/footer/tones.js";
import {
  IDLE_CLOCK_LABEL,
  drawClientDisconnectedStrip,
  drawFooterStrip,
  WAITING_FOR_API_GLYPH,
  WAITING_ON_USER_GLYPH,
  chipGlyph,
  CHIP_TOOLTIPS,
  chipWaiting,
  footerStatusActivity,
  withStatusFigure,
} from "../../src/footer/strip.js";
import { CHIP_PANELS, type FooterPanel } from "../../src/footer/expanded.js";
import {
  STATUS_COLOR_CYCLE_MS,
  STATUS_WAVE_ATTRIBUTE,
  STATUS_WAVE_CYCLE_MS,
  STATUS_WAVE_LETTER_OFFSET_MS,
  STILL_STATUS_STEPS,
  WAVING_STATUS_ARMS,
} from "../../src/breathing.js";
import {
  IGNORED_EXPIRY,
  harness,
  quietActivity,
  strip,
  type Harness,
  type StripInit,
} from "./harness.js";
import { createStopControls } from "../../src/footer/stop.js";
import { statusCellWord, statusWords } from "../../src/footer/parts.js";
import { TOOLTIP_KEY_ATTR, TOOLTIP_TEXT_ATTR } from "../../src/tooltip.js";

/** Every test's clock reads from here, so a countdown's arithmetic is exact. */
const NOW = 1_800_000_000_000;

beforeEach(() => {
  vi.useFakeTimers();
  vi.setSystemTime(NOW);
});
afterEach(() => {
  vi.useRealTimers();
});

interface Drawn {
  row: HTMLElement;
  selected: FooterPanel[];
  h: Harness;
}

/** Draw a strip, recording every panel the user's clicks would open. */
function drawStrip(init: StripInit = {}, selection: FooterPanel | null = null, h = harness()): Drawn {
  const selected: FooterPanel[] = [];
  const row = drawFooterStrip(strip(init), { ctx: h.ctx, stops: createStopControls(h.ctx, () => undefined), expiry: IGNORED_EXPIRY, editorNotice: null,
    selection,
    onSelect: (panel) => selected.push(panel),
  });
  return { row, selected, h };
}

// ---- the arm inventories, read off the generated schemas -------------------

/** The `status` oneof's fields, so a new arm reaches these tables by itself. */
const STATUS_FIELDS: readonly DescField[] =
  FooterStatusSchema.oneofs.find((oneof) => oneof.name === "status")?.fields ?? [];

/** Every (status arm, substatus arm) pair the contract declares. */
const SUBSTATUS_PAIRS: ReadonlyArray<[string, string]> = STATUS_FIELDS.flatMap((field) => {
  const message = field.fieldKind === "message" ? field.message : undefined;
  const substatus = message?.oneofs.find((oneof) => oneof.name === "substatus");
  return (substatus?.fields ?? []).map(
    (sub): [string, string] => [field.localName, sub.localName],
  );
});

/**
 * A status arm built by NAME, carrying the arm's quietest legal activity
 * unless VALUE states one (an explicit `activity: undefined` leaves it unset).
 *
 * The one cast in this suite, and a deliberate one: these fixtures are built
 * from arm names the schema enumerated at run time, so there is no static type
 * to build them under — which is exactly what makes the tables below fail when
 * a new arm lands rather than quietly skipping it.
 */
function status(
  statusCase: string,
  value: Record<string, unknown>,
): FooterStatus["status"] {
  const full = "activity" in value ? value : { ...value, activity: quietActivity(statusCase) };
  return create(FooterStatusSchema, {
    status: { case: statusCase, value: full },
  } as never).status;
}

/**
 * ARM with its first declared substatus set, so an arm whose substatus the
 * contract requires (merge failed's area) is drawn legally by a table that
 * walks every arm. VALUE is merged in as `status` takes it.
 */
function armStatus(arm: string, value: Record<string, unknown> = {}): FooterStatus["status"] {
  const firstSub = SUBSTATUS_PAIRS.find(([statusCase]) => statusCase === arm)?.[1];
  return firstSub === undefined
    ? status(arm, value)
    : status(arm, { ...value, substatus: { case: firstSub, value: {} } });
}

/** A status arm with SUB set. */
function withSubStatus(
  statusCase: string,
  subCase: string,
  subValue: Record<string, unknown> = {},
): FooterStatus["status"] {
  return status(statusCase, { substatus: { case: subCase, value: subValue } });
}

// ---- the status cell -------------------------------------------------------

describe("drawFooterStatus: every arm the contract declares", () => {
  it.each(FOOTER_STATUS_CASES.map((arm) => [arm]))("draws the %s arm", (arm) => {
    // Background is the only arm with no substatus oneof; waiting and loading
    // require an activity, which `withSubStatus` supplies.
    const firstSub = SUBSTATUS_PAIRS.find(([statusCase]) => statusCase === arm)?.[1];
    const value = firstSub === undefined ? status(arm, {}) : withSubStatus(arm, firstSub);
    const { row } = drawStrip({ status: value });
    expect(row.querySelector(".footer-status")?.getAttribute("data-arm")).toBe(arm);
  });

  it("paints the status cell with the vocabulary's tone class", () => {
    const { row } = drawStrip({ status: withSubStatus("working", "thinking") });
    expect(row.querySelector(".footer-status")?.classList.contains("tone-red")).toBe(true);
  });

  it("carries the arm as a class so an arm can be styled on its own", () => {
    const { row } = drawStrip({ status: withSubStatus("merging", "rebasing", { replayed: 1, total: 2 }) });
    expect(row.querySelector(".footer-status")?.classList.contains("arm-merging")).toBe(true);
  });

  it("refuses a status that sets no arm", () => {
    const bare = create(FooterStripSchema, {
      status: {},
      clock: {},
      tokens: { input: { text: "0 in" } },
      liveWork: {},
    });
    const h = harness();
    expect(() =>
      drawFooterStrip(bare, { ctx: h.ctx, stops: createStopControls(h.ctx, () => undefined), expiry: IGNORED_EXPIRY, editorNotice: null, selection: null, onSelect: () => {} }),
    ).toThrow(MalformedView);
  });
});

// ---- the activity cell ------------------------------------------------------

describe("drawFooterStatus: the activity cell every arm carries", () => {
  it.each(FOOTER_STATUS_CASES.map((arm) => [arm]))("draws the %s arm's activity cell", (arm) => {
    const { row } = drawStrip({ status: armStatus(arm) });
    expect(row.querySelector(".footer-activity")).not.toBeNull();
  });

  it.each(FOOTER_STATUS_CASES.map((arm) => [arm]))(
    "refuses a %s push with no activity — the schema always sets one",
    (arm) => {
      expect(() => drawStrip({ status: armStatus(arm, { activity: undefined }) })).toThrow(MalformedView);
    },
  );

  it("keeps the activity cell as the grow cell that owns the strip's slack", () => {
    const { row } = drawStrip();
    expect(row.querySelector(".footer-activity")?.classList.contains("pfooter-grow")).toBe(true);
  });

  it("draws no drag notch in the activity cell, the dock having nothing to drag", () => {
    const { row } = drawStrip();
    expect(row.querySelector(".footer-activity")?.querySelector(".pfooter-grab")).toBeNull();
  });
});

describe("footerStatusActivity", () => {
  it("hands over the cell the arm carries", () => {
    const u = create(FooterStatusSchema, { status: status("background", {}) });
    expect(footerStatusActivity(u).$typeName).toBe("frontend.v1.FooterStatusBackgroundActivity");
  });

  it("refuses an arm with no activity", () => {
    const u = create(FooterStatusSchema, { status: status("background", { activity: undefined }) });
    expect(() => footerStatusActivity(u)).toThrow(MalformedView);
  });
});

// ---- the step, drawn as the status -----------------------------------------

describe("drawFooterStatus: a step is drawn as the status", () => {
  it.each(SUBSTATUS_PAIRS)("draws %s/%s with no substatus cell", (statusCase, subCase) => {
    const { row } = drawStrip({ status: withSubStatus(statusCase, subCase) });
    expect(row.querySelector(".footer-substatus")).toBeNull();
  });

  it.each(SUBSTATUS_PAIRS)("draws %s/%s as two status cells before the clock", (statusCase, subCase) => {
    const { row } = drawStrip({ status: withSubStatus(statusCase, subCase) });
    expect(row.children[1]?.classList.contains("footer-activity")).toBe(true);
  });

  it.each(SUBSTATUS_PAIRS)("draws %s/%s without underscores", (statusCase, subCase) => {
    const { row } = drawStrip({ status: withSubStatus(statusCase, subCase) });
    expect(row.querySelector(".footer-status")?.textContent).not.toContain("_");
  });

  it.each(SUBSTATUS_PAIRS)("words %s/%s as the step's status word", (statusCase, subCase) => {
    const { row } = drawStrip({ status: withSubStatus(statusCase, subCase) });
    expect(row.querySelector(".footer-status")?.textContent).toContain(
      statusCellWord(statusCase, subCase),
    );
  });

  it.each(SUBSTATUS_PAIRS)("paints %s/%s in its status arm's tone", (statusCase, subCase) => {
    const { row } = drawStrip({ status: withSubStatus(statusCase, subCase) });
    expect(row.querySelector(".footer-status")?.classList.contains(statusArmClass(statusCase, subCase))).toBe(true);
  });

  it("names the status arm and the step on the cell", () => {
    const { row } = drawStrip({ status: withSubStatus("vendorFault", "auth") });
    const cell = row.querySelector(".footer-status");
    expect([cell?.getAttribute("data-arm"), cell?.getAttribute("data-substatus")]).toEqual(["vendorFault", "auth"]);
  });

  it.each([
    { name: "a held merge's step stands still, marked held", held: true, wantHeld: true, wantWaves: false },
    { name: "a running merge's step waves, unmarked", held: false, wantHeld: false, wantWaves: true },
  ])("$name", ({ held, wantHeld, wantWaves }) => {
    const value = held ? { substatus: { case: "testing", value: {} }, held: {} } : { substatus: { case: "testing", value: {} } };
    const { row } = drawStrip({ status: status("merging", value) });
    const cell = row.querySelector(".footer-status")!;
    expect([cell.hasAttribute("data-held"), cell.querySelector("[" + STATUS_WAVE_ATTRIBUTE + "]") !== null || cell.hasAttribute(STATUS_WAVE_ATTRIBUTE)]).toEqual([
      wantHeld,
      wantWaves,
    ]);
  });

  it("names no step on the cell of an arm whose substatus is unset", () => {
    const { row } = drawStrip({ status: status("idle", {}) });
    expect(row.querySelector(".footer-status")?.hasAttribute("data-substatus")).toBe(false);
  });

  it("draws a working turn that is executing as 'executing'", () => {
    const { row } = drawStrip({ status: withSubStatus("working", "executing") });
    expect(row.querySelector(".footer-status")?.textContent).toBe("executing");
  });

  it.each([
    ["finishing", {}, "finishing"],
    ["enqueued", { place: 2, waiting: 5 }, "enqueued 2/5"],
    ["preDeploy", {}, "pre-deploy"],
    ["rebasing", { replayed: 3, total: 7 }, "rebasing 3/7"],
    ["conflictResolution", {}, "conflict resolution"],
    ["testing", {}, "testing"],
    ["fixing", { attempt: 2, maxAttempts: 3 }, "fixing attempt 2/3"],
    ["committing", {}, "committing"],
    ["deploying", {}, "deploying"],
    ["postDeploy", {}, "post-deploy"],
  ])("draws the merging %s step as '%s'", (subCase, value, words) => {
    const { row } = drawStrip({ status: withSubStatus("merging", subCase, value) });
    expect(row.querySelector(".footer-status")?.textContent).toBe(words);
  });

  it.each([
    ["the turn", { turnInFlight: true, subagents: 0, shells: 0, monitors: 0, pending: 0, otherWorkspace: "" }, "waiting for the turn"],
    ["detached work", { turnInFlight: false, subagents: 2, shells: 1, monitors: 0, pending: 0, otherWorkspace: "" }, "waiting for 2 subagents, 1 shell"],
    ["another workspace", { turnInFlight: true, subagents: 0, shells: 0, monitors: 1, pending: 0, otherWorkspace: "rebase-home" }, "waiting for the turn, 1 monitor in rebase-home"],
    ["facts not in yet", { turnInFlight: false, subagents: 0, shells: 0, monitors: 0, pending: 0, otherWorkspace: "" }, "waiting for the session to come up"],
  ])("draws a merge awaiting %s as what it waits on", (_name, value, words) => {
    const { row } = drawStrip({ status: withSubStatus("merging", "awaitingFree", value) });
    expect(row.querySelector(".footer-status")?.textContent).toBe(words);
  });

  it("draws a deploy awaiting its turn with how many deploys are ahead", () => {
    const { row } = drawStrip({ status: withSubStatus("merging", "awaitingTurn", { ahead: 2 }) });
    expect(row.querySelector(".footer-status")?.textContent).toBe("awaiting turn: 2 ahead");
  });

  it("draws an owned pull request in a GitHub merge queue as deploying at its place", () => {
    const { row } = drawStrip({ status: withSubStatus("merging", "githubMergeQueue", { place: 3, total: 5 }) });
    expect(row.querySelector(".footer-status")?.textContent).toBe("deploying GitHub 3/5");
  });

  it("colours a GitHub merge queue place as a position", () => {
    const { row } = drawStrip({ status: withSubStatus("merging", "githubMergeQueue", { place: 3, total: 5 }) });
    expect(row.querySelector('.footer-status [data-datum="position"]')?.textContent).toBe("GitHub 3/5");
  });

  it("colours the deploys ahead as a count", () => {
    const { row } = drawStrip({ status: withSubStatus("merging", "awaitingTurn", { ahead: 2 }) });
    expect(row.querySelector('.footer-status [data-datum="count"]')?.textContent).toBe("2 ahead");
  });

  it("ends a status cell with its joiner and its coloured figure", () => {
    const cell = document.createElement("div");
    cell.appendChild(document.createTextNode("rebasing"));

    const got = withStatusFigure(cell, " ", "count", "3/7");

    expect(got).toBe(cell);
    expect(cell.textContent).toBe("rebasing 3/7");
    expect(cell.querySelector('[data-datum="count"]')?.textContent).toBe("3/7");
  });

  it.each([
    ["enqueued", { place: 2, waiting: 5 }],
    ["rebasing", { replayed: 3, total: 7 }],
    ["fixing", { attempt: 2, maxAttempts: 3 }],
    ["awaitingTurn", { ahead: 2 }],
    ["githubMergeQueue", { place: 3, total: 5 }],
    ["awaitingFree", {}],
  ])("ends the %s status with a joiner and one figure", (arm, value) => {
    const { row } = drawStrip({ status: withSubStatus("merging", arm, value) });

    const nodes = [...(row.querySelector(".footer-status")?.childNodes ?? [])];

    expect(nodes.slice(-2).map((n) => n.nodeType)).toEqual([Node.TEXT_NODE, Node.ELEMENT_NODE]);
    expect((nodes[nodes.length - 1] as HTMLElement).classList.contains("footer-status-figure")).toBe(true);
  });

  it("keeps a waving step's figure out of the wave", () => {
    const { row } = drawStrip({ status: withSubStatus("merging", "rebasing", { replayed: 3, total: 7 }) });
    expect(row.querySelector(".footer-status-figure .pfooter-wave-letter")).toBeNull();
  });

  it("waves only a waving step's word, letter for letter", () => {
    const { row } = drawStrip({ status: withSubStatus("merging", "rebasing", { replayed: 3, total: 7 }) });
    expect(row.querySelectorAll(".footer-status .pfooter-wave-letter")).toHaveLength("rebasing".length);
  });

  it("colours the enqueued place as a queue position", () => {
    const { row } = drawStrip({ status: withSubStatus("merging", "enqueued", { place: 2, waiting: 5 }) });
    expect(row.querySelector('.footer-status [data-datum="position"]')?.textContent).toBe("2/5");
  });

  it("colours the rebase progress as a count", () => {
    const { row } = drawStrip({ status: withSubStatus("merging", "rebasing", { replayed: 3, total: 7 }) });
    expect(row.querySelector('.footer-status [data-datum="count"]')?.textContent).toBe("3/7");
  });

  it("colours the fixing attempt as an attempt", () => {
    const { row } = drawStrip({ status: withSubStatus("merging", "fixing", { attempt: 2, maxAttempts: 3 }) });
    expect(row.querySelector('.footer-status [data-datum="attempt"]')?.textContent).toBe("2/3");
  });

  it.each([
    ["conflicts", "merge conflicts"],
    ["tests", "tests failed"],
    ["hook", "hook failed"],
    ["other", "merge failed"],
  ])("draws merge failed's %s area as '%s'", (subCase, words) => {
    const { row } = drawStrip({ status: withSubStatus("mergeFailed", subCase) });
    expect(row.querySelector(".footer-status")?.textContent).toBe(words);
  });

  it("paints the merge failed status green, the workspace being back with the user", () => {
    const { row } = drawStrip({ status: withSubStatus("mergeFailed", "conflicts") });
    expect(row.querySelector(".footer-status")?.classList.contains("tone-green")).toBe(true);
  });

  it("refuses a merge failed push that names no area", () => {
    expect(() => drawStrip({ status: status("mergeFailed", {}) })).toThrow(MalformedView);
  });

  it("words a landed merge 'merged' in tone-green", () => {
    const { row } = drawStrip({ status: status("merged", {}) });
    const cell = row.querySelector(".footer-status");
    expect([cell?.textContent, cell?.classList.contains("tone-green")]).toEqual(["merged", true]);
  });

  // A FINAL RESPONSE BEING UPDATED (owner request, 2026-10-30) reads
  // "updating" in the working red, never "working".
  it("words a final response being updated 'updating' in tone-red", () => {
    const { row } = drawStrip({ status: status("updating", {}) });
    const cell = row.querySelector(".footer-status");
    expect([cell?.textContent, cell?.classList.contains("tone-red")]).toEqual(["updating", true]);
  });

  // A GATE NAMES ITSELF (owner ruling, 2026-10-08): the status word is the
  // gate's kind, in the same green as done, never "waiting" and never red.
  it.each(["permission", "question"])("words a %s gate as its own kind in tone-green", (arm) => {
    const { row } = drawStrip({ status: status(arm, {}) });
    const cell = row.querySelector(".footer-status");
    expect([cell?.textContent, cell?.classList.contains("tone-green")]).toEqual([arm, true]);
  });

  it("words an arm with no substatus oneof as the arm", () => {
    const { row } = drawStrip({ status: status("background", {}) });
    expect(row.querySelector(".footer-status")?.textContent).toBe("background");
  });

  it("words an arm whose substatus oneof is unset as the arm", () => {
    const { row } = drawStrip({ status: status("idle", {}) });
    expect(row.querySelector(".footer-status")?.textContent).toBe("idle");
  });
});

// ---- the clock -------------------------------------------------------------

describe("drawFooterClock", () => {
  it("draws the idle dash when no turn is in flight", () => {
    const { row } = drawStrip();
    expect(row.querySelector(".footer-clock")?.textContent).toBe(IDLE_CLOCK_LABEL);
  });

  it("ticks the elapsed turn time from the shipped instant", () => {
    const { row } = drawStrip({ turnStartedAtMs: BigInt(NOW - 42_000) });
    expect(row.querySelector(".footer-clock .info-time")?.textContent).toBe("42s");
  });

  it("reads the nearest second when a tick samples just short of one", () => {
    // Arrange + Act: the turn's start does not share the shared ticker's phase.
    const { row } = drawStrip({ turnStartedAtMs: BigInt(NOW - 4920) });
    // Assert: five real seconds of turn reads 5s, not the lagging 4s.
    expect(row.querySelector(".footer-clock .info-time")?.textContent).toBe("5s");
  });

  it("re-reads the clock on the shared tick", () => {
    const { row } = drawStrip({ turnStartedAtMs: BigInt(NOW - 42_000) });
    vi.advanceTimersByTime(3000);
    expect(row.querySelector(".footer-clock .info-time")?.textContent).toBe("45s");
  });

  it("mounts the turn stop ONLY while the clock is live", () => {
    const { row } = drawStrip({ turnStartedAtMs: BigInt(NOW - 1000) });
    expect(row.querySelector(".footer-clock [data-interrupt]")).not.toBeNull();
  });

  it("draws no stop control for an idle clock", () => {
    const { row } = drawStrip();
    expect(row.querySelector("[data-interrupt]")).toBeNull();
  });

  // OWNER RULING, 2026-10-08: the clock is the duration of the prompt, frozen
  // at the turn's end and standing until the next submission.
  it("draws a finished turn's duration from its two instants", () => {
    const { row } = drawStrip({ turnStartedAtMs: BigInt(NOW - 600_000), turnEndedAtMs: BigInt(NOW - 558_000) });
    expect(row.querySelector(".footer-clock .info-time")?.textContent).toBe("42s");
  });

  it("never ticks a finished turn's duration", () => {
    const { row } = drawStrip({ turnStartedAtMs: BigInt(NOW - 600_000), turnEndedAtMs: BigInt(NOW - 558_000) });
    vi.advanceTimersByTime(3000);
    expect(row.querySelector(".footer-clock .info-time")?.textContent).toBe("42s");
  });

  it("draws no stop control for a finished turn's clock", () => {
    const { row } = drawStrip({ turnStartedAtMs: BigInt(NOW - 600_000), turnEndedAtMs: BigInt(NOW - 558_000) });
    expect(row.querySelector("[data-interrupt]")).toBeNull();
  });

  it("marks a finished turn's clock as not live", () => {
    const { row } = drawStrip({ turnStartedAtMs: BigInt(NOW - 600_000), turnEndedAtMs: BigInt(NOW - 558_000) });
    expect(row.querySelector(".footer-clock")?.getAttribute("data-live")).toBe("false");
  });

  it("refuses a turn's end with no start", () => {
    expect(() => drawStrip({ turnEndedAtMs: BigInt(NOW) })).toThrow(MalformedView);
  });
});

// ---- the tokens cell -------------------------------------------------------

describe("drawFooterTokensCell", () => {
  it("draws the daemon's figure verbatim", () => {
    const { row } = drawStrip({ tokens: { input: { text: "18.2k in" } } });
    expect(row.querySelector(".footer-tokens-input")?.textContent).toBe("18.2k in");
  });

  it("draws the alarm glyph only when the alarm tripped", () => {
    const { row } = drawStrip({ tokens: { input: { text: "18.2k in" }, alarm: {} } });
    expect(row.querySelector(".footer-tokens [data-alarm]")).not.toBeNull();
  });

  it("draws no alarm glyph when it did not", () => {
    const { row } = drawStrip({ tokens: { input: { text: "18.2k in" } } });
    expect(row.querySelector(".footer-tokens [data-alarm]")).toBeNull();
  });

  it("draws no verdict badge while the turn runs", () => {
    const { row } = drawStrip({ tokens: { input: { text: "18.2k in" } } });
    expect(row.querySelector("[data-verdict]")).toBeNull();
  });

  it("draws the complete verdict as ✓", () => {
    const { row } = drawStrip({
      tokens: { input: { text: "18.2k in" }, verdict: { verdict: { case: "complete", value: {} } } },
    });
    const badge = row.querySelector("[data-verdict]");
    expect(badge?.getAttribute("data-verdict")).toBe("complete");
    expect(badge?.textContent).toBe("✓");
  });

  // OWNER RULING, 2026-10-08: no red ✗ in the tokens cell. A failing verdict's
  // evidence is the token panel's line, never a glyph on the strip.
  it.each(["incomplete", "invalid"])("draws the %s verdict as no glyph at all, only the figure", (arm) => {
    const { row } = drawStrip({
      tokens: { input: { text: "18.2k in" }, verdict: { verdict: { case: arm as never, value: {} } } },
    });
    expect(row.querySelector(".footer-tokens")?.textContent).toBe("18.2k in");
  });

  it("refuses a verdict badge whose oneof sets no arm", () => {
    const h = harness();
    expect(() =>
      drawFooterStrip(strip({ tokens: { input: { text: "x" }, verdict: {} } }), { ctx: h.ctx, stops: createStopControls(h.ctx, () => undefined), expiry: IGNORED_EXPIRY, editorNotice: null,
        selection: null,
        onSelect: () => {},
      }),
    ).toThrow(MalformedView);
  });

  it("selects the tokens panel when clicked — no rpc involved", () => {
    const { row, selected, h } = drawStrip();
    row.querySelector<HTMLElement>(".footer-tokens")?.dispatchEvent(new MouseEvent("click"));
    expect(selected).toEqual(["tokens"]);
    expect(h.calls.interrupt).toHaveLength(0);
  });

  it("colors a figure with no heat not at all", () => {
    const { row } = drawStrip({ tokens: { input: { text: "--" } } });
    const input = row.querySelector<HTMLElement>(".footer-tokens-input");
    expect(input?.hasAttribute("data-heat")).toBe(false);
    expect(input?.style.color).toBe("");
  });

  it("colors the figure from its heat", () => {
    const { row } = drawStrip({ tokens: { input: { text: "40k in", heat: { position: 0.5 } } } });
    const input = row.querySelector<HTMLElement>(".footer-tokens-input");
    expect(input?.getAttribute("data-heat")).toBe("0.5");
    expect(input?.style.color).toContain("--token-heat-1");
  });

  it("refuses a heat outside the gradient", () => {
    const h = harness();
    expect(() =>
      drawFooterStrip(strip({ tokens: { input: { text: "x", heat: { position: 1.5 } } } }), { ctx: h.ctx, stops: createStopControls(h.ctx, () => undefined), expiry: IGNORED_EXPIRY, editorNotice: null,
        selection: null,
        onSelect: () => {},
      }),
    ).toThrow(MalformedView);
  });

  it("draws the idle figure the daemon states, verbatim", () => {
    const { row } = drawStrip({ tokens: { input: { text: "--" } } });
    expect(row.querySelector(".footer-tokens-input")?.textContent).toBe("--");
  });

  it("still selects the tokens panel when the idle figure is drawn", () => {
    const { row, selected } = drawStrip({ tokens: { input: { text: "--" } } });
    row.querySelector<HTMLElement>(".footer-tokens")?.dispatchEvent(new MouseEvent("click"));
    expect(selected).toEqual(["tokens"]);
  });

  it("marks the cell while its panel is the open one", () => {
    const { row } = drawStrip({}, "tokens");
    expect(row.querySelector(".footer-tokens")?.getAttribute("data-selected")).toBe("true");
  });
});

// ---- the live-work chips ---------------------------------------------------

describe("drawFooterChipAgents: the waiting-for-the-API glyph", () => {
  it("draws no waiting glyph while no agent waits for the API", () => {
    const { row } = drawStrip({ liveWork: { agents: { count: 2 } } });
    expect(row.querySelector('[data-glyph="waitingForApi"]')).toBeNull();
  });

  it("draws the waiting glyph with its count beside the chip's count", () => {
    const { row } = drawStrip({ liveWork: { agents: { count: 3, waitingForApi: { count: 1 } } } });
    expect(row.querySelector('[data-chip="agents"]')?.textContent).toBe(`⚙ 3 ${WAITING_FOR_API_GLYPH} 1`);
  });

  it("carries the waiting count on the glyph's holder", () => {
    const { row } = drawStrip({ liveWork: { agents: { count: 3, waitingForApi: { count: 2 } } } });
    expect(row.querySelector(".footer-chip-waiting")?.getAttribute("data-waiting-for-api")).toBe("2");
  });

  it("says what the glyph counts on hover", () => {
    const { row } = drawStrip({ liveWork: { agents: { count: 3, waitingForApi: { count: 2 } } } });
    expect(row.querySelector(".footer-chip-waiting")?.getAttribute(TOOLTIP_TEXT_ATTR)).toBe("2 waiting for the API");
  });
});

describe("drawFooterChipChildren: the waiting-on-you glyph", () => {
  it("draws no waiting glyph while no child waits on the user", () => {
    const { row } = drawStrip({ liveWork: { children: { count: 2 } } });
    expect(row.querySelector('[data-glyph="waitingOnUser"]')).toBeNull();
  });

  it("draws the waiting glyph with its count beside the chip's count", () => {
    const { row } = drawStrip({ liveWork: { children: { count: 2, waitingOnUser: { count: 1 } } } });
    expect(row.querySelector('[data-chip="children"]')?.textContent).toBe(`⇄ 2 ${WAITING_ON_USER_GLYPH} 1`);
  });

  it("carries the waiting count on the glyph's holder", () => {
    const { row } = drawStrip({ liveWork: { children: { count: 2, waitingOnUser: { count: 1 } } } });
    expect(row.querySelector(".footer-chip-waiting")?.getAttribute("data-waiting-on-user")).toBe("1");
  });

  it("says what the glyph counts on hover", () => {
    const { row } = drawStrip({ liveWork: { children: { count: 2, waitingOnUser: { count: 1 } } } });
    expect(row.querySelector(".footer-chip-waiting")?.getAttribute(TOOLTIP_TEXT_ATTR)).toBe("1 waiting on you");
  });

  it("opens the children panel when clicked", () => {
    const { row, selected } = drawStrip({ liveWork: { children: { count: 1 } } });
    row.querySelector<HTMLElement>('[data-chip="children"]')?.dispatchEvent(new MouseEvent("click"));
    expect(selected).toEqual(["children"]);
  });
});

describe("the chips' tooltips", () => {
  const ALL_CHIPS = {
    agents: { count: 1 },
    tasks: { done: 1, total: 2 },
    shells: { count: 1 },
    monitors: { count: 1 },
    crons: { count: 1 },
    children: { count: 1 },
  };

  it.each([
    ["agents", "Background subagents"],
    ["tasks", "Task progress"],
    ["shells", "Background shells"],
    ["monitors", "Background monitors"],
    ["crons", "Scheduled jobs"],
    ["children", "Open children"],
  ])("tooltips the %s chip with what it is for", (chip, text) => {
    // Arrange / Act
    const { row } = drawStrip({ liveWork: ALL_CHIPS });
    // Assert
    expect(row.querySelector(`[data-chip="${chip}"]`)?.getAttribute(TOOLTIP_TEXT_ATTR)).toBe(text);
  });

  it("keys every chip's tooltip by its panel, so it survives a redraw", () => {
    // Arrange / Act
    const { row } = drawStrip({ liveWork: ALL_CHIPS });
    // Assert
    const keys = [...row.querySelectorAll("[data-chip]")].map((el) => el.getAttribute(TOOLTIP_KEY_ATTR));
    expect(keys).toEqual(CHIP_PANELS.map((panel) => `chip:${panel}`));
  });

  it.each(Object.entries(CHIP_TOOLTIPS))("keeps the %s chip's tooltip to five words at most", (_chip, text) => {
    expect(text.split(" ").length).toBeLessThanOrEqual(5);
  });
});

describe("chipWaiting", () => {
  it("draws a space, the named glyph and the count", () => {
    const waiting = chipWaiting("waitingOnUser", "?", 3, "waiting on you");
    expect([waiting.textContent, waiting.querySelector("[data-glyph]")?.getAttribute("data-glyph")]).toEqual([
      " ? 3",
      "waitingOnUser",
    ]);
  });

  it("stamps the count under the name in kebab case", () => {
    expect(chipWaiting("waitingForApi", "⧗", 2, "waiting for the API").getAttribute("data-waiting-for-api")).toBe("2");
  });

  it("tooltips the figure with what the rows wait for", () => {
    expect(chipWaiting("waitingOnUser", "?", 3, "waiting on you").getAttribute(TOOLTIP_TEXT_ATTR)).toBe(
      "3 waiting on you",
    );
  });

  it("keys the figure's tooltip by its name, apart from its chip's", () => {
    expect(chipWaiting("waitingOnUser", "?", 3, "waiting on you").getAttribute(TOOLTIP_KEY_ATTR)).toBe(
      "chip:waitingOnUser",
    );
  });

  it("carries no native title, which would show beside the delayed tooltip", () => {
    expect(chipWaiting("waitingOnUser", "?", 3, "waiting on you").hasAttribute("title")).toBe(false);
  });

  it.each([
    ["agents", { agents: { count: 3, waitingForApi: { count: 1 } } }],
    ["children", { children: { count: 3, waitingOnUser: { count: 1 } } }],
  ])("is the one shape the %s chip's waiting figure takes", (chip, liveWork) => {
    const { row } = drawStrip({ liveWork });
    const drawn = row.querySelector(`[data-chip="${chip}"] .footer-chip-waiting`);
    expect(drawn?.childNodes).toHaveLength(3);
    expect(drawn?.querySelector(".footer-chip-glyph")).not.toBeNull();
  });
});

describe("chipGlyph", () => {
  it("draws the character named by its glyph", () => {
    const mark = chipGlyph("agents", "⚙");
    expect([mark.textContent, mark.getAttribute("data-glyph")]).toEqual(["⚙", "agents"]);
  });

  it("hides the glyph from assistive tech", () => {
    expect(chipGlyph("agents", "⚙").getAttribute("aria-hidden")).toBe("true");
  });
});

describe("drawFooterLiveWorkChips", () => {
  it("draws NO chips for a quiet workspace", () => {
    const { row } = drawStrip();
    expect(row.querySelectorAll(".footer-chip")).toHaveLength(0);
  });

  it("draws NO chips cell at all for a quiet workspace", () => {
    const { row } = drawStrip();
    expect(row.querySelector(".footer-chips")).toBeNull();
  });

  it.each([
    ["agents", { agents: { count: 1 } }],
    ["tasks", { tasks: { done: 0, total: 1 } }],
    ["shells", { shells: { count: 1 } }],
    ["monitors", { monitors: { count: 1 } }],
    ["crons", { crons: { count: 1 } }],
    ["children", { children: { count: 1 } }],
  ])("draws the chips cell when the %s chip alone is set", (_chip, liveWork) => {
    const { row } = drawStrip({ liveWork });
    expect(row.querySelector(".footer-chips")).not.toBeNull();
  });

  it.each([
    ["agents", { agents: { count: 3 } }, "3"],
    ["shells", { shells: { count: 2 } }, "2"],
    ["monitors", { monitors: { count: 1 } }, "1"],
    ["crons", { crons: { count: 4 } }, "4"],
    ["children", { children: { count: 2 } }, "2"],
  ])("draws the %s chip's count verbatim", (chip, liveWork, expected) => {
    const { row } = drawStrip({ liveWork });
    expect(row.querySelector(`[data-chip="${chip}"]`)?.textContent).toContain(expected);
  });

  it("draws the tasks chip as the tracker's fraction", () => {
    const { row } = drawStrip({ liveWork: { tasks: { done: 3, total: 7 } } });
    expect(row.querySelector('[data-chip="tasks"]')?.textContent).toContain("3/7");
  });

  it.each([
    ["agents", { agents: { count: 1 } }],
    ["tasks", { tasks: { done: 0, total: 1 } }],
    ["shells", { shells: { count: 1 } }],
    ["monitors", { monitors: { count: 1 } }],
    ["crons", { crons: { count: 1 } }],
    ["children", { children: { count: 1 } }],
  ])("gives the %s chip a glyph rather than a bare number", (chip, liveWork) => {
    const { row } = drawStrip({ liveWork });
    expect(row.querySelector(`[data-chip="${chip}"] [data-glyph]`)?.textContent).not.toBe("");
  });

  it("draws no merge tests chip while the merge is not testing", () => {
    const { row } = drawStrip({ liveWork: { agents: { count: 1 } } });
    expect(row.querySelector('[data-chip="mergeTests"]')).toBeNull();
  });

  it("draws every chip in CHIP_PANELS order, the chip panels' one precedence", () => {
    const { row } = drawStrip({
      liveWork: {
        children: { count: 1 },
        crons: { count: 1 },
        monitors: { count: 1 },
        shells: { count: 1 },
        tasks: { done: 0, total: 1 },
        agents: { count: 1 },
      },
    });
    expect([...row.querySelectorAll("[data-chip]")].map((el) => el.getAttribute("data-chip"))).toEqual([
      ...CHIP_PANELS,
    ]);
  });

  it("omits an unset chip entirely", () => {
    const { row } = drawStrip({ liveWork: { agents: { count: 1 } } });
    expect(row.querySelector('[data-chip="shells"]')).toBeNull();
  });

  it("selects a chip's panel on Enter, as the button it is", () => {
    // Arrange
    const { row, selected } = drawStrip({ liveWork: { agents: { count: 2 } } });
    // Act
    row
      .querySelector<HTMLElement>('[data-chip="agents"]')
      ?.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true }));
    // Assert
    expect(selected).toEqual(["agents"]);
  });

  it("selects a chip's panel when clicked", () => {
    const { row, selected } = drawStrip({ liveWork: { agents: { count: 2 } } });
    row.querySelector<HTMLElement>('[data-chip="agents"]')?.dispatchEvent(new MouseEvent("click"));
    expect(selected).toEqual(["agents"]);
  });

  it("highlights the chip whose panel is open", () => {
    const { row } = drawStrip({ liveWork: { agents: { count: 2 } } }, "agents");
    expect(row.querySelector('[data-chip="agents"]')?.getAttribute("data-selected")).toBe("true");
  });

  it("leaves an unselected chip unmarked", () => {
    const { row } = drawStrip(
      { liveWork: { agents: { count: 2 }, shells: { count: 1 } } },
      "agents",
    );
    expect(row.querySelector('[data-chip="shells"]')?.hasAttribute("data-selected")).toBe(false);
  });
});

// ---- arms a newer daemon set that this bundle cannot draw -------------------
//
// Each of these is the run-time half of an exhaustive switch: the compiler
// cannot see an arm whose descriptor this bundle does not carry, so the
// `default` refuses the frame instead of drawing something else.

describe("an arm this build has no case for", () => {
  it("refuses a STATUS arm the bundle cannot name", () => {
    // ARRANGE — a legal frame, then the arm a NEWER daemon set, poked in: the
    // generated `create` drops a case its descriptors do not know, which would
    // trip the unset-oneof refusal instead of the exhaustive switch's default.
    const h = harness();
    const view = strip();
    (view.status as unknown as { status: { case: string; value: unknown } }).status = {
      case: "hibernated",
      value: {},
    };
    // ACT / ASSERT
    expect(() =>
      drawFooterStrip(view, { ctx: h.ctx, stops: createStopControls(h.ctx, () => undefined), expiry: IGNORED_EXPIRY, editorNotice: null, selection: null, onSelect: () => {} }),
    ).toThrow(MalformedView);
  });

  it("refuses a TOKENS VERDICT arm the bundle cannot name", () => {
    const h = harness();
    const view = strip({
      tokens: { input: { text: "x" }, verdict: { verdict: { case: "complete", value: {} } } },
    });
    (
      view.tokens as unknown as { verdict: { verdict: { case: string; value: unknown } } }
    ).verdict.verdict = { case: "unaudited", value: {} };
    expect(() =>
      drawFooterStrip(view, { ctx: h.ctx, stops: createStopControls(h.ctx, () => undefined), expiry: IGNORED_EXPIRY, editorNotice: null, selection: null, onSelect: () => {} }),
    ).toThrow(MalformedView);
  });
});

describe("drawClientDisconnectedStrip: the one strip this client composes", () => {
  it("draws no drag notch in the activity cell", () => {
    const row = drawClientDisconnectedStrip("daemon unreachable", "AnswerColdGate: unavailable");
    expect(row.querySelector(".footer-activity")?.querySelector(".pfooter-grab")).toBeNull();
  });

  it("draws the verdict as the status word, never the arm's word disconnected", () => {
    const row = drawClientDisconnectedStrip("daemon unreachable", "AnswerColdGate: unavailable");
    expect(row.querySelector(".footer-status")?.textContent).not.toBe("disconnected");
  });

  it("marks the status cell with the disconnected arm, as a pushed strip does", () => {
    const row = drawClientDisconnectedStrip("daemon unreachable", "AnswerColdGate: unavailable");
    expect(row.querySelector(".footer-status")?.getAttribute("data-arm")).toBe("disconnected");
  });

  it("paints the status cell the agent-repl fault's tone from the shared vocabulary", () => {
    const row = drawClientDisconnectedStrip("daemon unreachable", "AnswerColdGate: unavailable");
    expect(row.querySelector(".footer-status")?.className).toContain(statusArmClass("agentReplFault"));
  });

  it("draws the verdict it was handed as the status", () => {
    const row = drawClientDisconnectedStrip("daemon unreachable", "AnswerColdGate: unavailable");
    expect(row.querySelector(".footer-status")?.textContent).toBe("daemon unreachable");
  });

  it("draws no substatus cell beside the verdict", () => {
    const row = drawClientDisconnectedStrip("daemon unreachable", "AnswerColdGate: unavailable");
    expect(row.querySelector(".footer-substatus")).toBeNull();
  });

  it("draws the ad-hoc activity line it was handed", () => {
    const row = drawClientDisconnectedStrip("daemon unreachable", "AnswerColdGate: unavailable");
    expect(row.querySelector(".footer-activity-client-verdict")?.textContent).toBe(
      "AnswerColdGate: unavailable",
    );
  });

  it("hovers the whole line, which the elastic cell ellipsizes", () => {
    const row = drawClientDisconnectedStrip("daemon unreachable", "a very long ad-hoc line");
    expect(row.querySelector<HTMLElement>(".footer-activity")?.title).toBe(
      "a very long ad-hoc line",
    );
  });

  it("draws NO clock, tokens or chips when nothing was ever pushed", () => {
    const row = drawClientDisconnectedStrip("daemon unreachable", "AnswerColdGate: unavailable");
    expect(row.querySelectorAll(".footer-clock, .footer-tokens, .footer-chips")).toHaveLength(0);
  });

  it("draws no chips cell from a last pushed strip that had no chip", () => {
    const h = harness();
    const row = drawClientDisconnectedStrip("daemon unreachable", "AnswerColdGate: unavailable", {
      strip: strip({}),
      deps: { ctx: h.ctx, selection: null, onSelect: () => {}, stops: createStopControls(h.ctx, () => undefined), expiry: IGNORED_EXPIRY, editorNotice: null },
    });
    expect(row.querySelector(".footer-chips")).toBeNull();
  });

  it("keeps the last pushed chips cell when it had a chip", () => {
    const h = harness();
    const row = drawClientDisconnectedStrip("daemon unreachable", "AnswerColdGate: unavailable", {
      strip: strip({ liveWork: { shells: { count: 1 } } }),
      deps: { ctx: h.ctx, selection: null, onSelect: () => {}, stops: createStopControls(h.ctx, () => undefined), expiry: IGNORED_EXPIRY, editorNotice: null },
    });
    expect(row.querySelector('.footer-chips [data-chip="shells"]')).not.toBeNull();
  });

  it("keeps the last pushed tokens cell, the figures being the last ones and not untrue", () => {
    const h = harness();
    const row = drawClientDisconnectedStrip("daemon unreachable", "AnswerColdGate: unavailable", {
      strip: strip({ tokens: { input: { text: "12.3k in" } } }),
      deps: { ctx: h.ctx, selection: null, onSelect: () => {}, stops: createStopControls(h.ctx, () => undefined), expiry: IGNORED_EXPIRY, editorNotice: null },
    });
    expect(row.querySelector(".footer-tokens")?.textContent).toContain("12.3k in");
  });
});

// ---- the status word's letter wave ----------------------------------------

/** The negative inline `animation-delay` ELEMENT renders with, in ms. */
function inlineDelayMs(element: Element): number {
  const got = /animation-delay:\s*-(\d+)ms/.exec(element.getAttribute("style") ?? "");
  if (got === null) throw new Error(`no negative delay on ${element.outerHTML}`);
  return Number(got[1]);
}

describe("inlineDelayMs", () => {
  it("reads the negative delay off the inline style", () => {
    // Arrange
    const element = document.createElement("span");
    element.setAttribute("style", "animation-delay:-1234ms");

    // Act / Assert
    expect(inlineDelayMs(element)).toBe(1234);
  });

  it("throws on an element with no negative delay", () => {
    // Arrange
    const element = document.createElement("span");

    // Act / Assert
    expect(() => inlineDelayMs(element)).toThrow(/no negative delay/);
  });
});

describe("the footer status word's letter wave", () => {
  /** The delay each `.pfooter-wave-letter` of the drawn status word renders with. */
  function letterDelays(row: HTMLElement): number[] {
    return [...row.querySelectorAll(".footer-status .pfooter-wave-letter")].map(inlineDelayMs);
  }

  /** The arm's fixture, with its first substatus where the arm declares one. */
  function armStatus(arm: string): FooterStatus["status"] {
    const sub = SUBSTATUS_PAIRS.find(([statusCase]) => statusCase === arm)?.[1];
    return sub === undefined ? status(arm, {}) : withSubStatus(arm, sub);
  }

  it.each([...WAVING_STATUS_ARMS].map((arm) => [arm]))(
    "splits the %s word into one span per letter",
    (arm) => {
      // Arrange / Act
      const { row } = drawStrip({ status: status(arm, {}) });

      // Assert
      expect(letterDelays(row)).toHaveLength(statusCellWord(arm).length);
    },
  );

  it("waves from the submitting phase, not only once the first activity lands", () => {
    // Arrange / Act — the daemon publishes `working · submitting` the moment a
    // prompt is accepted (before the shim answers), so the wave must be present
    // under the submitting substatus, not deferred to `working · thinking`.
    const { row } = drawStrip({ status: withSubStatus("working", "submitting") });

    // Assert — the word is split into waving letters straight away.
    expect(letterDelays(row).length).toBeGreaterThan(0);
    expect(row.querySelector(".footer-status")?.getAttribute("data-status-wave")).toBe("progress");
  });

  it("leaves the split word reading exactly as the step's own word", () => {
    // Arrange / Act
    const { row } = drawStrip({ status: withSubStatus("working", "thinking") });

    // Assert
    expect(row.querySelector(".footer-status")?.textContent).toBe("thinking");
  });

  it.each([...STILL_STATUS_STEPS].map((key) => key.split("/") as [string, string]))(
    "draws the still %s/%s step as plain text",
    (arm, step) => {
      // Arrange / Act
      const { row } = drawStrip({ status: withSubStatus(arm, step) });

      // Assert
      expect(row.querySelectorAll(".footer-status .pfooter-wave-letter")).toHaveLength(0);
    },
  );

  it("marks the waving cell as a progress status", () => {
    // Arrange / Act
    const { row } = drawStrip({ status: withSubStatus("working", "thinking") });

    // Assert
    expect(row.querySelector(".footer-status")?.getAttribute("data-status-wave")).toBe("progress");
  });

  it("advances the delay by one letter offset from each letter to the next", () => {
    // Arrange / Act
    const { row } = drawStrip({ status: withSubStatus("working", "thinking") });

    // Assert — modular, because the cycle can wrap between any two letters.
    const delays = letterDelays(row);
    const steps = delays.slice(1).map((delay, index) => {
      const previous = delays[index] ?? 0;
      return (delay - previous + STATUS_WAVE_CYCLE_MS) % STATUS_WAVE_CYCLE_MS;
    });
    expect(steps).toEqual(steps.map(() => STATUS_WAVE_LETTER_OFFSET_MS));
  });

  it("continues the phase across a redraw rather than restarting at zero", () => {
    // Arrange
    const before = letterDelays(drawStrip({ status: withSubStatus("working", "thinking") }).row);
    vi.setSystemTime(NOW + 900);

    // Act
    const after = letterDelays(drawStrip({ status: withSubStatus("working", "thinking") }).row);

    // Assert — the redraw is 900ms further along the same cycle, not back at 0.
    expect(after[0]).toBe(((before[0] ?? 0) + 900) % STATUS_WAVE_CYCLE_MS);
  });

  it("keeps the redrawn wave off the cycle's start, so no push reads as a stutter", () => {
    // Arrange
    drawStrip({ status: withSubStatus("working", "thinking") });
    vi.setSystemTime(NOW + 900);

    // Act
    const after = letterDelays(drawStrip({ status: withSubStatus("working", "thinking") }).row);

    // Assert
    expect(after[0]).not.toBe(0);
  });

  it.each(
    FOOTER_STATUS_CASES.filter((arm) => !WAVING_STATUS_ARMS.has(arm)).map((arm) => [arm]),
  )("draws the %s word as plain text, with no letter spans", (arm) => {
    // Arrange / Act
    const { row } = drawStrip({ status: armStatus(arm) });

    // Assert
    expect(row.querySelectorAll(".footer-status .pfooter-wave-letter")).toHaveLength(0);
  });

  it("draws the client's own disconnected verdict as plain text too", () => {
    // Arrange / Act
    const row = drawClientDisconnectedStrip("daemon unreachable", "a line");

    // Assert
    expect(row.querySelectorAll(".pfooter-wave-letter")).toHaveLength(0);
  });
});

// ---- the status word's colour sweep (the blanking-bug regression lock) -----

describe("the footer status word's whole-word colour sweep", () => {
  /** Every drawn `.pfooter-wave-letter` of the status word. */
  function statusLetters(row: HTMLElement): HTMLElement[] {
    return [...row.querySelectorAll<HTMLElement>(".footer-status .pfooter-wave-letter")];
  }

  it("gives each thinking letter a colour that is not transparent", () => {
    // Arrange / Act
    const { row } = drawStrip({ status: withSubStatus("working", "thinking") });

    // Assert — never the transparent fill that blanked the word before.
    for (const letter of statusLetters(row)) {
      const colour = getComputedStyle(letter).color;
      expect(colour).not.toBe("transparent");
      expect(colour).not.toBe("rgba(0, 0, 0, 0)");
    }
  });

  it("sets no clipped-gradient or transparent fill on any thinking letter", () => {
    // Arrange / Act
    const { row } = drawStrip({ status: withSubStatus("working", "thinking") });

    // Assert — the exact properties whose combination blanked the word.
    for (const letter of statusLetters(row)) {
      const style = letter.getAttribute("style") ?? "";
      expect(style).not.toMatch(/background-clip:\s*text/);
      expect(style).not.toMatch(/-webkit-text-fill-color:\s*transparent/);
      expect(style).not.toMatch(/color:\s*transparent/);
    }
  });

  it("sets no clipped-gradient or transparent fill on the word holder either", () => {
    // Arrange / Act
    const { row } = drawStrip({ status: withSubStatus("working", "thinking") });
    const holder = row.querySelector(".footer-status .pfooter-status-word");
    const style = holder?.getAttribute("style") ?? "";

    // Assert — the holder is where the reverted gradient rode; it must be clean.
    expect(style).not.toMatch(/background-clip:\s*text/);
    expect(style).not.toMatch(/-webkit-text-fill-color:\s*transparent/);
    expect(style).not.toMatch(/color:\s*transparent/);
  });

  it("renders the colour sweep's own delay on the word holder, on the slower colour cycle", () => {
    // Arrange — a first draw, then the clock passes one whole letter-wave cycle.
    const delays = (row: HTMLElement): { holder: number; head: number } => {
      const holder = row.querySelector(".footer-status .pfooter-status-word");
      const head = statusLetters(row)[0];
      if (holder === null || head === undefined) throw new Error("no status word drawn");
      return { holder: inlineDelayMs(holder), head: inlineDelayMs(head) };
    };
    const before = delays(drawStrip({ status: withSubStatus("working", "thinking") }).row);
    vi.setSystemTime(NOW + STATUS_WAVE_CYCLE_MS + 900);

    // Act
    const after = delays(drawStrip({ status: withSubStatus("working", "thinking") }).row);

    // Assert — the head letter wraps its cycle while the holder's colour
    // cycle, 40% longer per pass, carries the full elapsed time.
    expect(after.head).toBe((before.head + 900) % STATUS_WAVE_CYCLE_MS);
    expect(after.holder).toBe((before.holder + STATUS_WAVE_CYCLE_MS + 900) % STATUS_COLOR_CYCLE_MS);
  });

  it("continues the word's colour phase across a redraw rather than restarting at zero", () => {
    // Arrange
    const holderDelay = (row: HTMLElement): number => {
      const holder = row.querySelector(".footer-status .pfooter-status-word");
      if (holder === null) throw new Error("no status word holder drawn");
      return inlineDelayMs(holder);
    };
    const before = holderDelay(drawStrip({ status: withSubStatus("working", "thinking") }).row);
    vi.setSystemTime(NOW + 900);

    // Act
    const after = holderDelay(drawStrip({ status: withSubStatus("working", "thinking") }).row);

    // Assert
    expect(after).toBe((before + 900) % STATUS_COLOR_CYCLE_MS);
  });

  it("sets no colour of its own on any letter, so every letter wears the word's hue", () => {
    // Arrange / Act
    const { row } = drawStrip({ status: withSubStatus("working", "thinking") });

    // Assert — a letter's inline style is its bulge delay alone.
    for (const letter of statusLetters(row)) {
      expect(letter.getAttribute("style")).toMatch(/^animation-delay:-\d+ms$/);
    }
  });

  it("carries no colour-swept word at all under a non-progress arm", () => {
    // Arrange — a settled status stands still and hosts no colour sweep.
    const { row } = drawStrip({ status: status("idle", {}) });

    // Assert — the sweep lives only on `.pfooter-status-word`, absent here.
    expect(row.querySelectorAll(".footer-status .pfooter-status-word")).toHaveLength(0);
  });
});

