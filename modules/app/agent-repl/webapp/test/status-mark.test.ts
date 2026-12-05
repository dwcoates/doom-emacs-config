// @vitest-environment jsdom
import { describe, expect, it, vi } from "vitest";
import { create } from "@bufbuild/protobuf";
import { FeedChildMarkSchema, FeedChildSchema } from "../../proto/gen/ts/frontend/v1/feed_pb";
import { FooterChildRowSchema } from "../../proto/gen/ts/frontend/v1/footer_pb";
import { drawOneShotIcon, drawStatusMark, markFacts, statusNameTone } from "../src/status-mark.js";
import { MalformedView } from "../src/rpc/malformed.js";
import { drawFooterChildRow } from "../src/footer/expanded.js";
import { drawRosterRow } from "../src/sidebar/row.js";
import { drawFeedChild } from "../src/feed/child.js";
import { GLYPH_IMAGES, NO_MARKERS, ROSTER_ARM_CLASS, ROSTER_STATUS_CASES, type RosterStatusCase, type RowMarkers } from "../src/sidebar/tones.js";
import { protoArmName } from "../src/vocab.js";
import { row, sidebarContext } from "./sidebar/harness.js";
import { childHeadInit } from "./feed/child-init.js";
import { RecordingSink, WORKSPACE, mergeRow, rowContext } from "./feed/harness.js";
import { captureLogRecords } from "./log-capture.js";
import { scriptedAppContext } from "./rpc/app-context.js";

// THE ONE DRAWING, SPIED ON THROUGH: every caller still draws the real mark,
// and the spy records which surface asked for it.
vi.mock("../src/status-mark.js", async (importOriginal) => {
  const actual = await importOriginal<typeof import("../src/status-mark.js")>();
  return { ...actual, drawStatusMark: vi.fn(actual.drawStatusMark) };
});

/** The markup the DOM holds once glyph NAME's shared picture is drawn into a mark. */
function drawnPicture(name: string): string {
  const host = document.createElement("span");
  host.innerHTML = GLYPH_IMAGES[name] ?? "";
  return host.innerHTML;
}

/** The status mark a sidebar row for a workspace on ARM with MARKERS draws. */
function sidebarMark(arm: RosterStatusCase, markers: RowMarkers): HTMLElement {
  const drawn = drawRosterRow(
    row({ id: "ws-1", status: { case: arm, value: {} } as never, ...markers }),
    sidebarContext(),
    "R",
  );
  return drawn.querySelector<HTMLElement>(":scope > .row > .st")!;
}

/** The status mark a child bubble for a child on ARM with MARKERS draws. */
function bubbleMark(arm: RosterStatusCase, markers: RowMarkers): HTMLElement {
  const head = childHeadInit(0n);
  const u = create(FeedChildSchema, {
    head: {
      name: head.name,
      target: head.target,
      standing: head.standing,
      runtime: head.runtime,
      mark: {
        arm: { name: protoArmName(arm) },
        ...(markers.oneShot ? { oneShot: {} } : {}),
        ...(markers.mergeTurn ? { mergeTurn: {} } : {}),
        ...(markers.mergePaused ? { mergePaused: {} } : {}),
      },
    },
  });
  const ctx = scriptedAppContext({}, { workspace: WORKSPACE, failures: new RecordingSink() });
  return drawFeedChild(u, rowContext(ctx, mergeRow("m1"))).querySelector<HTMLElement>(".feed-child-head > .st")!;
}

describe("the one status mark's callers", () => {
  it("draws the sidebar row's mark and the child bubble's mark through drawStatusMark", async () => {
    // Arrange
    // The suite shares one module registry across files (`isolate: false`), so a caller another
    // file already loaded still holds the real drawing: load the callers afresh against the mock.
    vi.resetModules();
    captureLogRecords("info", await import("../src/log.js"));
    const { drawStatusMark: spied } = await import("../src/status-mark.js");
    const { drawRosterRow: freshRow } = await import("../src/sidebar/row.js");
    const { drawFeedChild: freshChild } = await import("../src/feed/child.js");
    const spy = vi.mocked(spied);
    spy.mockClear();
    const head = childHeadInit(0n);
    const bubble = create(FeedChildSchema, {
      head: { name: head.name, target: head.target, standing: head.standing, runtime: head.runtime, mark: { arm: { name: protoArmName("thinking") } } },
    });
    const ctx = scriptedAppContext({}, { workspace: WORKSPACE, failures: new RecordingSink() });
    // Act
    freshRow(row({ id: "ws-1", status: { case: "thinking", value: {} } as never }), sidebarContext(), "R");
    freshChild(bubble, rowContext(ctx, mergeRow("m1")));
    // Assert
    expect(spy.mock.calls.map(([arm, path]) => [arm, path])).toEqual([
      ["thinking", "R.status"],
      ["thinking", "FeedChild.head.mark"],
    ]);
  });
});

/** Every standing a workspace's mark is drawn for: each arm bare and as a one-shot, a merge turn over each turn arm, and a paused queue under each own merge. */
const TURN_ARMS: readonly RosterStatusCase[] = ["submitting", "thinking", "vendorSilent", "clearing", "compacting"];
const STANDINGS: ReadonlyArray<[string, RosterStatusCase, RowMarkers]> = [
  ...ROSTER_STATUS_CASES.map((arm): [string, RosterStatusCase, RowMarkers] => [arm, arm, NO_MARKERS]),
  ...ROSTER_STATUS_CASES.map((arm): [string, RosterStatusCase, RowMarkers] => [`${arm} as a one-shot`, arm, { ...NO_MARKERS, oneShot: true }]),
  ...TURN_ARMS.map((arm): [string, RosterStatusCase, RowMarkers] => [`${arm} in a merge turn`, arm, { ...NO_MARKERS, mergeTurn: true }]),
  ...TURN_ARMS.map((arm): [string, RosterStatusCase, RowMarkers] => [
    `${arm} in a merge turn on a paused queue`,
    arm,
    { ...NO_MARKERS, mergeTurn: true, mergePaused: true },
  ]),
  ...(["merging", "mergeQueued"] as const).map((arm): [string, RosterStatusCase, RowMarkers] => [
    `${arm} on a paused queue`,
    arm,
    { ...NO_MARKERS, mergePaused: true },
  ]),
];

describe("a child bubble's mark against its sidebar row's", () => {
  it.each(STANDINGS)("draws %s exactly as the sidebar row does", (_name, arm, markers) => {
    expect(bubbleMark(arm, markers).outerHTML).toBe(sidebarMark(arm, markers).outerHTML);
  });
});

/** The status mark a footer child row for a child on ARM with MARKERS draws. */
function footerRowMark(arm: RosterStatusCase, markers: RowMarkers): HTMLElement {
  const u = create(FooterChildRowSchema, {
    name: { text: "fix-a" },
    select: { target: { id: "ws-1" } },
    runtime: { startedAtMs: 0n },
    mark: {
      arm: { name: protoArmName(arm) },
      ...(markers.oneShot ? { oneShot: {} } : {}),
      ...(markers.mergeTurn ? { mergeTurn: {} } : {}),
      ...(markers.mergePaused ? { mergePaused: {} } : {}),
    },
  });
  const ctx = scriptedAppContext({}, { workspace: WORKSPACE, failures: new RecordingSink() });
  return drawFooterChildRow(u, { ctx } as never, "R.rows[0]").querySelector<HTMLElement>(".footer-row-main > .st")!;
}

describe("a footer child row's mark against its sidebar row's", () => {
  it.each(STANDINGS)("draws %s exactly as the sidebar row does", (_name, arm, markers) => {
    expect(footerRowMark(arm, markers).outerHTML).toBe(sidebarMark(arm, markers).outerHTML);
  });
});

describe("markFacts", () => {
  it("reads the arm and each marker's presence off a wire mark", () => {
    const mark = create(FeedChildMarkSchema, { arm: { name: "merge_queued" }, mergePaused: {} });
    expect(markFacts(mark, "R.mark")).toEqual({
      arm: "mergeQueued",
      markers: { oneShot: false, mergeTurn: false, mergePaused: true },
    });
  });

  it("refuses a mark with no arm, naming the field", () => {
    expect(() => markFacts(create(FeedChildMarkSchema, {}), "R.mark")).toThrow(MalformedView);
  });

  it("refuses an arm the schema does not spell, naming the field", () => {
    expect(() => markFacts(create(FeedChildMarkSchema, { arm: { name: "chartreuse" } }), "R.mark")).toThrow(MalformedView);
  });
});

describe("statusNameTone", () => {
  it.each([
    ["a turn in flight holds its red", "thinking", NO_MARKERS, "tone-red"],
    ["a merge turn is the turn's red beside the purple mark", "thinking", { ...NO_MARKERS, mergeTurn: true }, "tone-red"],
    ["an idle workspace wears its status color", "ready", NO_MARKERS, "tone-green"],
    ["a cold gate wears its status color", "coldGate", NO_MARKERS, "tone-green"],
  ] as const)("%s", (_name, arm, markers, want) => {
    expect(statusNameTone({ arm, markers })).toBe(want);
  });

  it("answers the resting ink for an arm the vocabulary colors none", () => {
    expect(statusNameTone({ arm: "inactive", markers: NO_MARKERS })).toBeUndefined();
  });

  it("answers the resting ink for a background row with no unread turn end", () => {
    expect(statusNameTone({ arm: "idleAsync", markers: NO_MARKERS })).toBeUndefined();
  });
});

describe("the status mark", () => {
  it.each([...ROSTER_STATUS_CASES])("paints %s the shared vocabulary's color", (arm) => {
    const mark = drawStatusMark(arm, "R.status", NO_MARKERS);
    expect(mark.classList.contains(ROSTER_ARM_CLASS[arm])).toBe(true);
  });

  it.each([...ROSTER_STATUS_CASES])("names %s's glyph", (arm) => {
    expect(drawStatusMark(arm, "R.status", NO_MARKERS).hasAttribute("data-glyph")).toBe(true);
  });

  it("draws a failed turn end as a turquoise dot", () => {
    const mark = drawStatusMark("turnFailed", "R.status", NO_MARKERS);
    expect(mark.classList.contains("tone-turquoise")).toBe(true);
    expect(mark.getAttribute("data-glyph")).toBe("dot");
  });

  it("draws an active merge as the exchange glyph in a glyph box", () => {
    const mark = drawStatusMark("merging", "R.status", NO_MARKERS);
    expect([mark.getAttribute("data-glyph"), mark.classList.contains("st-glyph"), mark.innerHTML]).toEqual([
      "exchange",
      true,
      drawnPicture("exchange"),
    ]);
  });

  it.each(["mergeQueued", "mergeFailed", "merged"] as const)(
    "draws %s as the merge glyph in a glyph box",
    (arm) => {
      const mark = drawStatusMark(arm, "R.status", NO_MARKERS);
      expect([mark.getAttribute("data-glyph"), mark.classList.contains("st-glyph"), mark.innerHTML]).toEqual([
        "merge",
        true,
        drawnPicture("merge"),
      ]);
    },
  );

  it("inks a failed merge's glyph red on its green tone", () => {
    const mark = drawStatusMark("mergeFailed", "R.status", NO_MARKERS);
    expect([mark.classList.contains("tone-green"), mark.classList.contains("ink-red")]).toEqual([true, true]);
  });

  it("inks a compaction's dot orange on its red tone", () => {
    const mark = drawStatusMark("compacting", "R.status", NO_MARKERS);
    expect([mark.classList.contains("tone-red"), mark.classList.contains("ink-orange")]).toEqual([true, true]);
  });

  it("inks a thinking dot in its own tone", () => {
    const mark = drawStatusMark("thinking", "R.status", NO_MARKERS);
    expect([...mark.classList].filter((c) => c.startsWith("ink-"))).toEqual([]);
  });

  it("draws a grey dot for an incidentally inactive workspace", () => {
    const mark = drawStatusMark("inactive", "R.status", NO_MARKERS);
    expect([mark.getAttribute("data-glyph"), mark.classList.contains("tone-none"), mark.textContent]).toEqual([
      "dot",
      true,
      "",
    ]);
  });

  it("draws a snowflake for a cold gate", () => {
    expect(drawStatusMark("coldGate", "R.status", NO_MARKERS).innerHTML).toBe(drawnPicture("snowflake"));
  });

  it("draws no picture for a workspace with no session", () => {
    expect(drawStatusMark("none", "R.status", NO_MARKERS).textContent).toBe("");
  });

  // THE MARK STANDS STILL (owner request, 2026-10-14): the name breathes in
  // its place.
  it.each(["thinking", "merging", "init", "compacting"] as const)("holds a %s mark still", (arm) => {
    expect(drawStatusMark(arm, "R.status", NO_MARKERS).classList.contains("breathes")).toBe(false);
  });

});
describe("drawOneShotIcon", () => {
  it("draws the one-shot mark's glyph through the one mark drawer, as a working one-shot's row draws it", () => {
    // Arrange
    const row = drawStatusMark("thinking", "R.status", { ...NO_MARKERS, oneShot: true });
    // Act
    const icon = drawOneShotIcon();
    // Assert
    expect([icon.getAttribute("data-glyph"), icon.innerHTML, icon.classList.contains("st-glyph")]).toEqual([
      row.getAttribute("data-glyph"),
      row.innerHTML,
      true,
    ]);
  });

  it("wears no workspace's tone", () => {
    expect(drawOneShotIcon().className).toBe("st st-glyph");
  });
});
