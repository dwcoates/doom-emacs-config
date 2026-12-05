// @vitest-environment jsdom
/**
 * THE SECTION FIT (owner requests, 2026-10-11, 2026-10-18 and 2026-10-27):
 * the rail never scrolls. Once it is out of room, the Open section lengthens
 * until Deploys and the Backlog below it are left three lines each, the
 * two sharing those six lines, and each section scrolls the rest. Deploys
 * claims room only for its queues and today's merges, and a short rail
 * shrinks the Backlog before it. The lowest open section
 * reaches the rail's foot, its cut line fading out. jsdom lays nothing out, so
 * `laidOut` states the geometry the engine would give: a rail SCROLLER px
 * tall, a pane whose content other than the sections' rows regions is
 * OTHERS px, and lines of ROW px each.
 */
import { describe, expect, it } from "vitest";
import { drawWorkspaceRoster } from "../../src/sidebar/roster.js";
import { createDeploysFold } from "../../src/sidebar/deploys-fold.js";
import { MERGE_QUEUE_CLASS } from "../../src/sidebar/merge-queue-view.js";
import {
  BAND_LINES_ATTRIBUTE,
  BAND_MORE_ATTRIBUTE,
  BAND_STRETCHED_ATTRIBUTE,
  allocateSectionLines,
  bandShare,
  combineStops,
  splitLines,
  fitBands,
  installBandFit,
  mergedTodayLines,
  deploysFloorLines,
  paintBandMore,
  regionLines,
  regionStops,
  REGION_SELECTOR,
  sectionRegions,
  BAND_SIZED_ATTRIBUTE,
  bandSize,
  fittedSection,
  sizeSectionLines,
} from "../../src/sidebar/band-fit.js";
import { captureLogRecords, forwardedRecord, forwardedRecords } from "../log-capture.js";
import { fireResize } from "../resize-observer.js";
import {
  NOW,
  fakeTicker,
  backlogSection,
  mergedSection,
  mergeQueueBand,
  mergingHead,
  openSection,
  queueGroup,
  waitingMerge,
  repoSection,
  roster,
  row,
  sidebarContext,
  startOfToday,
  startOfTomorrow,
} from "./harness.js";
import { boxRect } from "../dom-rect.js";

const ROW = 20;

/** The stops of a section of N lines, ROW px each. */
function stops(n: number): number[] {
  return Array.from({ length: n + 1 }, (_, k) => k * ROW);
}

/** What a rail is drawn with: its rows per section, how many merges are today's, and the folds. */
interface Drawing {
  open?: number;
  backlog?: number;
  merged?: number;
  /** How many of the merged rows, the first ones, landed today. */
  today?: number;
  folded?: { open?: boolean; backlog?: boolean; merged?: boolean };
  /** Whether the Recently Merged group stays open, as it is drawn, or was folded by hand (deploys-fold.ts); open unless said. */
  expanded?: boolean;
  /** How many lines the Merge Queue section's one queue draws, its head and the merges waiting; none unless said. */
  queued?: number;
}

/**
 * A rail drawn as DRAWING says.
 *
 * THE RAIL NOW PLACES ONE OF OPEN, RECENTLY MERGED AND BACKLOG (owner ruling
 * A6, `section-heading.ts`), and the fit is the same code whichever it is.
 * To keep every rule of the fit under test, the pane here is composed of the
 * four sections as the rail drew them before, each drawn by the drawer as the
 * section shown: Open, the Merge Queue, then Recently Merged and the Backlog
 * when they hold rows, each folded when FOLDED says (`band-fit.ts` reads the
 * folded class).
 */
function drawn({ open = 0, backlog = 0, merged = 0, today = 0, folded = {}, expanded = true, queued = 0 }: Drawing): { scroller: HTMLElement; pane: HTMLElement } {
  const folds = createDeploysFold(document, () => undefined);
  const openRows = Array.from({ length: open }, (_, i) => row({ id: `o-${i}` }));
  const backlogRows = Array.from({ length: backlog }, (_, i) => row({ id: `h-${i}` }));
  const mergedRows = Array.from({ length: merged }, (_, i) =>
    row({
      id: `m-${i}`,
      closed: true,
      status: { case: "merged", value: {} },
      when: { case: "merged", value: { atMs: BigInt(i < today ? startOfToday() + 60_000 : startOfToday() - (i + 1) * 60_000) } },
    }),
  );
  const draw = (shown: "open" | "recentlyMerged" | "backlog"): HTMLElement =>
    drawWorkspaceRoster(
      roster({
        shown,
        repos: open === 0 ? [] : [repoSection({ id: "alpha", rows: openRows })],
        open: openSection(),
        backlog: backlogSection(backlogRows, backlog),
        merged: mergedSection(mergedRows, false),
        mergeQueue: mergeQueueBand(
          queued === 0
            ? []
            : [queueGroup({ id: "alpha", queue: { head: mergingHead("q-0"), waiting: Array.from({ length: queued - 1 }, (_, i) => waitingMerge(`q-${i + 1}`)) } })],
        ),
      }),
      sidebarContext(undefined, undefined, undefined, undefined, folds),
    );
  const scroller = document.createElement("div");
  scroller.className = "sb-scroll";
  scroller.appendChild(draw("open"));
  const pane = scroller.querySelector(".sb-pane") as HTMLElement;
  const section = (root: HTMLElement, cls: string): HTMLElement => root.querySelector(`.sb-pane > .${cls}`) as HTMLElement;
  if (merged > 0) pane.appendChild(section(draw("recentlyMerged"), "merged-section"));
  if (backlog > 0) pane.appendChild(section(draw("backlog"), "backlog-section"));
  for (const [cls, isFolded] of [
    ["open-section", folded.open],
    ["merged-section", folded.merged],
    ["backlog-section", folded.backlog],
  ] as const) {
    if (isFolded === true) pane.querySelector(`:scope > .${cls}`)?.classList.add("folded");
  }
  document.body.replaceChildren(scroller);
  const group = scroller.querySelector<HTMLElement>(".merged-section .merged-group");
  if (!expanded && group !== null) folds.toggle(group);
  return { scroller, pane };
}

/** A DOMRect at TOP, HEIGHT tall. */
function rect(top: number, height: number): DOMRect {
  return boxRect({ top, height });
}

/** Each section's class and its rows region's selector. */
const REGIONS = {
  "open-section": ":scope > .sb-sections",
  "merge-queue-section": ":scope > .rows",
  "backlog-section": ":scope > .rows",
  "merged-section": ":scope > .rows",
} as const;

type SectionClass = keyof typeof REGIONS;

/** PANE's section of CLS's rows region. */
function region(pane: HTMLElement, cls: SectionClass): HTMLElement | null {
  return pane.querySelector(`:scope > .${cls}`)?.querySelector<HTMLElement>(REGIONS[cls]) ?? null;
}

/**
 * Lay one section's rows region out: its lines ROW px each, as tall as its
 * height says, else capped by its max-height. A folded Deploys group's
 * header is a line, and the merged rows under it are drawn as none, as the
 * stylesheet draws them.
 */
function layRegion(pane: HTMLElement, cls: SectionClass): void {
  const section = pane.querySelector<HTMLElement>(`:scope > .${cls}`);
  const rows = region(pane, cls);
  if (section === null || rows === null) return;
  const lines = [...rows.querySelectorAll<HTMLElement>(".row, .sb-mq-head, .sb-mq-waiting, .merged-group.folded > .merged-group-head")].filter(
    (line) => line.matches(".merged-group-head") || line.closest(".merged-group.folded") === null,
  );
  const full = lines.length * ROW;
  const height = (): number => {
    if (section.classList.contains("folded")) return 0;
    if (rows.style.height !== "") return Number.parseFloat(rows.style.height);
    return rows.style.maxHeight === "" ? full : Number.parseFloat(rows.style.maxHeight);
  };
  rows.getBoundingClientRect = () => rect(0, height());
  lines.forEach((line, i) => {
    line.getBoundingClientRect = () => rect(i * ROW - rows.scrollTop, ROW);
  });
  Object.defineProperty(rows, "scrollHeight", { configurable: true, value: full });
  Object.defineProperty(rows, "clientHeight", { configurable: true, get: height });
}

/** The drawn height of PANE's section of CLS's rows region. */
function regionHeight(pane: HTMLElement, cls: SectionClass): number {
  return region(pane, cls)?.getBoundingClientRect().height ?? 0;
}

/**
 * State the rail scroller's drawn height, framed by no border or padding:
 * declared in px, as an engine computes every length (jsdom computes an
 * undeclared one as a keyword).
 */
function railHeight(scroller: HTMLElement, rail: number): void {
  scroller.style.border = "0px none";
  scroller.style.padding = "0px";
  scroller.getBoundingClientRect = () => rect(0, rail);
}

const SECTIONS: SectionClass[] = ["open-section", "merged-section", "backlog-section"];

/** Every section the fit lays out, the Merge Queue section's included, top to bottom. */
const LAID_OUT: SectionClass[] = ["open-section", "merge-queue-section", "merged-section", "backlog-section"];

/**
 * State the layout: the rail's height and the pane's other content. OTHERS
 * may read the sections' drawn heights, for a layout whose other content
 * moves with the fit.
 */
function laidOut(
  { scroller, pane }: { scroller: HTMLElement; pane: HTMLElement },
  rail: number,
  others: number | (() => number),
): void {
  for (const cls of LAID_OUT) layRegion(pane, cls);
  railHeight(scroller, rail);
  const other = typeof others === "number" ? () => others : others;
  pane.getBoundingClientRect = () => rect(0, other() + LAID_OUT.reduce((sum, cls) => sum + regionHeight(pane, cls), 0));
}

/** A section's box in PANE. */
function band(pane: HTMLElement, cls: SectionClass): HTMLElement {
  return pane.querySelector(`:scope > .${cls}`) as HTMLElement;
}

/** A section's region max-height, as the fit wrote it. */
function maxHeight(pane: HTMLElement, cls: SectionClass): string {
  return (region(pane, cls) as HTMLElement).style.maxHeight;
}

/** Every section's region max-height, top to bottom. */
function maxHeights(pane: HTMLElement): string[] {
  return SECTIONS.map((cls) => maxHeight(pane, cls));
}

/** Every section's region height, as the fit wrote it, top to bottom. */
function heights(pane: HTMLElement): string[] {
  return SECTIONS.map((cls) => (region(pane, cls) as HTMLElement).style.height);
}

/** What `allocateSectionLines` is handed: sections of O, H and M lines, TODAY of M today's. */
function sections(o: number, h: number, m: number, today = 0, floor = 0) {
  return { open: stops(o), backlog: stops(h), merged: stops(m), mergedToday: today, mergedFloor: floor };
}

describe("bandShare", () => {
  it.each([
    { name: "three lines each to two long bands", backlog: 10, today: 10, want: { backlog: 3, merged: 3 } },
    { name: "five to the Backlog beside one merge today", backlog: 10, today: 1, want: { backlog: 5, merged: 1 } },
    { name: "four to the Backlog beside two merges today", backlog: 10, today: 2, want: { backlog: 4, merged: 2 } },
    { name: "a short the Backlog's lines to today's merges", backlog: 2, today: 10, want: { backlog: 2, merged: 4 } },
    { name: "only the lines two short bands need", backlog: 3, today: 2, want: { backlog: 3, merged: 2 } },
    { name: "nothing to two empty bands", backlog: 0, today: 0, want: { backlog: 0, merged: 0 } },
  ])("shares $name", ({ backlog, today, want }) => {
    // Arrange / Act
    const got = bandShare(today, backlog);
    // Assert
    expect(got).toEqual(want);
  });
});

describe("combineStops", () => {
  it.each([
    { name: "the queue's stops, then the merged ones standing on the queue's height", queue: stops(2), merged: stops(3), want: [0, 20, 40, 60, 80, 100] },
    { name: "the merged stops alone under no queue", queue: [0], merged: stops(2), want: [0, 20, 40] },
    { name: "the queue's stops alone over no merge", queue: stops(2), merged: [0], want: [0, 20, 40] },
  ])("lays out $name", ({ queue, merged, want }) => {
    expect(combineStops(queue, merged)).toEqual(want);
  });

  it("refuses stops that do not start at 0", () => {
    expect(() => combineStops([5, 20], stops(1))).toThrow(/queue stops/);
  });
});

describe("splitLines", () => {
  it.each([
    { name: "gives the queue its lines first", lines: 5, queueTotal: 2, want: { queue: 2, merged: 3 } },
    { name: "gives the queue all of a share shorter than it", lines: 1, queueTotal: 3, want: { queue: 1, merged: 0 } },
    { name: "gives the merges every line with no queue", lines: 4, queueTotal: 0, want: { queue: 0, merged: 4 } },
  ])("$name", ({ lines, queueTotal, want }) => {
    expect(splitLines(lines, queueTotal)).toEqual(want);
  });
});

describe("allocateSectionLines", () => {
  it.each([
    { name: "every section whole when all fit", room: 12 * ROW, s: sections(2, 4, 6), want: { open: 2, backlog: 4, merged: 6 } },
    { name: "the Open section all but three lines of each band", room: 20 * ROW, s: sections(40, 40, 40, 40), want: { open: 14, backlog: 3, merged: 3 } },
    { name: "five lines to the Backlog beside one merge today", room: 20 * ROW, s: sections(40, 40, 1, 1), want: { open: 14, backlog: 5, merged: 1 } },
    { name: "four lines to the Backlog beside two merges today", room: 20 * ROW, s: sections(40, 40, 2, 2), want: { open: 14, backlog: 4, merged: 2 } },
    { name: "no line to older merges while the Open section scrolls", room: 20 * ROW, s: sections(40, 2, 10, 0), want: { open: 18, backlog: 2, merged: 0 } },
    { name: "the lines reaching today's merges, older ones above them", room: 20 * ROW, s: sections(40, 40, 10, 2), want: { open: 14, backlog: 4, merged: 2 } },
    { name: "older merges the room a whole Open and Backlog leave", room: 10 * ROW, s: sections(3, 2, 30, 0), want: { open: 3, backlog: 2, merged: 5 } },
    { name: "the Backlog grown before older merges", room: 10 * ROW, s: sections(2, 10, 10, 0), want: { open: 2, backlog: 8, merged: 0 } },
    { name: "today's merges grown before the Backlog", room: 13 * ROW, s: sections(2, 20, 20, 20), want: { open: 2, backlog: 3, merged: 8 } },
    { name: "every merge the room a whole Backlog leaves", room: 12 * ROW, s: sections(0, 1, 20, 9), want: { open: 0, backlog: 1, merged: 11 } },
    { name: "a short rail's the Backlog shrunk first", room: 5 * ROW, s: sections(10, 10, 10, 10), want: { open: 0, backlog: 2, merged: 3 } },
    { name: "a short rail's the Backlog shrunk away before Deploys gives a line", room: 2 * ROW, s: sections(10, 10, 10, 10), want: { open: 0, backlog: 0, merged: 2 } },
    { name: "an open Deploys group's floor taken from the Backlog's share", room: 20 * ROW, s: sections(40, 40, 40, 0, 4), want: { open: 14, backlog: 2, merged: 4 } },
    { name: "a floor of the whole share taken from the Backlog entirely", room: 20 * ROW, s: sections(40, 40, 40, 0, 6), want: { open: 14, backlog: 0, merged: 6 } },
    { name: "a floor beyond the share taken from the Open section", room: 20 * ROW, s: sections(40, 40, 40, 0, 8), want: { open: 12, backlog: 0, merged: 8 } },
    { name: "a floor shrunk only in a rail too short for it", room: 5 * ROW, s: sections(10, 10, 10, 0, 6), want: { open: 0, backlog: 0, merged: 5 } },
    { name: "nothing in no room at all", room: -100, s: sections(10, 10, 10, 10), want: { open: 0, backlog: 0, merged: 0 } },
    { name: "a folded Open section's room to the bands", room: 9 * ROW, s: sections(0, 5, 40, 0), want: { open: 0, backlog: 5, merged: 4 } },
    {
      name: "the room a tall Open line cannot use to the Backlog",
      room: 10 * ROW,
      s: { open: [0, ROW, 2 * ROW, 5 * ROW], backlog: stops(10), merged: stops(10), mergedToday: 0, mergedFloor: 0 },
      want: { open: 2, backlog: 8, merged: 0 },
    },
    {
      name: "the room a tall Open line and a whole Backlog leave to older merges",
      room: 8 * ROW,
      s: { open: [0, ROW, 2 * ROW, 5 * ROW], backlog: stops(4), merged: stops(10), mergedToday: 0, mergedFloor: 0 },
      want: { open: 2, backlog: 4, merged: 2 },
    },
    {
      name: "the room a tall Backlog line cannot use to older merges",
      room: 9 * ROW,
      s: { open: stops(1), backlog: [0, ROW, 2 * ROW, 3 * ROW, 4 * ROW, 8 * ROW], merged: stops(10), mergedToday: 3, mergedFloor: 0 },
      want: { open: 1, backlog: 4, merged: 4 },
    },
  ])("allocates $name", ({ room, s, want }) => {
    // Arrange / Act
    const got = allocateSectionLines(room, s);
    // Assert
    expect(got).toEqual(want);
  });

  it.each([
    { name: "no stops", s: { ...sections(3, 3, 3), backlog: [] } },
    { name: "stops not starting at zero", s: { ...sections(3, 3, 3), open: [5, 20] } },
    { name: "shrinking stops", s: { ...sections(3, 3, 3), merged: [0, 20, 10] } },
    { name: "more lines of today's merges than the band has", s: sections(3, 3, 3, 4) },
    { name: "a negative count of today's merges", s: sections(3, 3, 3, -1) },
    { name: "a fractional count of today's merges", s: sections(3, 3, 3, 1.5) },
    { name: "a floor longer than the band", s: sections(3, 3, 3, 0, 4) },
    { name: "a negative floor", s: sections(3, 3, 3, 0, -1) },
    { name: "a fractional floor", s: sections(3, 3, 3, 0, 1.5) },
  ])("refuses $name", ({ s }) => {
    // Arrange / Act / Assert
    expect(() => allocateSectionLines(100, s)).toThrow(RangeError);
  });
});

describe("regionLines", () => {
  it("counts a folded repository's header as a line", () => {
    // Arrange
    const box = document.createElement("div");
    box.innerHTML = '<div class="repo folded"><div class="repo-head"></div><div class="rows"><div class="row"></div></div></div><div class="row"></div>';
    for (const el of box.querySelectorAll<HTMLElement>(".repo-head, .row")) el.getBoundingClientRect = () => rect(0, ROW);
    (box.querySelector(".repo .row") as HTMLElement).getBoundingClientRect = () => rect(0, 0);
    // Act / Assert
    expect(regionLines(box).map((el) => el.className)).toEqual(["repo-head", "row"]);
  });

  it("counts an empty subsection's header as a line", () => {
    // Arrange: an empty subsection draws its header alone.
    const box = document.createElement("div");
    box.innerHTML = '<div class="sb-subsection" data-empty=""><div class="sb-subsection-head"></div><div class="rows"></div></div><div class="row"></div>';
    for (const el of box.querySelectorAll<HTMLElement>(".sb-subsection-head, .row")) el.getBoundingClientRect = () => rect(0, ROW);
    // Act / Assert
    expect(regionLines(box).map((el) => el.className)).toEqual(["sb-subsection-head", "row"]);
  });

  it("counts a folded subsection's header as a line, and its backlog rows as none", () => {
    // Arrange: the stylesheet hides a collapsed subsection's rows and slot.
    const box = document.createElement("div");
    box.innerHTML = '<div class="sb-subsection folded"><div class="sb-subsection-head"></div><div class="rows"><div class="row"></div></div></div><div class="row"></div>';
    for (const el of box.querySelectorAll<HTMLElement>(".sb-subsection-head, .row")) el.getBoundingClientRect = () => rect(0, ROW);
    for (const el of box.querySelectorAll<HTMLElement>(".sb-subsection .row")) el.getBoundingClientRect = () => rect(0, 0);
    // Act / Assert
    expect(regionLines(box).map((el) => el.className)).toEqual(["sb-subsection-head", "row"]);
  });

  it("counts an expanded subsection's header as no line", () => {
    // Arrange
    const box = document.createElement("div");
    box.innerHTML = '<div class="sb-subsection"><div class="sb-subsection-head"></div><div class="rows"><div class="row"></div></div></div>';
    for (const el of box.querySelectorAll<HTMLElement>(".sb-subsection-head, .row")) el.getBoundingClientRect = () => rect(0, ROW);
    // Act / Assert
    expect(regionLines(box).map((el) => el.className)).toEqual(["row"]);
  });

  it("counts a merge queue's head card and each waiting merge as a line", () => {
    // Arrange
    const box = document.createElement("div");
    box.innerHTML = '<div class="repo"><div class="repo-head"></div><div class="rows sb-merge-queue"><div class="sb-mq-head"></div><div class="sb-mq-waiting"></div></div></div>';
    for (const el of box.querySelectorAll<HTMLElement>(".repo-head, .sb-mq-head, .sb-mq-waiting")) el.getBoundingClientRect = () => rect(0, ROW);
    // Act / Assert
    expect(regionLines(box).map((el) => el.className)).toEqual(["sb-mq-head", "sb-mq-waiting"]);
  });


  it("counts a merge off its queue as a line", () => {
    // Arrange
    const box = document.createElement("div");
    box.innerHTML = '<div class="repo"><div class="repo-head"></div><div class="rows sb-merge-queue"><div class="sb-mq-head"></div><div class="sb-mq-off-queue"></div></div></div>';
    for (const el of box.querySelectorAll<HTMLElement>(".repo-head, .sb-mq-head, .sb-mq-off-queue")) el.getBoundingClientRect = () => rect(0, ROW);
    // Act / Assert
    expect(regionLines(box).map((el) => el.className)).toEqual(["sb-mq-head", "sb-mq-off-queue"]);
  });

  it("counts a headless queue's glyph line as a line", () => {
    // Arrange
    const box = document.createElement("div");
    box.innerHTML =
      '<div class="repo"><div class="repo-head"></div><div class="rows sb-merge-queue"><div class="sb-mq-head-line sb-mq-control"></div><div class="sb-mq-waiting sb-mq-remediating"></div></div></div>';
    for (const el of box.querySelectorAll<HTMLElement>(".repo-head, .sb-mq-control, .sb-mq-waiting")) el.getBoundingClientRect = () => rect(0, ROW);
    // Act / Assert
    expect(regionLines(box).map((el) => el.className)).toEqual(["sb-mq-head-line sb-mq-control", "sb-mq-waiting sb-mq-remediating"]);
  });

  it.each([
    { name: "counts a folded Deploys group's header as a line", folded: true, want: ["merged-group-head", "row"] },
    { name: "counts an open Deploys group's header as no line", folded: false, want: ["row"] },
  ])("$name", ({ folded, want }) => {
    // Arrange: the row stays measured, so only the header's selection differs.
    const box = document.createElement("div");
    box.innerHTML = `<div class="merged-group${folded ? " folded" : ""}"><div class="merged-group-head"></div></div><div class="row"></div>`;
    for (const el of box.querySelectorAll<HTMLElement>(".merged-group-head, .row")) el.getBoundingClientRect = () => rect(0, ROW);
    // Act / Assert
    expect(regionLines(box).map((el) => el.className)).toEqual(want);
  });

  it("counts an open queued group's header as no line", () => {
    // Arrange
    const box = document.createElement("div");
    box.innerHTML = '<div class="merged-group"><div class="merged-group-head"></div><div class="rows"><div class="rows sb-merge-queue"><div class="sb-mq-head"></div></div></div></div>';
    for (const el of box.querySelectorAll<HTMLElement>(".merged-group-head, .sb-mq-head")) el.getBoundingClientRect = () => rect(0, ROW);
    // Act / Assert
    expect(regionLines(box).map((el) => el.className)).toEqual(["sb-mq-head"]);
  });

  it("counts an expanded repository's header as no line", () => {
    // Arrange
    const box = document.createElement("div");
    box.innerHTML = '<div class="repo"><div class="repo-head"></div><div class="rows"><div class="row"></div></div></div>';
    for (const el of box.querySelectorAll<HTMLElement>(".repo-head, .row")) el.getBoundingClientRect = () => rect(0, ROW);
    // Act / Assert
    expect(regionLines(box).map((el) => el.className)).toEqual(["row"]);
  });
});

describe("deploysFloorLines", () => {
  /** A folded group's header line, then a merged line per merged row, as a Recently Merged region draws them. */
  function deploysLines(merged: number): HTMLElement[] {
    const folded = document.createElement("div");
    folded.className = "merged-group folded";
    const head = document.createElement("div");
    head.className = "merged-group-head";
    folded.appendChild(head);
    const rows = Array.from({ length: merged }, () => {
      const ws = document.createElement("div");
      ws.setAttribute("data-merged-at", String(startOfToday() - 5));
      const line = document.createElement("div");
      line.className = "row";
      ws.appendChild(line);
      return line;
    });
    return [head, ...rows];
  }

  it.each([
    { name: "every line through the fifth merged row", merged: 8, want: 6 },
    { name: "every line through the last of fewer merged rows", merged: 3, want: 4 },
    { name: "no line while no merged row is drawn", merged: 0, want: 0 },
  ])("keeps $name", ({ merged, want }) => {
    // Arrange / Act
    const got = deploysFloorLines(deploysLines(merged));
    // Assert
    expect(got).toBe(want);
  });
});

describe("mergedTodayLines", () => {
  /** A region of merged lines landed at each instant of AT. */
  function mergedLines(at: Array<number | null>): HTMLElement[] {
    return at.map((atMs) => {
      const ws = document.createElement("div");
      if (atMs !== null) ws.setAttribute("data-merged-at", String(atMs));
      const line = document.createElement("div");
      line.className = "row";
      ws.appendChild(line);
      return line;
    });
  }

  it.each([
    { name: "every line through the last of today's", at: [startOfToday() + 5, startOfToday() - 5, startOfToday() + 1, startOfToday() - 9], want: 3 },
    { name: "no line when none landed today", at: [startOfToday() - 5, startOfToday() - 9], want: 0 },
    { name: "no line for a merge of tomorrow's date", at: [startOfTomorrow() + 5], want: 0 },
    { name: "every line when all landed today", at: [startOfToday() + 5, startOfToday() + 1], want: 2 },
  ])("reaches $name", ({ at, want }) => {
    // Arrange / Act
    const got = mergedTodayLines(mergedLines(at), NOW);
    // Assert
    expect(got).toBe(want);
  });

  it("refuses a queue's line, which the Recently Merged section never draws", () => {
    // Arrange: a waiting merge's line, which stands in the Merge Queue section.
    const queues = document.createElement("div");
    queues.className = MERGE_QUEUE_CLASS;
    const line = document.createElement("div");
    line.className = "sb-mq-waiting";
    queues.appendChild(line);
    // Act / Assert
    expect(() => mergedTodayLines([line, ...mergedLines([startOfToday() + 5])], NOW)).toThrow(/no merged instant/);
  });

  it("reaches a folded Recently Merged group's header", () => {
    // Arrange: a folded group draws no merged row, and its header is a line of its own.
    const group = document.createElement("div");
    group.className = "merged-group folded";
    const head = document.createElement("div");
    head.className = "merged-group-head";
    group.appendChild(head);
    // Act / Assert
    expect(mergedTodayLines([head], NOW)).toBe(1);
  });

  it("reads a nested family row's instant off the row it hangs under", () => {
    // Arrange
    const [line] = mergedLines([startOfToday() + 5]);
    const kid = document.createElement("div");
    kid.className = "row";
    line.parentElement?.appendChild(kid);
    // Act / Assert
    expect(mergedTodayLines([line, kid], NOW)).toBe(2);
  });

  it("refuses a line outside any stamped row", () => {
    // Arrange / Act / Assert
    expect(() => mergedTodayLines(mergedLines([null]), NOW)).toThrow(/no merged instant/);
  });

  it("logs a line outside any stamped row", async () => {
    // Arrange
    const capture = captureLogRecords();
    // Act
    expect(() => mergedTodayLines(mergedLines([startOfToday(), null]), NOW)).toThrow();
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit.unstamped");
    expect([record.level.case, record.context]).toMatchObject(["error", { line: 1, merged_at: null }]);
  });
});

describe("regionStops", () => {
  it("measures one stop per line and the whole region last", () => {
    // Arrange
    const { pane } = drawn({ backlog: 3 });
    layRegion(pane, "backlog-section");
    // Act
    const got = regionStops(region(pane, "backlog-section") as HTMLElement);
    // Assert
    expect(got).toEqual([0, 20, 40, 60]);
  });

  it("measures a scrolled region as an unscrolled one", () => {
    // Arrange
    const { pane } = drawn({ backlog: 3 });
    const rows = region(pane, "backlog-section") as HTMLElement;
    layRegion(pane, "backlog-section");
    rows.scrollTop = 25;
    // Act
    const got = regionStops(rows);
    // Assert
    expect(got).toEqual([0, 20, 40, 60]);
  });

  it("ends each stop on its line's bottom, a header above a line riding with it", () => {
    // Arrange — a 10px group header above the second line.
    const rows = document.createElement("div");
    for (const top of [0, 30]) {
      const line = document.createElement("div");
      line.className = "row";
      line.getBoundingClientRect = () => rect(top, ROW);
      rows.appendChild(line);
    }
    rows.getBoundingClientRect = () => rect(0, 50);
    Object.defineProperty(rows, "scrollHeight", { configurable: true, value: 50 });
    // Act / Assert
    expect(regionStops(rows)).toEqual([0, 20, 50]);
  });

  it("ends on the region's drawn height in fractional pixels, not its rounded scrollHeight", () => {
    // Arrange — a 14.5px region, whose scrollHeight the engine rounds to 15.
    const rows = document.createElement("div");
    const line = document.createElement("div");
    line.className = "row";
    line.getBoundingClientRect = () => rect(0, 14.5);
    rows.appendChild(line);
    rows.getBoundingClientRect = () => rect(0, 14.5);
    Object.defineProperty(rows, "scrollHeight", { configurable: true, value: 15 });
    // Act / Assert
    expect(regionStops(rows)).toEqual([0, 14.5]);
  });

  it("counts a line that draws no box as no line", () => {
    // Arrange — the middle line sits in a collapsed repository's group.
    const rows = document.createElement("div");
    for (const [top, height] of [[0, ROW], [0, 0], [20, ROW]]) {
      const line = document.createElement("div");
      line.className = "row";
      line.getBoundingClientRect = () => rect(top, height);
      rows.appendChild(line);
    }
    rows.getBoundingClientRect = () => rect(0, 40);
    Object.defineProperty(rows, "scrollHeight", { configurable: true, value: 40 });
    // Act / Assert
    expect(regionStops(rows)).toEqual([0, 20, 40]);
  });

  it("measures a region with no drawn line as no lines", () => {
    // Arrange
    const rows = document.createElement("div");
    // Act / Assert
    expect(regionStops(rows)).toEqual([0]);
  });
});

describe("paintBandMore", () => {
  /** A section around a rows region scrolled to TOP, CLIENT px tall over SCROLL px of rows. */
  function scrolled(top: number, client: number, scroll: number): HTMLElement {
    const section = document.createElement("div");
    const rows = document.createElement("div");
    section.appendChild(rows);
    rows.scrollTop = top;
    Object.defineProperty(rows, "clientHeight", { configurable: true, value: client });
    Object.defineProperty(rows, "scrollHeight", { configurable: true, value: scroll });
    return rows;
  }

  it.each([
    { name: "marks a viewport with rows below its edge", top: 0, client: 70, scroll: 200, want: true },
    { name: "clears a viewport scrolled to its end", top: 130, client: 70, scroll: 200, want: false },
    { name: "clears a viewport its rows do not fill", top: 0, client: 200, scroll: 200, want: false },
    { name: "clears a viewport half a pixel short of its end", top: 129.6, client: 70, scroll: 200, want: false },
  ])("$name", ({ top, client, scroll, want }) => {
    // Arrange
    const rows = scrolled(top, client, scroll);
    // Act
    paintBandMore(rows);
    // Assert
    expect(rows.parentElement?.hasAttribute(BAND_MORE_ATTRIBUTE)).toBe(want);
  });

  it("refuses a rows region that hangs in no section", () => {
    // Arrange / Act / Assert
    expect(() => paintBandMore(document.createElement("div"))).toThrow(/no section/);
  });

  it("logs a rows region that hangs in no section", async () => {
    // Arrange
    const capture = captureLogRecords();
    // Act
    expect(() => paintBandMore(document.createElement("div"))).toThrow();
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit.orphan-region");
    expect(record.level.case).toBe("error");
  });
});

describe("fitBands", () => {
  it("gives the Merge Queue section its lines first, the floor counting them above the merges", () => {
    // Arrange — room for twenty lines: a queue of two lines over ten older merges.
    const rail = drawn({ open: 30, queued: 2, merged: 10 });
    laidOut(rail, 500, 100);
    // Act
    const got = fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(got).toEqual({ open: 13, queue: 2, merged: 5, backlog: 0 });
  });

  it("claims room for every queue line as for today's merges", () => {
    // Arrange — room for twenty lines: a queue of four lines and no merge.
    const rail = drawn({ open: 30, queued: 4 });
    laidOut(rail, 500, 100);
    // Act
    const got = fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(got).toEqual({ open: 16, queue: 4, merged: 0, backlog: 0 });
  });

  it("logs the queue's lines beside the merges'", async () => {
    // Arrange
    const rail = drawn({ open: 30, queued: 2, merged: 10 });
    laidOut(rail, 500, 100);
    const capture = captureLogRecords("debug");
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit");
    expect(record.context).toMatchObject({ queue_total: 2, queue_shown: 2, merged_total: 10, merged_shown: 5 });
  });

  it("lengthens the Open section until the bands keep their six-line share", () => {
    // Arrange — room for twenty lines below 100px of other content; a
    // folded Deploys group is its header's one line.
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10, expanded: false });
    laidOut(rail, 500, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect([...maxHeights(rail.pane), heights(rail.pane)[2]]).toEqual(["280px", "", "", "100px"]);
  });

  it("keeps an open Deploys group's five rows, the Backlog the share's last line", () => {
    // Arrange — room for twenty lines below 100px of other content.
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10 });
    laidOut(rail, 500, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect([...maxHeights(rail.pane), heights(rail.pane)[2]]).toEqual(["280px", "100px", "", "20px"]);
  });

  it("takes an open Deploys group's five rows from the Open section once the Backlog has none", () => {
    // Arrange — room for twenty lines, nothing backlog.
    const rail = drawn({ open: 30, merged: 10 });
    laidOut(rail, 500, 100);
    // Act
    const got = fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(got).toEqual({ queue: 0, open: 15, merged: 5, backlog: 0 });
  });

  it("stretches the Backlog to the rail's foot through a line it cuts", () => {
    // Arrange — 410px of room: twenty whole lines and half of one more.
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10 });
    laidOut(rail, 510, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(heights(rail.pane)).toEqual(["", "", "30px"]);
  });

  it("states the whole lines a stretched band shows", () => {
    // Arrange — half a line of stretch.
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10 });
    laidOut(rail, 510, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(band(rail.pane, "backlog-section").getAttribute(BAND_LINES_ATTRIBUTE)).toBe("1");
  });

  it("stretches the Backlog to the rail's foot when every line fits", () => {
    // Arrange — 900px of room, 200px of lines.
    const rail = drawn({ open: 3, backlog: 3, merged: 4 });
    laidOut(rail, 1000, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect([...maxHeights(rail.pane), ...heights(rail.pane)]).toEqual(["", "", "", "", "", "760px"]);
  });

  it("lets a viewport an earlier fit capped go before measuring its lines", () => {
    // Arrange — Deploys left capped at one line by a shorter rail's fit, in a
    // rail that now holds every line: 900px of room, 200px of lines.
    const rail = drawn({ open: 3, backlog: 3, merged: 4 });
    laidOut(rail, 1000, 100);
    region(rail.pane, "merged-section")!.style.maxHeight = "20px";
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect([...maxHeights(rail.pane), ...heights(rail.pane)]).toEqual(["", "", "", "", "", "760px"]);
  });

  it("stretches no Deploys whose lines all show over a folded Backlog", () => {
    // Arrange
    const rail = drawn({ open: 3, backlog: 3, merged: 4, folded: { backlog: true } });
    laidOut(rail, 1000, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect([...heights(rail.pane), ...maxHeights(rail.pane)]).toEqual(["", "", "", "", "", ""]);
  });

  it("stretches no folded Deploys group over a folded Backlog", () => {
    // Arrange — the Open section capped, room for half a line more.
    const rail = drawn({ open: 30, backlog: 3, merged: 4, expanded: false, folded: { backlog: true } });
    laidOut(rail, 510, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(heights(rail.pane)[1]).toBe("");
  });

  it("stretches the Open section cutting a line when Deploys over a folded Backlog shows whole", () => {
    // Arrange — the Open section capped, room for half a line more.
    const rail = drawn({ open: 30, backlog: 3, merged: 4, expanded: false, folded: { backlog: true } });
    laidOut(rail, 510, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect([heights(rail.pane)[0], band(rail.pane, "open-section").hasAttribute(BAND_STRETCHED_ATTRIBUTE)]).toEqual(["390px", true]);
  });

  it("stretches Deploys cutting a line over a folded Backlog", () => {
    // Arrange — 410px of room: Deploys' older merges take what the Open section leaves.
    const rail = drawn({ open: 3, backlog: 3, merged: 30, folded: { backlog: true } });
    laidOut(rail, 510, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(heights(rail.pane)).toEqual(["", "350px", ""]);
  });

  it("stretches no Open section whose lines all show over folded bands", () => {
    // Arrange
    const rail = drawn({ open: 3, backlog: 3, merged: 4, folded: { backlog: true, merged: true } });
    laidOut(rail, 1000, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(heights(rail.pane)).toEqual(["", "", ""]);
  });

  it("lets go of a stretch once a band below unfolds", () => {
    // Arrange — fitted with the Backlog folded, Deploys stretched through a cut line.
    const rail = drawn({ open: 3, backlog: 3, merged: 50, folded: { backlog: true } });
    laidOut(rail, 1010, 100);
    fitBands(rail.scroller, rail.pane, NOW);
    band(rail.pane, "backlog-section").classList.remove("folded");
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(heights(rail.pane)[1]).toBe("");
  });

  it("measures a stretched band from its rows, not its stretch", () => {
    // Arrange — fitted once, stretched by half a line.
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10 });
    laidOut(rail, 510, 100);
    const first = fitBands(rail.scroller, rail.pane, NOW);
    // Act
    const second = fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect([second, heights(rail.pane)[2]]).toEqual([first, "30px"]);
  });

  it("marks only the lowest open section as reaching the rail's foot", () => {
    // Arrange
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10 });
    laidOut(rail, 510, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(SECTIONS.map((cls) => band(rail.pane, cls).hasAttribute(BAND_STRETCHED_ATTRIBUTE))).toEqual([false, false, true]);
  });

  it("marks a stretched band cutting a line with rows below its edge", () => {
    // Arrange — half a line of stretch.
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10 });
    laidOut(rail, 510, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(band(rail.pane, "backlog-section").hasAttribute(BAND_MORE_ATTRIBUTE)).toBe(true);
  });

  it("marks a capped Deploys band with rows below its edge", () => {
    // Arrange — Deploys capped at its share, the Backlog lowest.
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10 });
    laidOut(rail, 510, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    const merged = band(rail.pane, "merged-section");
    expect([merged.hasAttribute(BAND_STRETCHED_ATTRIBUTE), merged.hasAttribute(BAND_MORE_ATTRIBUTE)]).toEqual([false, true]);
  });

  it("marks a capped Open band with rows below its edge", () => {
    // Arrange — the Open section capped above the bands, the Backlog lowest.
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10 });
    laidOut(rail, 510, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    const open = band(rail.pane, "open-section");
    expect([open.hasAttribute(BAND_STRETCHED_ATTRIBUTE), open.hasAttribute(BAND_MORE_ATTRIBUTE)]).toEqual([false, true]);
  });

  it("leaves a stretched band whose rows all show unmarked", () => {
    // Arrange
    const rail = drawn({ open: 3, backlog: 3, merged: 4 });
    laidOut(rail, 1000, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(band(rail.pane, "backlog-section").hasAttribute(BAND_MORE_ATTRIBUTE)).toBe(false);
  });

  it("clears the foot mark from a band that is no longer lowest", () => {
    // Arrange — fitted with the Backlog folded, Deploys lowest and cutting a line.
    const rail = drawn({ open: 3, backlog: 3, merged: 50, folded: { backlog: true } });
    laidOut(rail, 1010, 100);
    fitBands(rail.scroller, rail.pane, NOW);
    band(rail.pane, "backlog-section").classList.remove("folded");
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(band(rail.pane, "merged-section").hasAttribute(BAND_STRETCHED_ATTRIBUTE)).toBe(false);
  });

  it("stretches nothing in a rail shorter than the headers", () => {
    // Arrange — the other content alone overflows the rail.
    const rail = drawn({ open: 3, backlog: 3, merged: 4 });
    laidOut(rail, 50, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(heights(rail.pane)).toEqual(["", "", "0px"]);
  });

  it("states the lines each section shows", () => {
    // Arrange — room for twenty lines, one merge today.
    const rail = drawn({ open: 30, backlog: 10, merged: 5, today: 1 });
    laidOut(rail, 500, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(SECTIONS.map((cls) => band(rail.pane, cls).getAttribute(BAND_LINES_ATTRIBUTE))).toEqual(["14", "5", "1"]);
  });

  it("gives a folded Deploys group only its header's line while the Open section scrolls", () => {
    // Arrange — room for twenty lines, no merge today.
    const rail = drawn({ open: 30, backlog: 2, merged: 10, expanded: false });
    laidOut(rail, 500, 100);
    // Act
    const got = fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(got).toEqual({ queue: 0, open: 17, backlog: 2, merged: 1 });
  });

  it("leaves every section uncapped when every line fits", () => {
    // Arrange
    const rail = drawn({ open: 3, backlog: 3, merged: 4 });
    laidOut(rail, 1000, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(maxHeights(rail.pane)).toEqual(["", "", ""]);
  });

  it("gives a folded band's share to the other band", () => {
    // Arrange — room for ten lines, the Backlog folded.
    const rail = drawn({ open: 5, backlog: 10, merged: 20, today: 20, folded: { backlog: true } });
    laidOut(rail, 300, 100);
    // Act
    const got = fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(got).toEqual({ queue: 0, open: 4, backlog: 0, merged: 6 });
  });

  it("re-fits a capped section from its whole content", () => {
    // Arrange — fitted short, then the rail grows to hold everything.
    const rail = drawn({ open: 10, backlog: 10, merged: 10 });
    laidOut(rail, 180, 100);
    fitBands(rail.scroller, rail.pane, NOW);
    railHeight(rail.scroller, 1000);
    // Act
    const got = fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(got).toEqual({ queue: 0, open: 10, backlog: 10, merged: 10 });
  });

  it("keeps the daemon's count on a scrolling band", () => {
    // Arrange
    const rail = drawn({ open: 10, backlog: 10, merged: 10 });
    laidOut(rail, 180, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(band(rail.pane, "backlog-section").querySelector("[data-section-count]")?.textContent).toBe("(10)");
  });

  it("leaves a pane that is not laid out as drawn", () => {
    // Arrange — the other grouping's pane: nothing measures.
    const rail = drawn({ open: 10, backlog: 10, merged: 10 });
    laidOut(rail, 0, 0);
    // Act
    const got = fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect([got, ...maxHeights(rail.pane)]).toEqual([null, "", "", ""]);
  });

  it("fits nothing when no section is open", () => {
    // Arrange
    const rail = drawn({ open: 3, backlog: 3, merged: 3, folded: { open: true, backlog: true, merged: true } });
    laidOut(rail, 300, 100);
    // Act / Assert
    expect(fitBands(rail.scroller, rail.pane, NOW)).toBeNull();
  });

  it.each([
    { name: "band", cls: "merged-section" as const },
    { name: "Open section", cls: "open-section" as const },
  ])("refuses a $name drawn without its rows region", ({ cls }) => {
    // Arrange
    const rail = drawn({ open: 3, backlog: 3, merged: 3 });
    laidOut(rail, 300, 100);
    region(rail.pane, cls)?.remove();
    // Act / Assert
    expect(() => fitBands(rail.scroller, rail.pane, NOW)).toThrow(/rows region/);
  });

  it("measures fractional room, unrounded", () => {
    // Arrange — 119.5px of room is short of six lines of 20px; rounded up it would hold them.
    const rail = drawn({ merged: 6, folded: { backlog: true } });
    laidOut(rail, 219.5, 100);
    // Act
    const got = fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(got).toEqual({ queue: 0, open: 0, backlog: 0, merged: 5 });
  });

  it("takes the rail's drawn borders and padding out of the room", () => {
    // Arrange — a 240px rail framed by 10px of border and 30px of padding leaves 100px past 100px of other content.
    const rail = drawn({ merged: 6, folded: { backlog: true } });
    laidOut(rail, 240, 100);
    rail.scroller.style.border = "5px solid";
    rail.scroller.style.padding = "10px 0 20px";
    // Act
    const got = fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(got).toEqual({ queue: 0, open: 0, backlog: 0, merged: 5 });
  });

  it("refuses a rail whose border is not in px", () => {
    // Arrange
    const rail = drawn({ merged: 6, folded: { backlog: true } });
    laidOut(rail, 220, 100);
    rail.scroller.style.borderTopWidth = "medium";
    // Act / Assert
    expect(() => fitBands(rail.scroller, rail.pane, NOW)).toThrow(/is not in px/);
  });

  it("logs a rail whose border is not in px", async () => {
    // Arrange
    const capture = captureLogRecords();
    const rail = drawn({ merged: 6, folded: { backlog: true } });
    laidOut(rail, 220, 100);
    rail.scroller.style.borderTopWidth = "medium";
    // Act
    expect(() => fitBands(rail.scroller, rail.pane, NOW)).toThrow();
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit.unmeasurable");
    expect([record.level.case, record.context]).toMatchObject(["error", { property: "borderTopWidth", value: "medium" }]);
  });

  it("leaves the sections unsized when the rail's border is not in px", () => {
    // Arrange
    const rail = drawn({ merged: 6, folded: { backlog: true } });
    laidOut(rail, 220, 100);
    rail.scroller.style.borderTopWidth = "medium";
    // Act
    expect(() => fitBands(rail.scroller, rail.pane, NOW)).toThrow();
    // Assert
    expect([maxHeight(rail.pane, "merged-section"), band(rail.pane, "merged-section").hasAttribute(BAND_LINES_ATTRIBUTE)]).toEqual(["", false]);
  });

  it("refuses a fit that moves its own room", () => {
    // Arrange — the pane's other content grows a pixel whenever Deploys is capped.
    const rail = drawn({ merged: 10, folded: { backlog: true } });
    laidOut(rail, 200, () => ((region(rail.pane, "merged-section") as HTMLElement).style.height === "" ? 100 : 101));
    // Act / Assert
    expect(() => fitBands(rail.scroller, rail.pane, NOW)).toThrow(/moved the room/);
  });

  it("logs a fit that moves its own room", async () => {
    // Arrange
    const capture = captureLogRecords();
    const rail = drawn({ merged: 10, folded: { backlog: true } });
    laidOut(rail, 200, () => ((region(rail.pane, "merged-section") as HTMLElement).style.height === "" ? 100 : 101));
    // Act
    expect(() => fitBands(rail.scroller, rail.pane, NOW)).toThrow();
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit.unsettled");
    expect([record.level.case, record.context]).toMatchObject([
      "error",
      { room: 100, fitted_room: 99, merged_total: 10, merged_today: 0, merged_shown: 5 },
    ]);
  });

  it("logs a band drawn without its rows region", async () => {
    // Arrange
    const capture = captureLogRecords();
    const rail = drawn({ backlog: 3, merged: 3 });
    laidOut(rail, 300, 100);
    region(rail.pane, "merged-section")?.remove();
    // Act
    expect(() => fitBands(rail.scroller, rail.pane, NOW)).toThrow();
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit.malformed");
    expect([record.level.case, record.context]).toMatchObject(["error", { band: "merged-section" }]);
  });
});

describe("installBandFit", () => {
  it("re-fits when the rail is resized", () => {
    // Arrange — fitted out of room.
    const rail = drawn({ open: 10, backlog: 10, merged: 10 });
    laidOut(rail, 180, 100);
    const fit = installBandFit(rail.scroller, fakeTicker());
    fit.refit();
    // Act — the rail grows to hold everything.
    railHeight(rail.scroller, 1000);
    fireResize(rail.scroller);
    // Assert
    expect(maxHeights(rail.pane)).toEqual(["", "", ""]);
    fit.dispose();
  });

  it("keeps a stretched section's scroll across a re-fit that lets it shrink to its rows", async () => {
    // Arrange — the Backlog, the lowest, stretched to six of its ten
    // lines, scrolled three lines down. Its scroll clamps to whatever height it
    // lays out at, and keeps the clamp, as the engine does.
    const capture = captureLogRecords("debug");
    const rail = drawn({ open: 10, backlog: 10, merged: 10 });
    laidOut(rail, 300, 100);
    const fit = installBandFit(rail.scroller, fakeTicker());
    fit.refit();
    const rows = region(rail.pane, "backlog-section") as HTMLElement;
    let top = 0;
    const max = (): number => Math.max(0, rows.scrollHeight - rows.clientHeight);
    Object.defineProperty(rows, "scrollTop", {
      configurable: true,
      get: () => (top = Math.min(top, max())),
      set: (v: number) => {
        top = Math.max(0, Math.min(v, max()));
      },
    });
    rows.scrollTop = 3 * ROW;
    // Act
    fireResize(rail.scroller);
    // Assert
    expect(rows.scrollTop).toBe(3 * ROW);
    const record = await forwardedRecord(capture, "sidebar.band-fit.scroll-kept");
    expect(record.context).toMatchObject({ fitted_at: 0, kept: 3 * ROW, to: 3 * ROW });
    fit.dispose();
  });

  it("leaves a section's scroll alone when the fit did not move it", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const rail = drawn({ open: 10, backlog: 10, merged: 10 });
    laidOut(rail, 300, 100);
    const fit = installBandFit(rail.scroller, fakeTicker());
    // Act
    fit.refit();
    // Assert
    const records = await forwardedRecords(capture);
    expect(records.filter((r) => r.operation === "sidebar.band-fit.scroll-kept")).toEqual([]);
    fit.dispose();
  });

  it("tells ON_RESIZED after the fit a resize provoked, with the sections already fitted", () => {
    // Arrange — fitted out of room.
    const rail = drawn({ open: 10, backlog: 10, merged: 10 });
    laidOut(rail, 180, 100);
    const seen: string[][] = [];
    const fit = installBandFit(rail.scroller, fakeTicker(), { onResized: () => seen.push(maxHeights(rail.pane)) });
    fit.refit();
    // Act — the rail grows to hold everything.
    railHeight(rail.scroller, 1000);
    fireResize(rail.scroller);
    // Assert
    expect(seen).toEqual([["", "", ""]]);
    fit.dispose();
  });

  it("does not tell ON_RESIZED for a draw's own refit", () => {
    // Arrange
    const rail = drawn({ open: 10, backlog: 10, merged: 10 });
    laidOut(rail, 180, 100);
    let told = 0;
    const fit = installBandFit(rail.scroller, fakeTicker(), {
      onResized: () => {
        told += 1;
      },
    });
    // Act
    fit.refit();
    // Assert
    expect(told).toBe(0);
    fit.dispose();
  });

  it("re-fits when a pane changes size", () => {
    // Arrange — fitted out of room.
    const rail = drawn({ open: 10, backlog: 10, merged: 10 });
    laidOut(rail, 500, 400);
    const fit = installBandFit(rail.scroller, fakeTicker());
    fit.refit();
    // Act — the pane's other content shrinks, freeing room for everything.
    laidOut(rail, 700, 50);
    fireResize(rail.pane);
    // Assert
    expect(maxHeights(rail.pane)).toEqual(["", "", ""]);
    fit.dispose();
  });

  it("re-fits when a box inside a capped section changes size", () => {
    // Arrange — fitted out of room.
    const rail = drawn({ open: 10, backlog: 10, merged: 10 });
    laidOut(rail, 500, 400);
    const fit = installBandFit(rail.scroller, fakeTicker());
    fit.refit();
    const repo = region(rail.pane, "open-section")?.firstElementChild as HTMLElement;
    // Act — the room grows while the Open section's repository resizes inside its capped viewport.
    laidOut(rail, 700, 50);
    fireResize(repo);
    // Assert
    expect(maxHeights(rail.pane)).toEqual(["", "", ""]);
    fit.dispose();
  });

  it("re-fits when the local date turns over", () => {
    // Arrange — six merges today hold the whole share past the five-row
    // floor; tomorrow only the floor holds.
    const ticker = fakeTicker();
    const rail = drawn({ open: 30, merged: 8, today: 6 });
    laidOut(rail, 500, 100);
    const fit = installBandFit(rail.scroller, ticker);
    fit.refit();
    // Act
    ticker.tick(startOfTomorrow() + 1);
    // Assert
    expect(band(rail.pane, "merged-section").getAttribute(BAND_LINES_ATTRIBUTE)).toBe("5");
    fit.dispose();
  });

  it("leaves the fit alone on a tick of the same date", () => {
    // Arrange
    const ticker = fakeTicker();
    const rail = drawn({ open: 30, backlog: 10, merged: 1, today: 1 });
    laidOut(rail, 500, 100);
    const fit = installBandFit(rail.scroller, ticker);
    fit.refit();
    railHeight(rail.scroller, 1000);
    // Act
    ticker.tick(NOW + 1);
    // Assert
    expect(maxHeight(rail.pane, "open-section")).toBe("280px");
    fit.dispose();
  });

  it("repaints a section's foot mark when its rows scroll to their end", () => {
    // Arrange — fitted with a line cut at the foot.
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10 });
    laidOut(rail, 510, 100);
    const fit = installBandFit(rail.scroller, fakeTicker());
    fit.refit();
    const rows = region(rail.pane, "merged-section") as HTMLElement;
    // Act
    rows.scrollTop = 200;
    rows.dispatchEvent(new Event("scroll"));
    // Assert
    expect(band(rail.pane, "merged-section").hasAttribute(BAND_MORE_ATTRIBUTE)).toBe(false);
    fit.dispose();
  });

  it("stops repainting the foot mark once disposed", () => {
    // Arrange
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10 });
    laidOut(rail, 510, 100);
    const fit = installBandFit(rail.scroller, fakeTicker());
    fit.refit();
    fit.dispose();
    const rows = region(rail.pane, "merged-section") as HTMLElement;
    // Act
    rows.scrollTop = 200;
    rows.dispatchEvent(new Event("scroll"));
    // Assert
    expect(band(rail.pane, "merged-section").hasAttribute(BAND_MORE_ATTRIBUTE)).toBe(true);
  });

  it("stops listening to the ticker once disposed", () => {
    // Arrange
    const ticker = fakeTicker();
    const rail = drawn({ open: 3 });
    const fit = installBandFit(rail.scroller, ticker);
    // Act
    fit.dispose();
    // Assert
    expect(ticker.subscribers()).toBe(0);
  });
});

describe("sectionRegions", () => {
  /** A section of class CLS holding a rows region of class REGION. */
  const section = (cls: string, region: string): HTMLElement => {
    const el = document.createElement("div");
    el.className = cls;
    const rows = document.createElement("div");
    rows.className = region;
    el.appendChild(rows);
    return el;
  };

  it("names each section's rows region by its section's class and its place among them", () => {
    // Arrange
    const root = document.createElement("div");
    root.append(section("open-section", "sb-sections"), section("merged-section", "rows"), section("backlog-section", "rows"), section("backlog-section", "rows"));
    // Act
    const names = sectionRegions(root).map((r) => r.name);
    // Assert
    expect(names).toEqual(["open-section#0", "merged-section#0", "backlog-section#0", "backlog-section#1"]);
  });

  it("finds exactly the regions REGION_SELECTOR matches, so the fit and the keeper see the same viewports", () => {
    // Arrange
    const root = document.createElement("div");
    root.append(section("open-section", "sb-sections"), section("merged-section", "rows"), section("open-section", "rows"));
    // Act
    const found = sectionRegions(root).map((r) => r.region);
    // Assert
    expect(found).toEqual([...root.querySelectorAll(REGION_SELECTOR)]);
  });
});

describe("sizeSectionLines", () => {
  /** Every section's stops, ROW px a line. */
  const all = (o: number, q: number, m: number, h: number) => ({ open: stops(o), queue: stops(q), merged: stops(m), backlog: stops(h) });
  const FITTED = { open: 14, queue: 3, merged: 0, backlog: 3 };

  it.each([
    {
      name: "a sized Merge Queue section its lines, the Open section the rest",
      room: 20 * ROW,
      s: all(40, 10, 10, 10),
      sizes: { queue: 5, merged: null, backlog: null },
      fitted: FITTED,
      want: { open: 12, queue: 5, merged: 0, backlog: 3 },
    },
    {
      name: "a section sized beyond its lines every line it holds",
      room: 20 * ROW,
      s: all(40, 0, 0, 4),
      sizes: { queue: null, merged: null, backlog: 50 },
      fitted: { open: 16, queue: 0, merged: 0, backlog: 4 },
      want: { open: 16, queue: 0, merged: 0, backlog: 4 },
    },
    {
      name: "a section sized to none its header alone",
      room: 20 * ROW,
      s: all(40, 0, 10, 10),
      sizes: { queue: null, merged: 0, backlog: null },
      fitted: { open: 14, queue: 0, merged: 3, backlog: 3 },
      want: { open: 17, queue: 0, merged: 0, backlog: 3 },
    },
    {
      name: "a short rail's unsized band shrunk before the sized one",
      room: 5 * ROW,
      s: all(10, 10, 0, 10),
      sizes: { queue: 4, merged: null, backlog: null },
      fitted: { open: 0, queue: 2, merged: 0, backlog: 3 },
      want: { open: 0, queue: 4, merged: 0, backlog: 1 },
    },
    {
      name: "a rail too short for the sized bands shrinking the lowest first",
      room: 3 * ROW,
      s: all(10, 10, 0, 10),
      sizes: { queue: 2, merged: null, backlog: 4 },
      fitted: { open: 0, queue: 2, merged: 0, backlog: 1 },
      want: { open: 0, queue: 2, merged: 0, backlog: 1 },
    },
    {
      name: "the room a whole Open section leaves to the unsized bands",
      room: 20 * ROW,
      s: all(3, 10, 30, 2),
      sizes: { queue: 2, merged: null, backlog: null },
      fitted: { open: 3, queue: 10, merged: 1, backlog: 2 },
      want: { open: 3, queue: 2, merged: 13, backlog: 2 },
    },
  ])("allocates $name", ({ room, s, sizes, fitted, want }) => {
    // Arrange / Act
    const got = sizeSectionLines(room, s, sizes, fitted);
    // Assert
    expect(got).toEqual(want);
  });

  it.each([
    { name: "a negative size", sizes: { queue: -1, merged: null, backlog: null }, s: all(3, 3, 3, 3) },
    { name: "a fractional size", sizes: { queue: null, merged: 1.5, backlog: null }, s: all(3, 3, 3, 3) },
    { name: "stops not starting at zero", sizes: { queue: 1, merged: null, backlog: null }, s: { ...all(3, 3, 3, 3), queue: [5, 20] } },
  ])("refuses $name", ({ sizes, s }) => {
    // Arrange / Act / Assert
    expect(() => sizeSectionLines(100, s, sizes, { open: 0, queue: 0, merged: 0, backlog: 0 })).toThrow(RangeError);
  });
});

describe("bandSize", () => {
  it("reads a fitted section as null", () => {
    // Arrange
    const section = document.createElement("div");
    // Act / Assert
    expect(bandSize(section)).toBeNull();
  });

  it("reads the lines a sized section states", () => {
    // Arrange
    const section = document.createElement("div");
    section.setAttribute(BAND_SIZED_ATTRIBUTE, "7");
    // Act / Assert
    expect(bandSize(section)).toBe(7);
  });

  it("refuses a stated size that is no line count", () => {
    // Arrange
    const section = document.createElement("div");
    section.setAttribute(BAND_SIZED_ATTRIBUTE, "two");
    // Act / Assert
    expect(() => bandSize(section)).toThrow(RangeError);
  });

  it("logs a stated size that is no line count", async () => {
    // Arrange
    const section = document.createElement("div");
    section.className = "backlog-section";
    section.setAttribute(BAND_SIZED_ATTRIBUTE, "-3");
    const capture = captureLogRecords("error");
    // Act
    expect(() => bandSize(section)).toThrow(RangeError);
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit.malformed-size");
    expect(record.context).toMatchObject({ band: "backlog-section", sized: "-3" });
  });
});

describe("fitBands with a sized band", () => {
  it("gives a sized the Backlog its lines and the Open section the rest", () => {
    // Arrange — room for twenty lines; a folded Deploys group is one line.
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10, expanded: false });
    band(rail.pane, "backlog-section").setAttribute(BAND_SIZED_ATTRIBUTE, "8");
    laidOut(rail, 500, 100);
    // Act
    const got = fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(got).toEqual({ queue: 0, open: 11, merged: 1, backlog: 8 });
  });

  it("logs the sizes it fitted by", async () => {
    // Arrange
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10, expanded: false });
    band(rail.pane, "backlog-section").setAttribute(BAND_SIZED_ATTRIBUTE, "8");
    laidOut(rail, 500, 100);
    const capture = captureLogRecords("debug");
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit");
    expect(record.context).toMatchObject({ queue_sized: null, merged_sized: null, backlog_sized: 8 });
  });

  it("keeps a fit that drew other lines than the last one in the log", async () => {
    // Arrange
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10, expanded: false });
    laidOut(rail, 500, 100);
    const capture = captureLogRecords("info");
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit");
    expect(record.context).toMatchObject({ drawn: "14/0/1/5", open_shown: 14 });
  });

  it("keeps a fit that drew the same lines as the last one out of the info log", async () => {
    // Arrange
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10, expanded: false });
    laidOut(rail, 500, 100);
    fitBands(rail.scroller, rail.pane, NOW);
    const capture = captureLogRecords("info");
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    expect(await forwardedRecords(capture)).toEqual([]);
  });

  it("records what it measured of each section for a drag of its rule", () => {
    // Arrange
    const rail = drawn({ open: 30, backlog: 10, merged: 10, today: 10, expanded: false });
    laidOut(rail, 500, 100);
    // Act
    fitBands(rail.scroller, rail.pane, NOW);
    // Assert
    const backlog = fittedSection(band(rail.pane, "backlog-section"));
    expect([backlog?.lines, backlog?.stops.length]).toEqual([5, 11]);
  });

  it("has measured nothing of a section never fitted", () => {
    // Arrange
    const rail = drawn({ open: 3, backlog: 3 });
    // Act / Assert
    expect(fittedSection(band(rail.pane, "backlog-section"))).toBeNull();
  });
});
