// @vitest-environment jsdom
/**
 * THE SECTION FIT (owner requests, 2026-10-11, 2026-10-18 and 2026-10-27;
 * owner ruling A6): the rail draws the section shown (Open, Recently Merged
 * or Backlog), a repository's merge queue being a space of the Open section.
 * The rail never scrolls. Once it is out of room, the section shown scrolls
 * the rest and reaches the rail's foot, its cut line fading out. jsdom lays nothing out,
 * so `laidOut` states the geometry the engine would give: a rail SCROLLER px
 * tall, a pane whose content other than the sections' rows regions is OTHERS
 * px, and lines of ROW px each.
 */
import { describe, expect, it } from "vitest";
import { drawWorkspaceRoster } from "../../src/sidebar/roster.js";
import {
  BAND_LINES_ATTRIBUTE,
  BAND_MORE_ATTRIBUTE,
  BAND_STRETCHED_ATTRIBUTE,
  allocateLines,
  fitBands,
  installBandFit,
  paintBandMore,
  regionLines,
  regionStops,
  REGION_SELECTOR,
  sectionRegions,
  BAND_SIZED_ATTRIBUTE,
  bandSize,
  fittedSection,
} from "../../src/sidebar/band-fit.js";
import { captureLogRecords, forwardedRecord, forwardedRecords } from "../log-capture.js";
import { fireResize } from "../resize-observer.js";
import {
  NOW,
  backlogSection,
  mergedSection,
  repoSection,
  roster,
  row,
  sidebarContext,
} from "./harness.js";
import { boxRect } from "../dom-rect.js";

const ROW = 20;

/** The stops of a section of N lines, ROW px each. */
function stops(n: number): number[] {
  return Array.from({ length: n + 1 }, (_, i) => i * ROW);
}

/** The section shown, by the section menu's arm. */
type Shown = "open" | "recentlyMerged" | "backlog";

/** Each section's class and its rows region's selector. */
const REGIONS = {
  "open-section": ":scope > .sb-sections",
  "merged-section": ":scope > .rows",
  "backlog-section": ":scope > .rows",
} as const;

type SectionClass = keyof typeof REGIONS;

/** The class of the section SHOWN. */
const MAIN_CLASS: Record<Shown, SectionClass> = {
  open: "open-section",
  recentlyMerged: "merged-section",
  backlog: "backlog-section",
};

/** What a rail is drawn with: the section shown and its rows. */
interface Drawing {
  shown?: Shown;
  /** The rows of the section shown. */
  rows?: number;
}

/** A rail drawn as production draws it: the section shown. */
function drawn({ shown = "open", rows = 0 }: Drawing): { scroller: HTMLElement; pane: HTMLElement } {
  const ids = (prefix: string): string[] => Array.from({ length: rows }, (_, i) => `${prefix}-${i}`);
  const merged = (id: string) => row({ id, finished: true, status: { case: "merged", value: {} }, when: { case: "merged", value: { atMs: BigInt(NOW) } } });
  const scroller = document.createElement("div");
  scroller.className = "sb-scroll";
  scroller.appendChild(
    drawWorkspaceRoster(
      roster({
        shown,
        repos: shown === "open" && rows > 0 ? [repoSection({ id: "alpha", rows: ids("o").map((id) => row({ id })) })] : [],
        merged: mergedSection(shown === "recentlyMerged" ? ids("m").map(merged) : [], false),
        backlog: backlogSection(shown === "backlog" ? ids("h").map((id) => row({ id })) : []),
      }),
      sidebarContext(),
    ),
  );
  document.body.replaceChildren(scroller);
  return { scroller, pane: scroller.querySelector(".sb-pane") as HTMLElement };
}

/** A DOMRect at TOP, HEIGHT tall. */
function rect(top: number, height: number): DOMRect {
  return boxRect({ top, height });
}

/** PANE's section of CLS's rows region. */
function region(pane: HTMLElement, cls: SectionClass): HTMLElement | null {
  return pane.querySelector(`:scope > .${cls}`)?.querySelector<HTMLElement>(REGIONS[cls]) ?? null;
}

/**
 * Lay one section's rows region out: its lines ROW px each, as tall as its
 * height says, else capped by its max-height. A folded section draws no rows.
 */
function layRegion(pane: HTMLElement, cls: SectionClass): void {
  const section = pane.querySelector<HTMLElement>(`:scope > .${cls}`);
  const rows = region(pane, cls);
  if (section === null || rows === null) return;
  const lines = [...rows.querySelectorAll<HTMLElement>(".row")];
  const full = lines.length * ROW;
  const height = (): number => {
    if (section.classList.contains("folded")) return 0;
    if (rows.style.height !== "") return Number.parseFloat(rows.style.height);
    return rows.style.maxHeight === "" ? full : Number.parseFloat(rows.style.maxHeight);
  };
  rows.getBoundingClientRect = () => rect(0, height());
  lines.forEach((line, i) => {
    line.getBoundingClientRect = () => rect(i * ROW - rows.scrollTop, section.classList.contains("folded") ? 0 : ROW);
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

/** Every section the fit may lay out. */
const LAID_OUT = Object.keys(REGIONS) as SectionClass[];

/**
 * State the layout: the rail's height and the pane's other content. OTHERS
 * may read the sections' drawn heights, for a layout whose other content
 * moves with the fit.
 */
function laidOut({ scroller, pane }: { scroller: HTMLElement; pane: HTMLElement }, rail: number, others: number | (() => number)): void {
  for (const cls of LAID_OUT) layRegion(pane, cls);
  railHeight(scroller, rail);
  const other = typeof others === "number" ? () => others : others;
  pane.getBoundingClientRect = () => rect(0, other() + LAID_OUT.reduce((sum, cls) => sum + regionHeight(pane, cls), 0));
}

/** A section's box in PANE. */
function band(pane: HTMLElement, cls: SectionClass): HTMLElement {
  return pane.querySelector(`:scope > .${cls}`) as HTMLElement;
}

/** A section's region max-height and height, as the fit wrote them. */
function sized(pane: HTMLElement, cls: SectionClass): [string, string] {
  const rows = region(pane, cls) as HTMLElement;
  return [rows.style.maxHeight, rows.style.height];
}

describe("allocateLines", () => {
  it("shows every line of the section when it fits", () => {
    expect(allocateLines(400, stops(10))).toEqual({ main: 10 });
  });

  it("lengthens the section shown to the lines the room holds", () => {
    expect(allocateLines(400, stops(30))).toEqual({ main: 20 });
  });

  it("shows the section shown nothing in a rail too short for a line", () => {
    expect(allocateLines(10, stops(30))).toEqual({ main: 0 });
  });

  it.each([
    { name: "stops that do not start at 0", main: [10, 20] },
    { name: "stops that shrink", main: [0, 20, 10] },
    { name: "no stops", main: [] },
  ])("refuses $name", ({ main }) => {
    expect(() => allocateLines(100, main)).toThrow(RangeError);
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

  it("counts a folded subsection's header as a line, and its hidden rows as none", () => {
    // Arrange: the stylesheet hides a collapsed subsection's rows.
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

  it.each([
    { name: "counts a folded repository group's header as a line", folded: true, want: ["merged-group-head", "row"] },
    { name: "counts an open repository group's header as no line", folded: false, want: ["row"] },
  ])("$name", ({ folded, want }) => {
    // Arrange: the row stays measured, so only the header's selection differs.
    const box = document.createElement("div");
    box.innerHTML = `<div class="merged-group${folded ? " folded" : ""}"><div class="merged-group-head"></div></div><div class="row"></div>`;
    for (const el of box.querySelectorAll<HTMLElement>(".merged-group-head, .row")) el.getBoundingClientRect = () => rect(0, ROW);
    // Act / Assert
    expect(regionLines(box).map((el) => el.className)).toEqual(want);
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

describe("regionStops", () => {
  it("measures one stop per line and the whole region last", () => {
    // Arrange
    const { pane } = drawn({ shown: "backlog", rows: 3 });
    layRegion(pane, "backlog-section");
    // Act / Assert
    expect(regionStops(region(pane, "backlog-section") as HTMLElement)).toEqual([0, 20, 40, 60]);
  });

  it("measures a scrolled region as an unscrolled one", () => {
    // Arrange
    const { pane } = drawn({ shown: "backlog", rows: 3 });
    const rows = region(pane, "backlog-section") as HTMLElement;
    layRegion(pane, "backlog-section");
    rows.scrollTop = 25;
    // Act / Assert
    expect(regionStops(rows)).toEqual([0, 20, 40, 60]);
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
    expect(regionStops(document.createElement("div"))).toEqual([0]);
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
  it.each(["open", "recentlyMerged", "backlog"] as const)("gives the %s section shown the room the rail leaves", (shown) => {
    // Arrange — room for twenty lines.
    const rail = drawn({ shown, rows: 30 });
    laidOut(rail, 500, 100);
    // Act
    const got = fitBands(rail.scroller, rail.pane);
    // Assert
    expect([got, sized(rail.pane, MAIN_CLASS[shown])[1]]).toEqual([{ main: 20 }, "400px"]);
  });

  it("states the lines the section shown shows on its box", () => {
    // Arrange
    const rail = drawn({ rows: 30 });
    laidOut(rail, 500, 100);
    // Act
    fitBands(rail.scroller, rail.pane);
    // Assert
    expect(band(rail.pane, "open-section").getAttribute(BAND_LINES_ATTRIBUTE)).toBe("20");
  });

  it("leaves the section uncapped when every line fits", () => {
    // Arrange
    const rail = drawn({ rows: 3 });
    laidOut(rail, 500, 100);
    // Act
    const got = fitBands(rail.scroller, rail.pane);
    // Assert
    expect([got, sized(rail.pane, "open-section")[0]]).toEqual([{ main: 3 }, ""]);
  });

  it("stretches the section shown to the rail's foot past its lines", () => {
    // Arrange — 405px of room: twenty lines and 5px over.
    const rail = drawn({ rows: 30 });
    laidOut(rail, 505, 100);
    // Act
    fitBands(rail.scroller, rail.pane);
    // Assert
    expect([sized(rail.pane, "open-section")[1], band(rail.pane, "open-section").hasAttribute(BAND_STRETCHED_ATTRIBUTE)]).toEqual(["405px", true]);
  });

  it("stretches the section shown to the rail's foot when every line fits", () => {
    // Arrange
    const rail = drawn({ rows: 3 });
    laidOut(rail, 500, 100);
    // Act
    fitBands(rail.scroller, rail.pane);
    // Assert
    expect([sized(rail.pane, "open-section")[1], band(rail.pane, "open-section").hasAttribute(BAND_STRETCHED_ATTRIBUTE)]).toEqual(["400px", true]);
  });

  it("marks a capped section shown with rows below its edge", () => {
    // Arrange
    const rail = drawn({ rows: 30 });
    laidOut(rail, 500, 100);
    // Act
    fitBands(rail.scroller, rail.pane);
    // Assert
    expect(band(rail.pane, "open-section").hasAttribute(BAND_MORE_ATTRIBUTE)).toBe(true);
  });

  it("re-fits a capped section from its whole content", () => {
    // Arrange — fitted short, then the rail grows to hold everything.
    const rail = drawn({ rows: 10 });
    laidOut(rail, 180, 100);
    fitBands(rail.scroller, rail.pane);
    railHeight(rail.scroller, 1000);
    // Act / Assert
    expect(fitBands(rail.scroller, rail.pane)).toEqual({ main: 10 });
  });

  it("leaves a pane that is not laid out as drawn", () => {
    // Arrange
    const rail = drawn({ rows: 10 });
    laidOut(rail, 0, 0);
    // Act
    const got = fitBands(rail.scroller, rail.pane);
    // Assert
    expect([got, sized(rail.pane, "open-section")[0]]).toEqual([null, ""]);
  });

  it("fits nothing in a pane that draws no section", () => {
    // Arrange — the Chat app's pane.
    const rail = drawn({});
    const pane = document.createElement("div");
    pane.className = "sb-pane";
    rail.scroller.appendChild(pane);
    // Act / Assert
    expect(fitBands(rail.scroller, pane)).toBeNull();
  });

  it("refuses a pane drawing two sections where one is shown", () => {
    // Arrange
    const rail = drawn({ rows: 3 });
    rail.pane.appendChild(band(drawn({ shown: "backlog", rows: 3 }).pane, "backlog-section"));
    laidOut(rail, 300, 100);
    // Act / Assert
    expect(() => fitBands(rail.scroller, rail.pane)).toThrow(/2 sections are drawn where one is shown/);
  });

  it("logs a pane drawing two sections where one is shown", async () => {
    // Arrange
    const capture = captureLogRecords();
    const rail = drawn({ rows: 3 });
    rail.pane.appendChild(band(drawn({ shown: "backlog", rows: 3 }).pane, "backlog-section"));
    laidOut(rail, 300, 100);
    // Act
    expect(() => fitBands(rail.scroller, rail.pane)).toThrow();
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit.malformed");
    expect(record.context).toMatchObject({ sections: ["repo open-section", "repo backlog-section"] });
  });

  it("refuses a section shown drawn without its rows region", () => {
    // Arrange
    const rail = drawn({ rows: 3 });
    laidOut(rail, 300, 100);
    region(rail.pane, "open-section")?.remove();
    // Act / Assert
    expect(() => fitBands(rail.scroller, rail.pane)).toThrow(/rows region/);
  });

  it("logs a section shown drawn without its rows region", async () => {
    // Arrange
    const capture = captureLogRecords();
    const rail = drawn({ rows: 3 });
    laidOut(rail, 300, 100);
    region(rail.pane, "open-section")?.remove();
    // Act
    expect(() => fitBands(rail.scroller, rail.pane)).toThrow();
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit.malformed");
    expect([record.level.case, record.context]).toMatchObject(["error", { band: "open-section" }]);
  });

  it("measures fractional room, unrounded", () => {
    // Arrange — 119.5px of room is short of six lines of 20px; rounded up it would hold them.
    const rail = drawn({ shown: "backlog", rows: 6 });
    laidOut(rail, 219.5, 100);
    // Act / Assert
    expect(fitBands(rail.scroller, rail.pane)).toEqual({ main: 5 });
  });

  it("takes the rail's drawn borders and padding out of the room", () => {
    // Arrange — a 240px rail framed by 10px of border and 30px of padding leaves 100px past 100px of other content.
    const rail = drawn({ shown: "backlog", rows: 6 });
    laidOut(rail, 240, 100);
    rail.scroller.style.border = "5px solid";
    rail.scroller.style.padding = "10px 0 20px";
    // Act / Assert
    expect(fitBands(rail.scroller, rail.pane)).toEqual({ main: 5 });
  });

  it("refuses a rail whose border is not in px", () => {
    // Arrange
    const rail = drawn({ shown: "backlog", rows: 6 });
    laidOut(rail, 220, 100);
    rail.scroller.style.borderTopWidth = "medium";
    // Act / Assert
    expect(() => fitBands(rail.scroller, rail.pane)).toThrow(/is not in px/);
  });

  it("logs a rail whose border is not in px", async () => {
    // Arrange
    const capture = captureLogRecords();
    const rail = drawn({ shown: "backlog", rows: 6 });
    laidOut(rail, 220, 100);
    rail.scroller.style.borderTopWidth = "medium";
    // Act
    expect(() => fitBands(rail.scroller, rail.pane)).toThrow();
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit.unmeasurable");
    expect([record.level.case, record.context]).toMatchObject(["error", { property: "borderTopWidth", value: "medium" }]);
  });

  it("leaves the sections unsized when the rail's border is not in px", () => {
    // Arrange
    const rail = drawn({ shown: "backlog", rows: 6 });
    laidOut(rail, 220, 100);
    rail.scroller.style.borderTopWidth = "medium";
    // Act
    expect(() => fitBands(rail.scroller, rail.pane)).toThrow();
    // Assert
    expect([sized(rail.pane, "backlog-section")[0], band(rail.pane, "backlog-section").hasAttribute(BAND_LINES_ATTRIBUTE)]).toEqual(["", false]);
  });

  it("refuses a fit that moves its own room", () => {
    // Arrange — the pane's other content grows a pixel whenever the section shown is capped.
    const rail = drawn({ shown: "backlog", rows: 10 });
    laidOut(rail, 200, () => ((region(rail.pane, "backlog-section") as HTMLElement).style.height === "" ? 100 : 101));
    // Act / Assert
    expect(() => fitBands(rail.scroller, rail.pane)).toThrow(/moved the room/);
  });

  it("logs a fit that moves its own room", async () => {
    // Arrange
    const capture = captureLogRecords();
    const rail = drawn({ shown: "backlog", rows: 10 });
    laidOut(rail, 200, () => ((region(rail.pane, "backlog-section") as HTMLElement).style.height === "" ? 100 : 101));
    // Act
    expect(() => fitBands(rail.scroller, rail.pane)).toThrow();
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit.unsettled");
    expect([record.level.case, record.context]).toMatchObject([
      "error",
      { room: 100, fitted_room: 99, main: "backlog-section", main_total: 10, main_shown: 5 },
    ]);
  });

  it("keeps a fit that drew other lines than the last one in the log", async () => {
    // Arrange
    const rail = drawn({ rows: 30 });
    laidOut(rail, 500, 100);
    const capture = captureLogRecords("info");
    // Act
    fitBands(rail.scroller, rail.pane);
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit");
    expect(record.context).toMatchObject({ drawn: "open-section:20", main_shown: 20 });
  });

  it("keeps a fit that drew the same lines as the last one out of the info log", async () => {
    // Arrange
    const rail = drawn({ rows: 30 });
    laidOut(rail, 500, 100);
    fitBands(rail.scroller, rail.pane);
    const capture = captureLogRecords("info");
    // Act
    fitBands(rail.scroller, rail.pane);
    // Assert
    expect(await forwardedRecords(capture)).toEqual([]);
  });

  it("records what it measured of each section for a drag of its rule", () => {
    // Arrange
    const rail = drawn({ rows: 30 });
    laidOut(rail, 500, 100);
    // Act
    fitBands(rail.scroller, rail.pane);
    // Assert
    const fitted = fittedSection(band(rail.pane, "open-section"));
    expect([fitted?.lines, fitted?.stops.length]).toEqual([20, 31]);
  });

  it("has measured nothing of a section never fitted", () => {
    expect(fittedSection(band(drawn({ rows: 3 }).pane, "open-section"))).toBeNull();
  });
});

describe("installBandFit", () => {
  it("re-fits when the rail is resized", () => {
    // Arrange — fitted out of room.
    const rail = drawn({ rows: 10 });
    laidOut(rail, 180, 100);
    const fit = installBandFit(rail.scroller);
    fit.refit();
    // Act — the rail grows to hold everything.
    railHeight(rail.scroller, 1000);
    fireResize(rail.scroller);
    // Assert
    expect(sized(rail.pane, "open-section")[0]).toBe("");
    fit.dispose();
  });

  it("keeps a stretched section's scroll across a re-fit that lets it shrink to its rows", async () => {
    // Arrange — the section shown, stretched to six of its ten lines,
    // scrolled three lines down. Its scroll clamps to whatever height it lays
    // out at, and keeps the clamp, as the engine does.
    const capture = captureLogRecords("debug");
    const rail = drawn({ shown: "backlog", rows: 10 });
    laidOut(rail, 220, 100);
    const fit = installBandFit(rail.scroller);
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
    const rail = drawn({ rows: 10 });
    laidOut(rail, 300, 100);
    const fit = installBandFit(rail.scroller);
    // Act
    fit.refit();
    // Assert
    const records = await forwardedRecords(capture);
    expect(records.filter((r) => r.operation === "sidebar.band-fit.scroll-kept")).toEqual([]);
    fit.dispose();
  });

  it("tells ON_RESIZED after the fit a resize provoked, with the sections already fitted", () => {
    // Arrange — fitted out of room.
    const rail = drawn({ rows: 10 });
    laidOut(rail, 180, 100);
    const seen: string[] = [];
    const fit = installBandFit(rail.scroller, { onResized: () => seen.push(sized(rail.pane, "open-section")[0]) });
    fit.refit();
    // Act — the rail grows to hold everything.
    railHeight(rail.scroller, 1000);
    fireResize(rail.scroller);
    // Assert
    expect(seen).toEqual([""]);
    fit.dispose();
  });

  it("does not tell ON_RESIZED for a draw's own refit", () => {
    // Arrange
    const rail = drawn({ rows: 10 });
    laidOut(rail, 180, 100);
    let told = 0;
    const fit = installBandFit(rail.scroller, {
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
    const rail = drawn({ rows: 10 });
    laidOut(rail, 500, 400);
    const fit = installBandFit(rail.scroller);
    fit.refit();
    // Act — the pane's other content shrinks, freeing room for everything.
    laidOut(rail, 700, 50);
    fireResize(rail.pane);
    // Assert
    expect(sized(rail.pane, "open-section")[0]).toBe("");
    fit.dispose();
  });

  it("re-fits when a box inside a capped section changes size", () => {
    // Arrange — fitted out of room.
    const rail = drawn({ rows: 10 });
    laidOut(rail, 500, 400);
    const fit = installBandFit(rail.scroller);
    fit.refit();
    const repo = region(rail.pane, "open-section")?.firstElementChild as HTMLElement;
    // Act — the room grows while the Open section's repository resizes inside its capped viewport.
    laidOut(rail, 700, 50);
    fireResize(repo);
    // Assert
    expect(sized(rail.pane, "open-section")[0]).toBe("");
    fit.dispose();
  });

  it("repaints a section's foot mark when its rows scroll to their end", () => {
    // Arrange — the section capped at its lines, rows below its edge.
    const rail = drawn({ rows: 30 });
    laidOut(rail, 500, 100);
    const fit = installBandFit(rail.scroller);
    fit.refit();
    const rows = region(rail.pane, "open-section") as HTMLElement;
    // Act
    rows.scrollTop = 200;
    rows.dispatchEvent(new Event("scroll"));
    // Assert
    expect(band(rail.pane, "open-section").hasAttribute(BAND_MORE_ATTRIBUTE)).toBe(false);
    fit.dispose();
  });

  it("stops repainting the foot mark once disposed", () => {
    // Arrange
    const rail = drawn({ rows: 30 });
    laidOut(rail, 500, 100);
    const fit = installBandFit(rail.scroller);
    fit.refit();
    fit.dispose();
    const rows = region(rail.pane, "open-section") as HTMLElement;
    // Act
    rows.scrollTop = 200;
    rows.dispatchEvent(new Event("scroll"));
    // Assert
    expect(band(rail.pane, "open-section").hasAttribute(BAND_MORE_ATTRIBUTE)).toBe(true);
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
    // Act / Assert
    expect(sectionRegions(root).map((r) => r.name)).toEqual(["open-section#0", "merged-section#0", "backlog-section#0", "backlog-section#1"]);
  });

  it("finds exactly the regions REGION_SELECTOR matches, so the fit and the keeper see the same viewports", () => {
    // Arrange
    const root = document.createElement("div");
    root.append(section("open-section", "sb-sections"), section("merged-section", "rows"), section("open-section", "rows"));
    // Act / Assert
    expect(sectionRegions(root).map((r) => r.region)).toEqual([...root.querySelectorAll(REGION_SELECTOR)]);
  });
});

describe("bandSize", () => {
  it("reads a fitted section as null", () => {
    expect(bandSize(document.createElement("div"))).toBeNull();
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
    section.className = "merged-section";
    section.setAttribute(BAND_SIZED_ATTRIBUTE, "-3");
    const capture = captureLogRecords("error");
    // Act
    expect(() => bandSize(section)).toThrow(RangeError);
    // Assert
    const record = await forwardedRecord(capture, "sidebar.band-fit.malformed-size");
    expect(record.context).toMatchObject({ band: "merged-section", sized: "-3" });
  });
});
