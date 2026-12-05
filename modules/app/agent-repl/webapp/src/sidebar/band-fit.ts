/**
 * band-fit — how many lines of the section shown (Open, Recently Merged or
 * Backlog, picked from the section heading's menu, `section-heading.ts`) and
 * of the Merge Queue band below it the rail shows, each scrolling through the
 * rest.
 *
 * THE RAIL DRAWS TWO SECTIONS (owner ruling A6): the section shown, first in
 * the pane where Open stands, and the Merge Queue band, drawn while a queue is
 * active. The rail never scrolls; its sections do (owner request,
 * 2026-10-18). Only this page knows its own height, so the split is decided
 * here:
 *
 *   - When every line of both sections fits, every line shows and nothing
 *     scrolls.
 *   - Otherwise the section shown dominates: it lengthens until the Merge
 *     Queue band is left its share, `QUEUE_SHARE` lines (the six lines the
 *     bands below the Open section shared, owner request 2026-10-19), or every
 *     line it holds when it holds fewer, and scrolls past that.
 *   - NO ROOM IS LEFT UNUSED (owner request, 2026-10-19). Room the section
 *     shown leaves, whole or stopped short by a line taller than the room (a
 *     repository's header riding with its first row), grows the band as far
 *     as its lines fit.
 *   - A RAIL TOO SHORT FOR THE BAND'S SHARE SHRINKS THE BAND, down to no
 *     lines, and shows the section shown no lines.
 *   - THE LOWEST OPEN SECTION REACHES THE RAIL'S FOOT (owner request,
 *     2026-10-19). Whatever room is left once both sections show their whole
 *     lines, less than one more line of either, is added to the viewport of
 *     the pane's lowest section, so no strip of the rail is ever left under
 *     it. That viewport may cut its last line through, scrolling it into view;
 *     the section's rows region stands that tall even when it holds fewer rows.
 *   - NO BLANK STRIP ABOVE A FOLDED BAND (owner request, 2026-10-28). The
 *     section shown, whose lines all show over a folded Merge Queue band's
 *     header, never takes the room left over: it lies under the pane at the
 *     rail's foot.
 *   - A BAND SIZED BY HAND KEEPS ITS LINES (owner request, 2026-11-11: the
 *     rule above the band is dragged; section-resize.ts). The daemon holds
 *     the band's height (`frontend.v1.RosterMergeQueueSection.height`),
 *     stated on the section as `BAND_SIZED_ATTRIBUTE`. A sized band shows its
 *     lines, or every line it holds when it holds fewer, whatever its share
 *     would give it, and the section shown fills what it leaves; a rail too
 *     short for them shrinks the band. The section shown is never sized.
 *   - A LINE CUT AT THE FOOT FADES OUT (owner request, 2026-10-19). While a
 *     viewport has more below its edge, its section is marked
 *     `BAND_MORE_ATTRIBUTE` and the stylesheet fades the viewport's last
 *     strip; scrolled to its end, the mark drops and the last row shows whole.
 *
 * A LINE IS ONE `.row`, a nested family member included, a folded
 * repository's header, the header of a subsection that is folded or empty (a
 * subsection with no rows to show draws its header alone, so it is a line as
 * a folded repository's header is), a folded repository group's header in the
 * Merge Queue or Recently Merged section, and in the Merge Queue a queue's
 * head card and each merge waiting behind it. A viewport of K lines is
 * exactly as tall as the first K lines are drawn, the header above a line (a
 * repository section's, a subsection's, a repository group's) riding with
 * it, so no line is cut through but the lowest section's last. A folded band
 * shows no lines and takes no room.
 *
 * THE COUNT IS THE DAEMON'S. Every row is reachable by scrolling, so a
 * section's count stays the daemon's, whatever its viewport shows.
 *
 * THE FIT NEVER MOVES ITS OWN ROOM. The room is measured from layout the
 * fit does not size (the rail's height under its head, the pane's content
 * other than the sections' rows regions), in the engine's fractional pixels
 * rather than rounded whole ones, so fitting again finds the same room and
 * draws the same lines. A content-sized rail scroller once broke this: each
 * fit moved the room by a pixel and the observer re-fitted between two
 * answers many times a second (2026-10-11). A fit that moves its room is an
 * error and refuses.
 *
 * AN UNLAID PANE KEEPS ITS DRAWN STATE. A rail not yet on the page cannot be
 * fitted; its sections are left as drawn, every line shown, and fitted the
 * moment they lay out (the rail observes its scroller, its panes and the
 * sections inside its rows regions).
 */
import { FOLDED_CLASS } from "./folded-class.js";
import { computedPx, queryAll } from "../dom.js";
import { createLogger } from "../log.js";
import { scrollKept } from "../scroll.js";
import {
  MERGE_QUEUE_CONTROL_CLASS,
  MERGE_QUEUE_GITHUB_CLASS,
  MERGE_QUEUE_HEAD_CLASS,
  MERGE_QUEUE_OFF_QUEUE_CLASS,
  MERGE_QUEUE_REMEDIATING_CLASS,
  MERGE_QUEUE_WAITING_CLASS,
} from "./merge-queue-view.js";
import { DEPLOYS_GROUP_CLASS } from "./deploys-fold.js";
import { OPEN_SECTION_CLASS, BACKLOG_SECTION_CLASS, MERGED_SECTION_CLASS, MERGE_QUEUE_SECTION_CLASS } from "./section-classes.js";

const log = createLogger("webapp.sidebar.band-fit");


/** The class of the Open section's rows region: the box its repository sections are placed in. */
export const OPEN_REGION_CLASS = "sb-sections";

/** The attribute a fitted section states how many lines its viewport shows on. */
export const BAND_LINES_ATTRIBUTE = "data-band-lines";

/** The attribute marking the section whose viewport reaches the rail's foot. */
export const BAND_STRETCHED_ATTRIBUTE = "data-band-stretched";

/** The attribute marking a section whose viewport has rows below its edge. */
export const BAND_MORE_ATTRIBUTE = "data-band-more";

/**
 * The attribute a band section sized by hand states its lines on
 * (section-resize.ts): absent while the section is fitted.
 */
export const BAND_SIZED_ATTRIBUTE = "data-band-sized";

/** The attribute a merged row states its merged instant (epoch ms) on. */
export const MERGED_AT_ATTRIBUTE = "data-merged-at";

/** Each section's class and its rows region's, top to bottom. */
const SECTION_REGIONS = [
  [OPEN_SECTION_CLASS, OPEN_REGION_CLASS],
  [MERGE_QUEUE_SECTION_CLASS, "rows"],
  [MERGED_SECTION_CLASS, "rows"],
  [BACKLOG_SECTION_CLASS, "rows"],
] as const;

/**
 * The attribute an EMPTY subsection (`subsections.ts`) wears: it draws its
 * header alone, so its header is a line as a folded subsection's is.
 */
export const EMPTY_SUBSECTION_ATTRIBUTE = "data-empty";

/**
 * What one line is: a row, a folded repository section's header, the
 * header of a subsection that is folded or empty, a queue's head card,
 * headless queue's glyph line, a waiting merge, a GitHub standing or a merge
 * off its queue, or a folded Deploys group's header.
 */
const LINE_SELECTOR = [
  ".row",
  ".repo.folded > .repo-head",
  ".sb-subsection.folded > .sb-subsection-head",
  `.sb-subsection[${EMPTY_SUBSECTION_ATTRIBUTE}] > .sb-subsection-head`,
  `.${MERGE_QUEUE_HEAD_CLASS}`,
  `.${MERGE_QUEUE_CONTROL_CLASS}`,
  `.${MERGE_QUEUE_REMEDIATING_CLASS}`,
  `.${MERGE_QUEUE_WAITING_CLASS}`,
  `.${MERGE_QUEUE_GITHUB_CLASS}`,
  `.${MERGE_QUEUE_OFF_QUEUE_CLASS}`,
  `.${DEPLOYS_GROUP_CLASS}.${FOLDED_CLASS} > .merged-group-head`,
].join(", ");

/**
 * The lines the Merge Queue band keeps below the section shown once that
 * section has filled the rail: the six lines the bands below the Open section
 * shared (owner request, 2026-10-19), the band's alone now that it is the one
 * band.
 */
export const QUEUE_SHARE = 6;

/** How many lines each section's viewport shows: the section shown's, and the Merge Queue band's. */
export interface SectionLines {
  main: number;
  queue: number;
}

/**
 * A section's STOPS: `stops[k]` is the height, in pixels, of its rows region
 * showing its first K lines. `stops[0]` is 0, and the last is the whole
 * region, so a section of N lines has N + 1 stops.
 */
export type BandStops = readonly number[];

/** Refuse stops that do not describe a section (see `BandStops`). */
function assertStops(stops: BandStops, section: string): void {
  if (stops.length === 0 || stops[0] !== 0 || stops.some((h, i) => i > 0 && h < stops[i - 1])) {
    throw new RangeError(`band fit: ${section} stops ${JSON.stringify(stops)} do not start at 0 and grow`);
  }
}

/**
 * Split ROOM pixels between the section shown (MAIN's stops) and the Merge
 * Queue band (QUEUE's), the band SIZED to its lines by hand or fitted (null),
 * as the module note says. Returns the lines each viewport shows.
 */
export function allocateLines(room: number, main: BandStops, queue: BandStops, sized: number | null): SectionLines {
  assertStops(main, "main");
  assertStops(queue, "queue");
  if (sized !== null && (!Number.isInteger(sized) || sized < 0)) throw new RangeError(`band fit: a queue sized to ${sized} lines`);
  const totalM = main.length - 1;
  const totalQ = queue.length - 1;
  const fits = (m: number, q: number): boolean => main[m] + queue[q] <= room;
  if (sized === null && fits(totalM, totalQ)) return { main: totalM, queue: totalQ };
  let q = Math.min(sized ?? QUEUE_SHARE, totalQ);
  while (!fits(0, q) && q > 0) q -= 1;
  let m = 0;
  while (m < totalM && fits(m + 1, q)) m += 1;
  // NO ROOM IS LEFT UNUSED: a fitted band grows into what the section shown leaves.
  if (sized === null) while (q < totalQ && fits(m, q + 1)) q += 1;
  return { main: m, queue: q };
}

/**
 * The lines SECTION was sized to (`BAND_SIZED_ATTRIBUTE`), or null for a
 * fitted one. A stated count that is no whole number is a drawing defect.
 */
export function bandSize(section: HTMLElement | null): number | null {
  const stated = section?.getAttribute(BAND_SIZED_ATTRIBUTE) ?? null;
  if (stated === null) return null;
  const lines = Number(stated);
  if (!Number.isInteger(lines) || lines < 0) {
    log.error("a sidebar band cannot be fitted: its sized height is no line count", {
      operation: "sidebar.band-fit.malformed-size",
      context: { band: section?.className ?? null, sized: stated },
    });
    throw new RangeError(`band fit: a band sized to '${stated}' lines`);
  }
  return lines;
}

/** A computed length, which a laid-out element always reports in px. */
function computedLength(style: CSSStyleDeclaration, property: FrameLength): number {
  const value = style[property];
  const px = computedPx(value);
  if (px === null) {
    log.error("a sidebar band cannot be fitted: the rail's computed box is not in px", {
      operation: "sidebar.band-fit.unmeasurable",
      context: { property, value },
    });
    throw new RangeError(`band fit: computed ${property} '${value}' is not in px`);
  }
  return px;
}

/** The computed lengths that frame a box vertically. */
type FrameLength = "borderTopWidth" | "borderBottomWidth" | "paddingTop" | "paddingBottom";

/**
 * A box's content height, in fractional pixels: its drawn height less its
 * vertical borders and padding.
 */
function contentHeight(el: HTMLElement): number {
  const style = getComputedStyle(el);
  const frame = (["borderTopWidth", "borderBottomWidth", "paddingTop", "paddingBottom"] as const).reduce(
    (sum, property) => sum + computedLength(style, property),
    0,
  );
  return el.getBoundingClientRect().height - frame;
}

/**
 * The drawn LINES of a laid-out rows REGION, in order: every `.row` and every
 * folded repository section's header that draws a box. A line that draws no
 * box (a collapsed repository's group, a row the search narrowed away) is no
 * line.
 */
export function regionLines(region: HTMLElement): HTMLElement[] {
  return [...queryAll<HTMLElement>(region, LINE_SELECTOR)].filter((line) => line.getBoundingClientRect().height > 0);
}

/**
 * The stops of a laid-out rows REGION drawing LINES: one per line, at that
 * line's BOTTOM, so whatever is drawn above a line (a repository section's
 * header, a Deploys repository group's) is shown together with it,
 * never dangling at the viewport's foot. Measured against the region's
 * scrolled content, so a scrolled region measures the same as an unscrolled
 * one.
 *
 * THE LAST STOP IS THE WHOLE REGION AS DRAWN, in fractional pixels: the
 * region is uncapped (`fitBands` lets every viewport go first), so its drawn
 * height is its whole content's. Its `scrollHeight` is rounded to a whole
 * pixel, and summed over the sections that rounding left the lowest one's
 * stretch short of the rail's foot (0.73px, 2026-11-14).
 */
export function regionStops(region: HTMLElement, lines: readonly HTMLElement[] = regionLines(region)): number[] {
  const box = region.getBoundingClientRect();
  const origin = box.top + region.clientTop - region.scrollTop;
  const bottoms = lines.map((line) => line.getBoundingClientRect().bottom - origin);
  if (bottoms.length === 0) return [0];
  return [0, ...bottoms.slice(0, -1), box.height];
}

/** A section the fit sizes: its box and its rows region. */
interface Band {
  section: HTMLElement;
  region: HTMLElement;
}

/** PANE's section of CLASS, or null when it is absent, not drawn, or folded. */
function openBand(pane: HTMLElement, className: string, regionClass: string): Band | null {
  const section = pane.querySelector<HTMLElement>(`:scope > .${className}`);
  if (section === null || section.hidden || section.classList.contains(FOLDED_CLASS)) return null;
  const region = section.querySelector<HTMLElement>(`:scope > .${regionClass}`);
  if (region === null) {
    log.error("a sidebar band cannot be fitted: it is drawn without its rows region", {
      operation: "sidebar.band-fit.malformed",
      context: { band: className },
    });
    throw new Error(`band fit: the ${className} band is missing its rows region`);
  }
  return { section, region };
}

/**
 * The pixels SCROLLER's PANE leaves its open sections' rows REGIONS: the
 * scroller's content height less everything else the pane draws. Measured in
 * fractional pixels, so no rounding moves it between two fits.
 */
function measureRoom(scroller: HTMLElement, pane: HTMLElement, bands: readonly Band[]): number {
  const regions = bands.reduce((sum, band) => sum + band.region.getBoundingClientRect().height, 0);
  return contentHeight(scroller) - (pane.getBoundingClientRect().height - regions);
}

/**
 * Size BAND's viewport to LINES of its STOPS, and state LINES on it. A band
 * handed a STRETCH (the lowest; see the module note) stands exactly that
 * much taller than its LINES, cutting through the next line; any other is
 * capped at its LINES.
 */
function sizeBand(band: Band, stops: BandStops, lines: number, stretch: number | null): void {
  if (stretch === null) {
    band.region.style.height = "";
    band.region.style.maxHeight = lines < stops.length - 1 ? `${stops[lines]}px` : "";
  } else {
    band.region.style.maxHeight = "";
    band.region.style.height = `${stops[lines] + stretch}px`;
  }
  band.section.setAttribute(BAND_LINES_ATTRIBUTE, String(lines));
  band.section.toggleAttribute(BAND_STRETCHED_ATTRIBUTE, stretch !== null);
  paintBandMore(band.region);
}

/**
 * Put BAND's viewport back at TOP, where it stood before the fit let it go,
 * and repaint whether rows lie below its edge. A viewport sized too short to
 * scroll that far stops where it clamps.
 */
function restoreScroll(band: Band, top: number): void {
  const found = band.region.scrollTop;
  if (found === top) return;
  scrollKept(band.region, top);
  paintBandMore(band.region);
  log.debug("the band fit put a section's viewport back where it stood", {
    operation: "sidebar.band-fit.scroll-kept",
    context: { band: band.section.className, fitted_at: found, kept: top, to: band.region.scrollTop },
  });
}

/**
 * Mark REGION's section `BAND_MORE_ATTRIBUTE` while rows lie below its
 * viewport's edge (half a pixel of rounding is no row), and clear it once
 * the viewport reaches its end.
 */
export function paintBandMore(region: HTMLElement): void {
  const section = region.parentElement;
  if (section === null) {
    log.error("a sidebar band's fade cannot be painted: its rows region hangs in no section", {
      operation: "sidebar.band-fit.orphan-region",
      context: { region: region.className },
    });
    throw new Error("band fit: a rows region hangs in no section");
  }
  section.toggleAttribute(BAND_MORE_ATTRIBUTE, region.scrollTop + region.clientHeight < region.scrollHeight - 0.5);
}

/** The selector each section's rows region matches, by the section's class. */
const regionSelector = (className: string, regionClass: string): string => `.${className} > .${regionClass}`;

/** The selector every section's rows region matches. */
export const REGION_SELECTOR = SECTION_REGIONS.map(([className, regionClass]) => regionSelector(className, regionClass)).join(", ");

/**
 * Every section's rows region under ROOT, each named by its section's class
 * and its place among that class's regions, so a section drawn anew answers
 * to the name its predecessor had (`scroll-keep.ts`).
 */
export function sectionRegions(root: Element): Array<{ name: string; region: HTMLElement }> {
  return SECTION_REGIONS.flatMap(([className, regionClass]) =>
    queryAll<HTMLElement>(root, regionSelector(className, regionClass)).map((region, i) => ({
      name: `${className}#${i}`,
      region,
    })),
  );
}

/** One open section's band, its lines, and its stops. */
interface Measured {
  band: Band;
  lines: HTMLElement[];
  stops: number[];
}

/** Measure BAND, or nothing for a folded one. */
function measure(band: Band | null): Measured | null {
  if (band === null) return null;
  const lines = regionLines(band.region);
  return { band, lines, stops: regionStops(band.region, lines) };
}

/**
 * Which of SIZED, the open sections top to bottom each with the lines it
 * shows, takes the room left over, or -1 for none: the lowest that is LOWEST,
 * the pane's lowest drawn section, or that cuts a line through. A section
 * whose lines all show under which a folded section's header is drawn never
 * takes it, so no blank strip stands between its last line and the rule
 * below (owner request, 2026-10-28).
 */
function stretchedEntry(sized: ReadonlyArray<readonly [Measured, number]>, lowest: HTMLElement | null): number {
  for (let i = sized.length - 1; i >= 0; i -= 1) {
    const [m, n] = sized[i];
    if (m.band.section === lowest || n < m.stops.length - 1) return i;
  }
  return -1;
}

/** The section shown's possible classes, each with its rows region's class. */
const MAIN_REGIONS = [
  [OPEN_SECTION_CLASS, OPEN_REGION_CLASS],
  [MERGED_SECTION_CLASS, "rows"],
  [BACKLOG_SECTION_CLASS, "rows"],
] as const;

/** PANE's lowest section that is drawn, folded or not, or null when it draws none. */
function lowestDrawnSection(pane: HTMLElement): HTMLElement | null {
  const drawn = [...pane.children].filter(
    (section): section is HTMLElement =>
      section instanceof HTMLElement && !section.hidden && SECTION_REGIONS.some(([className]) => section.classList.contains(className)),
  );
  return drawn.at(-1) ?? null;
}

/**
 * PANE's section shown (`section-heading.ts`), or null when it draws none (the
 * Chat app's pane). Two drawn at once is a broken invariant of the drawer.
 */
function mainBand(pane: HTMLElement): Band | null {
  const drawn = MAIN_REGIONS.map(([className, regionClass]) => openBand(pane, className, regionClass)).filter(
    (band): band is Band => band !== null,
  );
  if (drawn.length > 1) {
    log.error("the sidebar cannot be fitted: it draws more than one of Open, Recently Merged and Backlog", {
      operation: "sidebar.band-fit.malformed",
      context: { sections: drawn.map((band) => band.section.className) },
    });
    throw new Error(`band fit: ${drawn.length} sections are drawn where one is shown`);
  }
  return drawn[0] ?? null;
}

/**
 * Fit the sections in PANE, which hangs in the rail's SCROLLER. Returns the
 * lines each shows, or null when none is open or the pane is not laid out
 * (left as drawn; see the module note).
 */
export function fitBands(scroller: HTMLElement, pane: HTMLElement): SectionLines | null {
  const mainSection = mainBand(pane);
  const queueSection = openBand(pane, MERGE_QUEUE_SECTION_CLASS, "rows");
  if (mainSection === null && queueSection === null) return null;
  const paneHeight = pane.getBoundingClientRect().height;
  const scrollerHeight = scroller.getBoundingClientRect().height;
  if (paneHeight <= 0 || scrollerHeight <= 0) {
    log.debug("left the sidebar bands as drawn: the pane is not laid out", {
      operation: "sidebar.band-fit.unlaid",
      context: { pane_height: paneHeight, scroller_height: scrollerHeight },
    });
    return null;
  }
  const bands = [mainSection, queueSection].filter((band): band is Band => band !== null);
  // THE FIT NEVER MOVES THE READER'S VIEW (owner report, 2026-10-27): letting
  // a viewport go shrinks it to its rows, and the measuring that follows lays
  // it out, clamping its scroll to its top. Each viewport's position is read
  // first and put back once it is sized (`restoreScroll`).
  const tops = bands.map((band) => band.region.scrollTop);
  // EVERY VIEWPORT IS LET GO BEFORE THE ROWS ARE MEASURED: a stretched one
  // stands taller than its rows and a capped one shorter, and the stops are
  // the rows' own, the whole region's last among them (`regionStops`).
  for (const band of bands) {
    band.region.style.height = "";
    band.region.style.maxHeight = "";
  }
  const room = measureRoom(scroller, pane, bands);
  const main = measure(mainSection);
  const queue = measure(queueSection);
  const sized = bandSize(queueSection?.section ?? null);
  const lines = allocateLines(room, main?.stops ?? [0], queue?.stops ?? [0], sized);
  const entries = [
    [main, lines.main],
    [queue, lines.queue],
  ].filter((entry): entry is [Measured, number] => entry[0] !== null);
  const used = entries.reduce((sum, [m, n]) => sum + m.stops[n], 0);
  // A rail shorter than the sections' headers leaves no room to stretch into.
  const stretch = Math.max(0, room - used);
  const stretched = stretchedEntry(entries, lowestDrawnSection(pane));
  entries.forEach(([m, n], i) => sizeBand(m.band, m.stops, n, i === stretched ? stretch : null));
  for (const [m, n] of entries) fitted.set(m.band.section, { stops: m.stops, lines: n });
  bands.forEach((band, i) => restoreScroll(band, tops[i]));
  const context = {
    room,
    main: mainSection?.section.classList[1] ?? null,
    main_total: (main?.stops.length ?? 1) - 1,
    main_shown: lines.main,
    queue_total: (queue?.stops.length ?? 1) - 1,
    queue_shown: lines.queue,
    queue_sized: sized,
    stretch,
  };
  const fittedRoom = measureRoom(scroller, pane, bands);
  if (fittedRoom !== room) {
    log.error("the sidebar band fit moved its own room: fitting again would draw other lines", {
      operation: "sidebar.band-fit.unsettled",
      context: { ...context, fitted_room: fittedRoom },
    });
    throw new Error(`band fit: fitting moved the room from ${room}px to ${fittedRoom}px`);
  }
  // A FIT THAT DREW OTHER LINES THAN THE LAST ONE IS KEPT in the log (owner
  // report, 2026-11-21: what a dragged rule drew could not be read from it);
  // a fit that drew the same lines is debug.
  const drawn = `${context.main ?? "none"}:${lines.main}/${lines.queue}`;
  const changed = drawnLines.get(pane) !== drawn;
  drawnLines.set(pane, drawn);
  const record = { operation: "sidebar.band-fit", context: { ...context, drawn } };
  if (changed) log.info("fitted the sidebar bands to other lines than before", record);
  else log.debug("fitted the sidebar bands", record);
  return lines;
}

/** The lines (shown section:main/queue) each pane's last fit drew. */
const drawnLines = new WeakMap<HTMLElement, string>();

/** What the last fit measured of one section: its stops and the whole lines it shows. */
export interface FittedSection {
  stops: readonly number[];
  lines: number;
}

/** Every section's last fit, by its box (a section drawn anew has none until it is fitted). */
const fitted = new WeakMap<HTMLElement, FittedSection>();

/**
 * What the last fit measured of SECTION, which a drag of the rules beside it
 * sizes against (section-resize.ts), or null when no fit has sized it (it is
 * folded, or not laid out yet).
 */
export function fittedSection(section: HTMLElement): FittedSection | null {
  return fitted.get(section) ?? null;
}

/** Fit the sections of every pane in SCROLLER (the shown one lays out; the other is left). */
export function fitAllBands(scroller: HTMLElement): void {
  for (const pane of queryAll<HTMLElement>(scroller, ".sb-pane")) fitBands(scroller, pane);
}

/** What the rail's re-fit tells beside its scroller. */
export interface BandFitOptions {
  /** Told after every fit a resize provoked. */
  onResized?: () => void;
}

/** The rail's re-fit: on every draw, and whenever the scroller or a pane changes size. */
export interface BandFit {
  /** Fit after a draw, and watch the freshly drawn panes. */
  refit(): void;
  dispose(): void;
}

/**
 * The boxes whose size the fit is a function of inside PANE: the pane, and
 * every child of each section's rows region, whose size a capped region
 * hides from the pane (a repository folded inside the Open section, a
 * repository group folded).
 */
function watchedBoxes(pane: HTMLElement): HTMLElement[] {
  const regions = SECTION_REGIONS.map(([className, regionClass]) =>
    pane.querySelector<HTMLElement>(`:scope > ${regionSelector(className, regionClass)}`),
  ).filter((region): region is HTMLElement => region !== null);
  return [pane, ...regions.flatMap((region) => [...region.children] as HTMLElement[])];
}

/**
 * Keep SCROLLER's sections fitted: a resize of the rail (the window, the
 * editor pane), of a pane, or of a box inside a rows region (a section or a
 * repository folded or unfolded) re-fits, because the split is a function of
 * exactly that layout. The fit never moves its own room (see the module
 * note), so the re-fit its own resize of the pane provokes draws the same
 * lines and stops there.
 */
export function installBandFit(scroller: HTMLElement, { onResized = () => undefined }: BandFitOptions = {}): BandFit {
  const fitNow = (): void => fitAllBands(scroller);
  // A RESIZE IS TOLD ONCE THE SECTIONS ARE FITTED TO IT, so what reads them
  // (the selection's follow) reads the heights the fit gave them.
  const observer = new ResizeObserver(() => {
    fitNow();
    onResized();
  });
  observer.observe(scroller);
  // A scroll does not bubble, so the rail captures every section's scroll to
  // repaint whether rows still lie below its edge.
  const onScroll = (event: Event): void => {
    const target = event.target;
    if (target instanceof HTMLElement && target.matches(REGION_SELECTOR)) paintBandMore(target);
  };
  scroller.addEventListener("scroll", onScroll, true);
  let watched: HTMLElement[] = [];
  return {
    refit(): void {
      for (const box of watched) observer.unobserve(box);
      watched = queryAll<HTMLElement>(scroller, ".sb-pane").flatMap(watchedBoxes);
      for (const box of watched) observer.observe(box);
      fitNow();
    },
    dispose(): void {
      observer.disconnect();
      scroller.removeEventListener("scroll", onScroll, true);
      watched = [];
    },
  };
}
