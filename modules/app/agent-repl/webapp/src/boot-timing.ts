/**
 * boot-timing — WHAT A PAGE'S OWN LOAD COST BEFORE ITS FIRST LINE OF JS ASKED
 * FOR ANYTHING.
 *
 * A page loaded into the webhost is a navigation of its own: the document, then
 * every script and style it names, fetched, parsed and run before `main.boot`
 * can log. None of that is visible to the daemon (it records only that it
 * served the entry point) or to Emacs (it records only that it told the host to
 * show the page), so a switch to an unloaded workspace had a gap of a few
 * hundred milliseconds no record owned. The browser keeps the numbers
 * (Navigation Timing and Resource Timing); this reads them once, at boot, and
 * writes them as one record so the profile report can place every phase of the
 * load on the same clock as the rest of the switch (`timeOrigin` is epoch
 * milliseconds, so each offset converts to the instant the daemon and Emacs
 * stamp their records with).
 */
import { createLogger } from "./log.js";

const log = createLogger("webapp.boot-timing");

/** The slice of `Performance` this reads, so a test hands in a stand-in. */
export interface BootPerformance {
  readonly timeOrigin: number;
  now(): number;
  getEntriesByType(type: "navigation" | "resource"): readonly PerformanceEntry[];
}

/** One resource of the page and what fetching it cost. */
export interface SlowestResource {
  readonly name: string;
  readonly start_ms: number;
  readonly response_end_ms: number;
}

/** What the record carries. Every offset is milliseconds since the page's time origin. */
export interface BootTiming {
  readonly time_origin_epoch_ms: number;
  readonly now_ms: number;
  readonly fetch_start_ms: number;
  readonly response_start_ms: number;
  readonly response_end_ms: number;
  readonly dom_interactive_ms: number;
  readonly dom_content_loaded_end_ms: number;
  readonly load_event_end_ms: number;
  readonly resources: number;
  readonly resources_from_cache: number;
  readonly resource_bytes: number;
  readonly last_resource_end_ms: number;
  readonly slowest_resource: SlowestResource | null;
}

const round = (ms: number): number => Math.round(ms * 10) / 10;

/** The page's load timing read from PERF; a page with no navigation entry is an error. */
export function readBootTiming(perf: BootPerformance): BootTiming {
  const navigation = perf.getEntriesByType("navigation")[0] as PerformanceNavigationTiming | undefined;
  if (navigation === undefined) {
    throw new Error("the page has no navigation timing entry, so its load cannot be timed");
  }
  const resources = perf.getEntriesByType("resource") as readonly PerformanceResourceTiming[];
  let bytes = 0;
  let fromCache = 0;
  let lastEnd = 0;
  let slowest: PerformanceResourceTiming | null = null;
  for (const resource of resources) {
    bytes += resource.encodedBodySize;
    if (resource.transferSize === 0 && resource.decodedBodySize > 0) fromCache += 1;
    lastEnd = Math.max(lastEnd, resource.responseEnd);
    if (slowest === null || resource.responseEnd - resource.startTime > slowest.responseEnd - slowest.startTime) {
      slowest = resource;
    }
  }
  return {
    time_origin_epoch_ms: round(perf.timeOrigin),
    now_ms: round(perf.now()),
    fetch_start_ms: round(navigation.fetchStart),
    response_start_ms: round(navigation.responseStart),
    response_end_ms: round(navigation.responseEnd),
    dom_interactive_ms: round(navigation.domInteractive),
    dom_content_loaded_end_ms: round(navigation.domContentLoadedEventEnd),
    load_event_end_ms: round(navigation.loadEventEnd),
    resources: resources.length,
    resources_from_cache: fromCache,
    resource_bytes: bytes,
    last_resource_end_ms: round(lastEnd),
    slowest_resource:
      slowest === null
        ? null
        : { name: slowest.name, start_ms: round(slowest.startTime), response_end_ms: round(slowest.responseEnd) },
  };
}

/** Record the page's load timing, once, at info (`page.boot-timing`). */
export function logBootTiming(perf: BootPerformance = performance): void {
  const timing = readBootTiming(perf);
  log.info("the page's own load: document and resource fetches before its first JS ran", {
    operation: "page.boot-timing",
    context: { ...timing },
  });
}
