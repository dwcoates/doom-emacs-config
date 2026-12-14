// @vitest-environment jsdom
// A page's own load is timed from the browser's Navigation and Resource
// Timing and recorded once at boot. See src/boot-timing.ts.
import { describe, expect, it } from "vitest";

import { logBootTiming, readBootTiming, type BootPerformance } from "../src/boot-timing.js";
import { captureLogRecords, forwardedRecord } from "./log-capture.js";

/** The navigation entry of a page whose document arrived at 12ms and ran at 300ms. */
const navigation = {
  fetchStart: 2.04,
  responseStart: 10.01,
  responseEnd: 12.06,
  domInteractive: 280.55,
  domContentLoadedEventEnd: 300.0,
  loadEventEnd: 0,
} as unknown as PerformanceEntry;

/** A resource entry fetched between START and END. */
function resource(name: string, start: number, end: number, encoded: number, transfer: number, decoded: number): PerformanceEntry {
  return {
    name,
    startTime: start,
    responseEnd: end,
    encodedBodySize: encoded,
    transferSize: transfer,
    decodedBodySize: decoded,
  } as unknown as PerformanceEntry;
}

/** A performance stand-in holding ENTRIES by type. */
function performanceOf(entries: { navigation?: PerformanceEntry[]; resource?: PerformanceEntry[] }, now = 320): BootPerformance {
  return {
    timeOrigin: 1_000_000.04,
    now: () => now,
    getEntriesByType: (type) => (type === "navigation" ? (entries.navigation ?? []) : (entries.resource ?? [])),
  };
}

describe("readBootTiming", () => {
  it("reads the document's offsets from the navigation entry", () => {
    // Arrange
    const perf = performanceOf({ navigation: [navigation] });

    // Act
    const timing = readBootTiming(perf);

    // Assert
    expect(timing).toMatchObject({
      time_origin_epoch_ms: 1_000_000,
      now_ms: 320,
      fetch_start_ms: 2,
      response_start_ms: 10,
      response_end_ms: 12.1,
      dom_interactive_ms: 280.6,
      dom_content_loaded_end_ms: 300,
      load_event_end_ms: 0,
    });
  });

  it("totals the resources' bytes, the cached ones and the last one's end", () => {
    // Arrange
    const perf = performanceOf({
      navigation: [navigation],
      resource: [
        resource("a.js", 13, 60, 1000, 1100, 3000),
        resource("b.js", 14, 200, 500, 0, 1500),
        resource("c.css", 15, 40, 200, 300, 900),
      ],
    });

    // Act
    const timing = readBootTiming(perf);

    // Assert
    expect(timing.resources).toBe(3);
    expect(timing.resources_from_cache).toBe(1);
    expect(timing.resource_bytes).toBe(1700);
    expect(timing.last_resource_end_ms).toBe(200);
  });

  it("names the resource whose fetch took longest", () => {
    // Arrange
    const perf = performanceOf({
      navigation: [navigation],
      resource: [resource("a.js", 13, 60, 1, 1, 1), resource("b.js", 14, 200, 1, 1, 1)],
    });

    // Act
    const timing = readBootTiming(perf);

    // Assert
    expect(timing.slowest_resource).toEqual({ name: "b.js", start_ms: 14, response_end_ms: 200 });
  });

  it("answers no slowest resource for a page that fetched none", () => {
    // Arrange
    const perf = performanceOf({ navigation: [navigation] });

    // Act
    const timing = readBootTiming(perf);

    // Assert
    expect(timing.slowest_resource).toBeNull();
    expect(timing.resources).toBe(0);
  });

  it("throws for a page with no navigation entry", () => {
    // Arrange
    const perf = performanceOf({});

    // Act
    const read = () => readBootTiming(perf);

    // Assert
    expect(read).toThrow("no navigation timing entry");
  });
});

describe("logBootTiming", () => {
  it("records the load at info under page.boot-timing", async () => {
    // Arrange
    const capture = captureLogRecords();
    const perf = performanceOf({ navigation: [navigation] });

    // Act
    logBootTiming(perf);

    // Assert
    const record = await forwardedRecord(capture, "page.boot-timing");
    expect(record.level.case).toBe("info");
  });
});
