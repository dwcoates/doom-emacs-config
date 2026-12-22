// @vitest-environment jsdom
// A webhost document's load census and stall record. See
// src/host/load-census.ts.
import { afterEach, beforeEach, describe, expect, it } from "vitest";

import { captureLogRecords, type LogCapture } from "../log-capture.js";
import { STALL_THRESHOLD_MS } from "../../src/stall-probe.js";
import { CENSUS_EVERY_MS, installLoadCensus, summarize, type LoadCensus } from "../../src/host/load-census.js";

let capture: LogCapture;
let census: LoadCensus | null;
let clock: number;
let timers: { fn: () => void; at: number }[];
let beat: ((sentAt: number) => void) | null;

/** Advance the clock by MS, firing every timer due, in order. */
function advance(ms: number): void {
  const until = clock + ms;
  for (;;) {
    timers.sort((a, b) => a.at - b.at);
    const next = timers[0];
    if (next === undefined || next.at > until) break;
    timers.shift();
    clock = Math.max(clock, next.at);
    next.fn();
  }
  clock = until;
}

async function records(operation: string): Promise<Record<string, unknown>[]> {
  capture.logger.flush();
  await Promise.resolve();
  return capture.sent
    .filter((record) => record.operation === operation)
    .map((record) => ({ level: record.level.case, message: record.message, ...(record.context ?? {}) }));
}

function install(): void {
  census = installLoadCensus(document, {
    doc: document,
    now: () => clock,
    after: (fn, ms) => {
      const timer = { fn, at: clock + ms };
      timers.push(timer);
      return () => {
        timers = timers.filter((t) => t !== timer);
      };
    },
    heartbeat: (_ms, onBeat) => {
      beat = onBeat;
      return () => {
        beat = null;
      };
    },
  });
}

beforeEach(() => {
  capture = captureLogRecords();
  clock = 0;
  timers = [];
  beat = null;
  census = null;
  document.body.replaceChildren();
});

afterEach(() => {
  census?.stop();
});

describe("summarize", () => {
  it("states the size of its own document", () => {
    // Arrange
    document.body.append(document.createElement("div"), document.createElement("div"));

    // Act
    const summary = summarize(document);

    // Assert
    expect(summary.host.dom_nodes).toBeGreaterThanOrEqual(2);
    expect(summary).not.toHaveProperty("pages");
  });
});

describe("the stall record", () => {
  it("records a stall of its own process as webhost.stall, with its size", async () => {
    // Arrange
    install();

    // Act
    clock += STALL_THRESHOLD_MS;
    beat?.(0);

    // Assert
    const stalls = await records("webhost.stall");
    expect(stalls).toHaveLength(1);
    expect(stalls[0]?.level).toBe("info");
    expect(stalls[0]?.blocked_ms).toBe(STALL_THRESHOLD_MS);
    expect(stalls[0]?.host).toBeDefined();
  });
});

describe("the census", () => {
  it("records its own document's size every census interval", async () => {
    // Arrange
    install();

    // Act
    advance(CENSUS_EVERY_MS);

    // Assert
    const counts = await records("webhost.census");
    expect(counts).toHaveLength(1);
    expect(counts[0]?.level).toBe("info");
    expect(counts[0]?.host).toBeDefined();
    expect(counts[0]).not.toHaveProperty("frames");
  });

  it("records nothing before the first interval has passed", async () => {
    // Arrange
    install();

    // Act
    advance(CENSUS_EVERY_MS - 1);

    // Assert
    expect(await records("webhost.census")).toEqual([]);
  });

  it("stops both loops when stopped", async () => {
    // Arrange
    install();

    // Act
    census?.stop();
    census = null;
    advance(CENSUS_EVERY_MS);

    // Assert
    expect(timers).toEqual([]);
    expect(beat).toBeNull();
    expect(await records("webhost.census")).toEqual([]);
  });
});
