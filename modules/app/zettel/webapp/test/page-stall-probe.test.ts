// @vitest-environment jsdom
// A workspace page's record of its own process's stalls. See
// src/page-stall-probe.ts.
import { afterEach, beforeEach, describe, expect, it } from "vitest";

import { captureLogRecords, type LogCapture } from "./log-capture.js";
import { installPageStallProbe } from "../src/page-stall-probe.js";
import { STALL_THRESHOLD_MS } from "../src/stall-probe.js";

let capture: LogCapture;
let clock: number;
let beat: ((sentAt: number) => void) | null;
let stop: (() => void) | null;

function install(): void {
  stop = installPageStallProbe(
    document,
    (_ms, onBeat) => {
      beat = onBeat;
      return () => {
        beat = null;
      };
    },
    () => clock,
  );
}

async function stalls(): Promise<Record<string, unknown>[]> {
  capture.logger.flush();
  await Promise.resolve();
  return capture.sent
    .filter((record) => record.operation === "page.stall")
    .map((record) => ({ level: record.level.case, ...(record.context ?? {}) }));
}

beforeEach(() => {
  capture = captureLogRecords();
  clock = 0;
  beat = null;
  stop = null;
  Object.defineProperty(document, "visibilityState", { configurable: true, get: () => "visible" });
  document.body.replaceChildren(document.createElement("div"));
});

afterEach(() => {
  stop?.();
});

describe("installPageStallProbe", () => {
  it("records a stall of the page's own process as page.stall, with its size", async () => {
    // Arrange
    install();

    // Act
    clock += STALL_THRESHOLD_MS + 40;
    beat?.(0);

    // Assert
    const got = await stalls();
    expect(got).toHaveLength(1);
    expect(got[0]?.level).toBe("info");
    expect(got[0]?.blocked_ms).toBe(STALL_THRESHOLD_MS + 40);
    expect(got[0]?.dom_nodes).toBeGreaterThanOrEqual(1);
    expect(got[0]?.feed_rows).toBe(0);
  });

  it("records nothing for a beat under the threshold", async () => {
    // Arrange
    install();

    // Act
    clock += STALL_THRESHOLD_MS - 1;
    beat?.(0);

    // Assert
    expect(await stalls()).toEqual([]);
  });

  it("stops its heartbeat when stopped", () => {
    // Arrange
    install();

    // Act
    stop?.();
    stop = null;

    // Assert
    expect(beat).toBeNull();
  });
});
