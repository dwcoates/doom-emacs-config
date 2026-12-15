// @vitest-environment jsdom
// The main-thread stall probe every web document runs. See src/stall-probe.ts.
import { afterEach, beforeEach, describe, expect, it } from "vitest";

import { STALL_PROBE_MS, STALL_THRESHOLD_MS, installStallProbe } from "../src/stall-probe.js";

let clock: number;
let beat: ((sentAt: number) => void) | null;
let stalls: number[];
let stop: (() => void) | null;

/** Hold the main thread for MS: the clock moves. */
function block(ms: number): void {
  clock += ms;
}

/** A beat the worker SENT at SENT_AT, delivered now. */
function deliverBeat(sentAt: number): void {
  if (beat === null) throw new Error("no heartbeat installed");
  beat(sentAt);
}

function setVisibility(state: "visible" | "hidden"): void {
  Object.defineProperty(document, "visibilityState", { configurable: true, get: () => state });
  document.dispatchEvent(new Event("visibilitychange"));
}

function install(): void {
  stop = installStallProbe(
    {
      doc: document,
      now: () => clock,
      heartbeat: (_ms, onBeat) => {
        beat = onBeat;
        return () => {
          beat = null;
        };
      },
    },
    (late) => stalls.push(late),
  );
}

beforeEach(() => {
  clock = 0;
  beat = null;
  stalls = [];
  stop = null;
  setVisibility("visible");
});

afterEach(() => {
  stop?.();
});

describe("the stall probe", () => {
  it("reports a beat delivered at the threshold late", () => {
    // Arrange
    install();

    // Act
    block(STALL_THRESHOLD_MS);
    deliverBeat(0);

    // Assert
    expect(stalls).toEqual([STALL_THRESHOLD_MS]);
  });

  it("reports nothing for a beat just under the threshold", () => {
    // Arrange
    install();

    // Act
    block(STALL_THRESHOLD_MS - 1);
    deliverBeat(0);

    // Assert
    expect(stalls).toEqual([]);
  });

  it("never reports throttled timers: beats arrive on time while the main-thread timer lands 750ms late", () => {
    // Arrange
    install();

    // Act
    for (let i = 0; i < 4; i++) {
      clock += STALL_PROBE_MS;
      deliverBeat(clock);
      // An occluded view's timers land about 750ms late; the beat is not one.
      clock += 750;
    }

    // Assert
    expect(stalls).toEqual([]);
  });

  it("reports a block once, though the beats queued behind it arrive after it", () => {
    // Arrange
    install();
    block(STALL_PROBE_MS + 700);

    // Act
    deliverBeat(0);
    deliverBeat(STALL_PROBE_MS);
    deliverBeat(2 * STALL_PROBE_MS);

    // Assert
    expect(stalls).toEqual([STALL_PROBE_MS + 700]);
  });

  it("keeps probing after a stall", () => {
    // Arrange
    install();
    block(STALL_THRESHOLD_MS);
    deliverBeat(0);
    const sentAt = clock;

    // Act
    block(STALL_THRESHOLD_MS);
    deliverBeat(sentAt);

    // Assert
    expect(stalls).toHaveLength(2);
  });

  it("never reports a beat that spanned a hidden stretch", () => {
    // Arrange
    install();

    // Act
    setVisibility("hidden");
    setVisibility("visible");
    block(5_000);
    deliverBeat(0);

    // Assert
    expect(stalls).toEqual([]);
  });

  it("reports again on the beat after a hidden stretch", () => {
    // Arrange
    install();
    setVisibility("hidden");
    setVisibility("visible");
    block(5_000);
    deliverBeat(0);
    const sentAt = clock;

    // Act
    block(STALL_THRESHOLD_MS);
    deliverBeat(sentAt);

    // Assert
    expect(stalls).toHaveLength(1);
  });

  it("never reports while the document is hidden", () => {
    // Arrange
    install();
    setVisibility("hidden");

    // Act
    block(5_000);
    deliverBeat(0);

    // Assert
    expect(stalls).toEqual([]);
  });

  it("stops the heartbeat when stopped", () => {
    // Arrange
    install();

    // Act
    stop?.();
    stop = null;

    // Assert
    expect(beat).toBeNull();
  });
});

