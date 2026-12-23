/**
 * test/worker-timers.ts: the timers one file left behind never reach the next.
 */
import { describe, expect, it, vi } from "vitest";
import { restoreWorkerTimers } from "./worker-timers.js";

/** What a file leaves when it spies on NAME under a fake clock and vitest restores the spy after it. */
function leaveDeadTimer(name: "setTimeout" | "clearTimeout" | "setInterval" | "clearInterval"): void {
  vi.useFakeTimers();
  vi.spyOn(globalThis, name);
  vi.useRealTimers();
  vi.restoreAllMocks();
}

describe("restoreWorkerTimers", () => {
  it.each(["setTimeout", "clearTimeout", "setInterval", "clearInterval"] as const)(
    "puts the worker's own %s back over a dead fake one",
    (name) => {
      // Arrange
      const real: unknown = Reflect.get(globalThis, name);
      leaveDeadTimer(name);
      const left: unknown = Reflect.get(globalThis, name);

      // Act
      restoreWorkerTimers();

      // Assert: the leak was real, and it is gone.
      expect([left === real, Reflect.get(globalThis, name) === real]).toEqual([false, true]);
    },
  );

  it("leaves the worker's own timers as they stand", () => {
    // Arrange
    const real: unknown = Reflect.get(globalThis, "setTimeout");

    // Act
    restoreWorkerTimers();

    // Assert
    expect(Reflect.get(globalThis, "setTimeout")).toBe(real);
  });
});
