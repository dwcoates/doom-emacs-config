import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { DEFAULT_TICK_MS, createTicker, sameLocalDate } from "../src/clock.js";
import { createQuiet } from "../src/quiet.js";
import { mergedToday } from "../src/sidebar/row.js";

beforeEach(() => {
  vi.useFakeTimers();
});
afterEach(() => {
  // Before the real clock is back: a spy on a timer put back later puts the fake one back.
  vi.restoreAllMocks();
  vi.useRealTimers();
});

describe("createTicker under the lid-closed quiet state", () => {
  it("stops ticking while the quiet state stands", () => {
    // Arrange
    const quiet = createQuiet();
    const ticker = createTicker(1000, quiet);
    const fn = vi.fn();
    ticker.subscribe(fn);

    // Act
    quiet.set(true);
    vi.advanceTimersByTime(5000);

    // Assert
    expect(fn).not.toHaveBeenCalled();
  });

  it("steps every subscriber once when the quiet state ends, then ticks again", () => {
    // Arrange
    const quiet = createQuiet();
    const ticker = createTicker(1000, quiet);
    const fn = vi.fn();
    ticker.subscribe(fn);
    quiet.set(true);
    vi.advanceTimersByTime(5000);

    // Act
    quiet.set(false);
    vi.advanceTimersByTime(1000);

    // Assert: one step at once, one interval after; the missed ones never come.
    expect(fn).toHaveBeenCalledTimes(2);
  });

  it("starts no interval for a subscriber that arrives while quiet", () => {
    // Arrange
    const quiet = createQuiet();
    quiet.set(true);
    const ticker = createTicker(1000, quiet);
    const fn = vi.fn();

    // Act
    ticker.subscribe(fn);
    vi.advanceTimersByTime(3000);

    // Assert
    expect(fn).not.toHaveBeenCalled();
  });

  it("steps nobody when the quiet state ends with no subscriber", () => {
    // Arrange
    const quiet = createQuiet();
    const ticker = createTicker(1000, quiet);
    const fn = vi.fn();
    ticker.subscribe(fn)();
    quiet.set(true);

    // Act
    quiet.set(false);
    vi.advanceTimersByTime(3000);

    // Assert
    expect(fn).not.toHaveBeenCalled();
  });
});

describe("createTicker", () => {
  it("ticks a subscriber once per interval", () => {
    // ARRANGE
    const ticker = createTicker(1000);
    const fn = vi.fn();
    ticker.subscribe(fn);
    // ACT
    vi.advanceTimersByTime(1000);
    // ASSERT
    expect(fn).toHaveBeenCalledOnce();
  });

  it("ticks repeatedly, not once", () => {
    const ticker = createTicker(1000);
    const fn = vi.fn();
    ticker.subscribe(fn);
    vi.advanceTimersByTime(3000);
    expect(fn).toHaveBeenCalledTimes(3);
  });

  it("does not tick before its interval elapses", () => {
    const ticker = createTicker(1000);
    const fn = vi.fn();
    ticker.subscribe(fn);
    vi.advanceTimersByTime(999);
    expect(fn).not.toHaveBeenCalled();
  });

  it("hands the subscriber the current instant", () => {
    vi.setSystemTime(new Date(1_700_000_000_000));
    const ticker = createTicker(1000);
    const seen: number[] = [];
    ticker.subscribe((now) => seen.push(now));
    vi.advanceTimersByTime(1000);
    expect(seen).toEqual([1_700_000_001_000]);
  });

  it("hands EVERY subscriber the same instant, so the page steps together", () => {
    const ticker = createTicker(1000);
    const a: number[] = [];
    const b: number[] = [];
    ticker.subscribe((now) => a.push(now));
    ticker.subscribe((now) => b.push(now));
    vi.advanceTimersByTime(1000);
    expect(a).toEqual(b);
  });

  it("runs ONE interval for many subscribers", () => {
    const spy = vi.spyOn(globalThis, "setInterval");
    const ticker = createTicker(1000);
    ticker.subscribe(() => {});
    ticker.subscribe(() => {});
    ticker.subscribe(() => {});
    expect(spy).toHaveBeenCalledOnce();
  });

  it("starts no interval before the first subscriber", () => {
    const spy = vi.spyOn(globalThis, "setInterval");
    createTicker(1000);
    expect(spy).not.toHaveBeenCalled();
  });

  it("stops ticking a subscriber that unsubscribed", () => {
    const ticker = createTicker(1000);
    const fn = vi.fn();
    ticker.subscribe(fn)();
    vi.advanceTimersByTime(3000);
    expect(fn).not.toHaveBeenCalled();
  });

  it("keeps ticking the others when one unsubscribes", () => {
    const ticker = createTicker(1000);
    const kept = vi.fn();
    ticker.subscribe(() => {})();
    ticker.subscribe(kept);
    vi.advanceTimersByTime(1000);
    expect(kept).toHaveBeenCalledOnce();
  });

  it("stops the interval when the LAST subscriber leaves", () => {
    const spy = vi.spyOn(globalThis, "clearInterval");
    const ticker = createTicker(1000);
    ticker.subscribe(() => {})();
    expect(spy).toHaveBeenCalledOnce();
  });

  it("does not stop the interval while a subscriber remains", () => {
    const ticker = createTicker(1000);
    const kept = vi.fn();
    ticker.subscribe(kept);
    ticker.subscribe(() => {})();
    vi.advanceTimersByTime(1000);
    expect(kept).toHaveBeenCalledOnce();
  });

  it("restarts the interval when a subscriber arrives after the last one left", () => {
    const ticker = createTicker(1000);
    ticker.subscribe(() => {})();
    const fn = vi.fn();
    ticker.subscribe(fn);
    vi.advanceTimersByTime(1000);
    expect(fn).toHaveBeenCalledOnce();
  });

  it("ignores a second call to the same unsubscriber", () => {
    const ticker = createTicker(1000);
    const kept = vi.fn();
    const unsubscribe = ticker.subscribe(() => {});
    ticker.subscribe(kept);
    unsubscribe();
    unsubscribe();
    vi.advanceTimersByTime(1000);
    expect(kept).toHaveBeenCalledOnce();
  });

  it("survives a subscriber that unsubscribes from inside its own tick", () => {
    const ticker = createTicker(1000);
    const unsubscribe = ticker.subscribe(() => unsubscribe());
    expect(() => vi.advanceTimersByTime(1000)).not.toThrow();
  });

  it("reads the current instant without waiting for a tick", () => {
    vi.setSystemTime(new Date(1_700_000_000_000));
    expect(createTicker(1000).now()).toBe(1_700_000_000_000);
  });

  it("defaults to a one-second step, the finest unit anything renders", () => {
    const ticker = createTicker();
    const fn = vi.fn();
    ticker.subscribe(fn);
    vi.advanceTimersByTime(DEFAULT_TICK_MS);
    expect(fn).toHaveBeenCalledOnce();
  });
});

describe("sameLocalDate", () => {
  /** Local midnight beginning 2023-11-14, whatever zone the suite runs in. */
  const midnight = new Date(2023, 10, 14).getTime();

  it.each([
    { name: "the same instant", a: midnight + 5, b: midnight + 5, want: true },
    { name: "midnight and the last millisecond of its day", a: midnight, b: midnight + 86_400_000 - 1, want: true },
    { name: "the last millisecond of yesterday", a: midnight - 1, b: midnight, want: false },
    { name: "the same day of another month", a: midnight, b: new Date(2023, 9, 14).getTime(), want: false },
    { name: "the same day of another year", a: midnight, b: new Date(2022, 10, 14).getTime(), want: false },
  ])("decides $name by the local calendar date", ({ a, b, want }) => {
    // Act + Assert
    expect(sameLocalDate(a, b)).toBe(want);
  });

  it("is the test a merge of today is decided by", () => {
    // Arrange
    const pairs = [
      [midnight, midnight + 3_600_000],
      [midnight - 1, midnight],
    ];
    // Act + Assert
    expect(pairs.map(([a, b]) => mergedToday(a, b))).toEqual(pairs.map(([a, b]) => sameLocalDate(a, b)));
  });
});
