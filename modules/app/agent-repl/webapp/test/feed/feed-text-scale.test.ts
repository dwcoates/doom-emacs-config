// @vitest-environment jsdom
import { afterEach, describe, expect, it, vi } from "vitest";
import {
  FEED_TEXT_LIVE_ATTRIBUTE,
  FEED_TEXT_SCALE_APPLIED,
  FEED_TEXT_SCALE_PROPERTY,
  applyFeedTextScale,
  applyFeedTextScalePush,
  clampScale,
  createFeedTextScale,
  feedTextScaleToMeasure,
  pageFeedTextScale,
} from "../../src/feed/feed-text-scale.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";
import type { PresenceCause } from "../../src/presence.js";

/** The current value of the feed-text-scale custom property. */
function currentScale(): string {
  return document.documentElement.style.getPropertyValue(FEED_TEXT_SCALE_PROPERTY);
}

describe("applyFeedTextScale", () => {
  afterEach(() => {
    document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
  });

  it("writes the scale onto the document element so all feed text re-scales", () => {
    // Act.
    applyFeedTextScale(1.5);

    // Assert.
    expect(currentScale()).toBe("1.5");
  });

  it("keeps the prior scale when handed a non-positive value", () => {
    // Arrange.
    applyFeedTextScale(1.2);

    // Act.
    applyFeedTextScale(0);

    // Assert.
    expect(currentScale()).toBe("1.2");
  });

  it("keeps the prior scale when handed a non-finite value", () => {
    // Arrange.
    applyFeedTextScale(1.2);

    // Act.
    applyFeedTextScale(Number.NaN);

    // Assert.
    expect(currentScale()).toBe("1.2");
  });
});

/** A page's presence the test moves: shown or not, embedded or not. */
function fakePresence(embedded: boolean, shown: boolean) {
  const listeners: ((seen: boolean, cause: PresenceCause) => void)[] = [];
  return {
    embedded,
    shown: () => shown,
    onChange(fn: (seen: boolean, cause: PresenceCause) => void) {
      listeners.push(fn);
      return () => {};
    },
    show() {
      shown = true;
      for (const fn of listeners) fn(true, "host");
    },
  };
}

/** Turns the test grants by hand, counting the asks. */
function fakeTurns() {
  let waiting: (() => void) | null = null;
  let asks = 0;
  return {
    request(run: () => void) {
      asks++;
      waiting = run;
    },
    grant() {
      const run = waiting;
      waiting = null;
      run?.();
    },
    asks: () => asks,
  };
}

describe("createFeedTextScale", () => {
  afterEach(() => {
    document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
  });

  /** A scale over the given presence and turns, with a clock that moves 7ms a read. */
  function scaleOver(presence: ReturnType<typeof fakePresence>, turns: ReturnType<typeof fakeTurns>) {
    let clock = 0;
    return createFeedTextScale({ doc: document, presence, turns, now: () => (clock += 7) });
  }

  it("lands a scale at once on a page the host shows", () => {
    // Arrange
    const scale = scaleOver(fakePresence(true, true), fakeTurns());
    // Act
    scale.apply(1.2);
    // Assert
    expect(currentScale()).toBe("1.2");
  });

  it("lands a scale at once on a page in no host", () => {
    // Arrange
    const scale = scaleOver(fakePresence(false, false), fakeTurns());
    // Act
    scale.apply(1.2);
    // Assert
    expect(currentScale()).toBe("1.2");
  });

  it("holds a hidden page's scale until its turn", () => {
    // Arrange
    const turns = fakeTurns();
    const scale = scaleOver(fakePresence(true, false), turns);
    // Act
    scale.apply(1.2);
    const before = currentScale();
    turns.grant();
    // Assert
    expect([before, currentScale()]).toEqual(["", "1.2"]);
  });

  it("lands only the latest of a hidden page's scales in its turn", () => {
    // Arrange
    const turns = fakeTurns();
    const scale = scaleOver(fakePresence(true, false), turns);
    const landed: string[] = [];
    scale.onApplied(() => landed.push(currentScale()));
    scale.apply(1.2);
    scale.apply(1.3);
    // Act
    turns.grant();
    // Assert
    expect(landed).toEqual(["1.3"]);
  });

  it("lands a hidden page's waiting scale the moment the page is shown", () => {
    // Arrange
    const presence = fakePresence(true, false);
    const turns = fakeTurns();
    const scale = scaleOver(presence, turns);
    scale.apply(1.2);
    // Act
    presence.show();
    const onShow = currentScale();
    turns.grant();
    // Assert — the later turn finds nothing left to land.
    expect([onShow, currentScale()]).toEqual(["1.2", "1.2"]);
  });

  it("lands nothing for the scale the page already shows", () => {
    // Arrange
    const scale = scaleOver(fakePresence(true, true), fakeTurns());
    const landed: string[] = [];
    scale.apply(1.2);
    scale.onApplied(() => landed.push(currentScale()));
    // Act — every sub-feed watch pushes the same value.
    scale.apply(1.2);
    // Assert
    expect(landed).toEqual([]);
  });

  it("asks a hidden page no turn for the scale it already shows", () => {
    // Arrange
    document.documentElement.style.setProperty(FEED_TEXT_SCALE_PROPERTY, "1.2");
    const turns = fakeTurns();
    const scale = scaleOver(fakePresence(true, false), turns);
    // Act
    scale.apply(1.2);
    // Assert
    expect(turns.asks()).toBe(0);
  });

  it("tells a listener after the scale lands", () => {
    // Arrange
    const scale = scaleOver(fakePresence(true, true), fakeTurns());
    const seen: string[] = [];
    scale.onApplied(() => seen.push(currentScale()));
    // Act
    scale.apply(1.4);
    // Assert
    expect(seen).toEqual(["1.4"]);
  });

  it("records a shown page's landing at info with how long it took", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const scale = scaleOver(fakePresence(true, true), fakeTurns());
    // Act
    scale.apply(1.2);
    // Assert
    const record = await forwardedRecord(capture, FEED_TEXT_SCALE_APPLIED);
    expect(record).toMatchObject({ level: { case: "info" }, context: { scale: 1.2, when: "shown", restyle_ms: 7 } });
  });

  it("records a hidden page's landing in its turn at debug", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const turns = fakeTurns();
    const scale = scaleOver(fakePresence(true, false), turns);
    scale.apply(1.2);
    // Act
    turns.grant();
    // Assert
    const record = await forwardedRecord(capture, FEED_TEXT_SCALE_APPLIED);
    expect(record).toMatchObject({ level: { case: "debug" }, context: { scale: 1.2, when: "turn" } });
  });

  it("refuses a non-positive scale, recording it at warn and changing nothing", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const turns = fakeTurns();
    const scale = scaleOver(fakePresence(true, false), turns);
    // Act
    scale.apply(-1);
    // Assert
    const record = await forwardedRecord(capture, "feed.text-scale.invalid");
    expect([record.level.case, currentScale(), turns.asks()]).toEqual(["warn", "", 0]);
  });
});

describe("the feed text zoom's glide ending", () => {
  afterEach(() => {
    document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
  });

  /** A transitionend on the root for PROPERTY. */
  const ended = (property: string): Event => Object.assign(new Event("transitionend"), { propertyName: property });

  it("tells a listener again when the zoom's glide ends", () => {
    // Arrange
    const scale = createFeedTextScale({ doc: document, presence: fakePresence(true, true), turns: fakeTurns(), now: () => 0 });
    let told = 0;
    scale.onApplied(() => told++);
    // Act
    document.documentElement.dispatchEvent(ended(FEED_TEXT_SCALE_PROPERTY));
    // Assert
    expect(told).toBe(1);
  });

  it("tells nothing when another property's transition ends", () => {
    // Arrange
    const scale = createFeedTextScale({ doc: document, presence: fakePresence(true, true), turns: fakeTurns(), now: () => 0 });
    let told = 0;
    scale.onApplied(() => told++);
    // Act
    document.documentElement.dispatchEvent(ended("opacity"));
    // Assert
    expect(told).toBe(0);
  });
});

describe("feedTextScaleToMeasure", () => {
  afterEach(() => {
    document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
    vi.restoreAllMocks();
  });

  /** The root's computed scale reads as DRAWN; its own value is TARGET. */
  function stage(drawn: string, target: string): void {
    if (target !== "") document.documentElement.style.setProperty(FEED_TEXT_SCALE_PROPERTY, target);
    vi.spyOn(window, "getComputedStyle").mockReturnValue({ getPropertyValue: () => drawn } as unknown as CSSStyleDeclaration);
  }

  it.each([
    ["the size drawn now, gliding down", "1.2", "1.1", 1.2],
    ["the size it glides to, gliding up", "1.1", "1.2", 1.2],
    ["the drawn size alone, on a page with no scale of its own", "1", "", 1],
  ])("measures at %s", (_name, drawn, target, want) => {
    // Arrange
    stage(drawn, target);
    // Act + Assert
    expect(feedTextScaleToMeasure(document)).toBe(want);
  });

  it("refuses a scale that reads as no number, recording it through the canonical logger", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    stage("", "");
    // Act
    expect(() => feedTextScaleToMeasure(document)).toThrow(/feed text scale/);
    // Assert
    const record = await forwardedRecord(capture, "feed.text-scale.unreadable");
    expect(record.level.case).toBe("error");
  });
});

// A TRACKPAD PINCH DRAWS THE SCALE LIVE (feed/pinch-zoom.ts): the page draws
// every scale the fingers pass through, clamped to the daemon's range, without
// the glide, and keeps a push that lands mid-pinch rather than drawing it.
describe("createFeedTextScale's live hold", () => {
  afterEach(() => {
    document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
    document.documentElement.removeAttribute(FEED_TEXT_LIVE_ATTRIBUTE);
  });

  const RANGE = { min: 0.5, max: 3 };

  /** A shown page's scale at 1.2, with the daemon's range when RANGED. */
  function shownScale(ranged = true) {
    const scale = createFeedTextScale({ doc: document, presence: fakePresence(true, true), turns: fakeTurns(), now: () => 0 });
    scale.apply(1.2);
    if (ranged) scale.setRange(RANGE);
    return scale;
  }

  it("holds nothing while no range is known yet", () => {
    // Arrange
    const scale = shownScale(false);
    // Act
    const hold = scale.beginLive();
    // Assert
    expect([hold, document.documentElement.hasAttribute(FEED_TEXT_LIVE_ATTRIBUTE)]).toEqual([null, false]);
  });

  it("records a pinch that began before the range at debug", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const scale = shownScale(false);
    // Act
    scale.beginLive();
    // Assert
    const record = await forwardedRecord(capture, "feed.text-scale.live-no-range");
    expect(record.level.case).toBe("debug");
  });

  it("holds from the scale drawn, turning the glide off", () => {
    // Arrange
    const scale = shownScale();
    // Act
    const hold = scale.beginLive();
    // Assert
    expect([hold?.base, hold?.current(), document.documentElement.hasAttribute(FEED_TEXT_LIVE_ATTRIBUTE)]).toEqual([1.2, 1.2, true]);
  });

  it("holds once at a time", () => {
    // Arrange
    const scale = shownScale();
    scale.beginLive();
    // Act
    const second = scale.beginLive();
    // Assert
    expect(second).toBeNull();
  });

  it("draws a live scale at once and tells the listeners", () => {
    // Arrange
    const scale = shownScale();
    const told = vi.fn();
    scale.onApplied(told);
    const hold = scale.beginLive()!;
    // Act
    const drawn = hold.draw(1.5);
    // Assert
    expect([drawn, currentScale(), told.mock.calls.length]).toEqual([1.5, "1.5", 1]);
  });

  it.each([
    { name: "above the max to the max", want: 3, ask: 7 },
    { name: "below the min to the min", want: 0.5, ask: 0.1 },
    { name: "to the thousandth", want: 1.235, ask: 1.23456 },
  ])("clamps a live scale $name", ({ ask, want }) => {
    // Arrange
    const hold = shownScale().beginLive()!;
    // Act
    const drawn = hold.draw(ask);
    // Assert
    expect([drawn, currentScale()]).toEqual([want, String(want)]);
  });

  it("tells nobody for a live scale it already draws", () => {
    // Arrange
    const scale = shownScale();
    const hold = scale.beginLive()!;
    hold.draw(1.5);
    const told = vi.fn();
    scale.onApplied(told);
    // Act
    hold.draw(1.5);
    // Assert
    expect(told).not.toHaveBeenCalled();
  });

  it("keeps a scale pushed mid-pinch rather than drawing it", () => {
    // Arrange
    const scale = shownScale();
    const hold = scale.beginLive()!;
    hold.draw(1.5);
    // Act
    scale.apply(2);
    // Assert
    expect(currentScale()).toBe("1.5");
  });

  it("ends at the scale it settled at, keeping it drawn and the glide back on", () => {
    // Arrange
    const scale = shownScale();
    const hold = scale.beginLive()!;
    hold.draw(1.7);
    // Act
    const settled = hold.end();
    // Assert
    expect([settled, currentScale(), document.documentElement.hasAttribute(FEED_TEXT_LIVE_ATTRIBUTE)]).toEqual([1.7, "1.7", false]);
  });

  it("lets a new pinch hold once the last has ended", () => {
    // Arrange
    const scale = shownScale();
    scale.beginLive()!.end();
    // Act
    const next = scale.beginLive();
    // Assert
    expect(next).not.toBeNull();
  });

  it("draws the daemon's last pushed scale again on a revert", () => {
    // Arrange
    const scale = shownScale();
    const hold = scale.beginLive()!;
    hold.draw(1.7);
    scale.apply(1.3);
    hold.end();
    // Act
    hold.revert();
    // Assert
    expect(currentScale()).toBe("1.3");
  });

  it("releases the hold on a revert made before the end", () => {
    // Arrange
    const scale = shownScale();
    const hold = scale.beginLive()!;
    hold.draw(1.7);
    // Act
    hold.revert();
    // Assert
    expect([currentScale(), document.documentElement.hasAttribute(FEED_TEXT_LIVE_ATTRIBUTE)]).toEqual(["1.2", false]);
  });

  it("refuses a draw after the hold ended, recording it at error", async () => {
    // Arrange
    const capture = captureLogRecords();
    const hold = shownScale().beginLive()!;
    hold.end();
    // Act
    const act = () => hold.draw(1.5);
    // Assert
    expect(act).toThrow(/after the live hold ended/);
    const record = await forwardedRecord(capture, "feed.text-scale.live-ended");
    expect([record.level.case, currentScale()]).toEqual(["error", "1.2"]);
  });

  it("refuses a hold ended twice, recording it at error", async () => {
    // Arrange
    const capture = captureLogRecords();
    const hold = shownScale().beginLive()!;
    hold.end();
    // Act
    const act = () => hold.end();
    // Assert
    expect(act).toThrow(/released twice/);
    const record = await forwardedRecord(capture, "feed.text-scale.live-unbalanced");
    expect(record.level.case).toBe("error");
  });

  it("refuses a range that is no range, recording it at error and keeping the last", async () => {
    // Arrange
    const capture = captureLogRecords();
    const scale = shownScale();
    // Act
    const act = () => scale.setRange({ min: 2, max: 1 });
    // Assert
    expect(act).toThrow(/is no range/);
    const record = await forwardedRecord(capture, "feed.text-scale.range-invalid");
    expect(record.level.case).toBe("error");
    expect(scale.beginLive()!.draw(5)).toBe(RANGE.max);
  });

  it("refuses a pinch on a page whose scale reads as no number, recording it at error", async () => {
    // Arrange
    const capture = captureLogRecords();
    const scale = shownScale();
    document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
    // Act
    const act = () => scale.beginLive();
    // Assert
    expect(act).toThrow(/reads as no number/);
    const record = await forwardedRecord(capture, "feed.text-scale.live-unreadable");
    expect(record.level.case).toBe("error");
  });
});

describe("applyFeedTextScalePush", () => {
  afterEach(() => {
    document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
    document.documentElement.removeAttribute(FEED_TEXT_LIVE_ATTRIBUTE);
  });

  it("lands the push's scale and gives the page's pinch its range", () => {
    // Act
    applyFeedTextScalePush({ scale: 1.4, minScale: 0.5, maxScale: 2 });
    const hold = pageFeedTextScale(document).beginLive();
    const drawn = hold?.draw(9);
    hold?.end();
    // Assert
    expect([hold?.base, drawn]).toEqual([1.4, 2]);
  });
});

describe("clampScale", () => {
  it.each([
    { name: "inside the range is kept", scale: 1.25, want: 1.25 },
    { name: "above the max is the max", scale: 4, want: 3 },
    { name: "below the min is the min", scale: 0.2, want: 0.5 },
    { name: "is rounded to the thousandth", scale: 1.0004, want: 1 },
  ])("$name", ({ scale, want }) => {
    expect(clampScale(scale, { min: 0.5, max: 3 })).toBe(want);
  });
});
