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
  type FeedTextScale,
} from "../../src/feed/feed-text-scale.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";
import type { PresenceCause } from "../../src/presence.js";
import { frameQueue, type FrameQueue } from "../frame-queue.js";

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

describe("createFeedTextScale", () => {
  afterEach(() => {
    document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
  });

  /** A scale over the given presence, with a clock that moves 7ms a read. */
  function scaleOver(presence: ReturnType<typeof fakePresence>) {
    let clock = 0;
    return createFeedTextScale({ doc: document, presence, now: () => (clock += 7), frame: frameQueue().frame });
  }

  it("lands a scale at once on a page the host shows", () => {
    // Arrange
    const scale = scaleOver(fakePresence(true, true));
    // Act
    scale.apply(1.2);
    // Assert
    expect(currentScale()).toBe("1.2");
  });

  it("lands a scale at once on a page in no host", () => {
    // Arrange
    const scale = scaleOver(fakePresence(false, false));
    // Act
    scale.apply(1.2);
    // Assert
    expect(currentScale()).toBe("1.2");
  });

  it("holds a hidden page's scale until it is shown", () => {
    // Arrange
    const presence = fakePresence(true, false);
    const scale = scaleOver(presence);
    // Act
    scale.apply(1.2);
    const hidden = currentScale();
    presence.show();
    // Assert
    expect([hidden, currentScale()]).toEqual(["", "1.2"]);
  });

  it("lands only the latest of a hidden page's scales when it is shown", () => {
    // Arrange
    const presence = fakePresence(true, false);
    const scale = scaleOver(presence);
    const landed: string[] = [];
    scale.onApplied(() => landed.push(currentScale()));
    scale.apply(1.2);
    scale.apply(1.3);
    // Act
    presence.show();
    // Assert
    expect(landed).toEqual(["1.3"]);
  });

  it("lands nothing for the scale the page already shows", () => {
    // Arrange
    const scale = scaleOver(fakePresence(true, true));
    const landed: string[] = [];
    scale.apply(1.2);
    scale.onApplied(() => landed.push(currentScale()));
    // Act — every sub-feed watch pushes the same value.
    scale.apply(1.2);
    // Assert
    expect(landed).toEqual([]);
  });

  it("lands nothing on show for a hidden page's scale it already shows", () => {
    // Arrange
    document.documentElement.style.setProperty(FEED_TEXT_SCALE_PROPERTY, "1.2");
    const presence = fakePresence(true, false);
    const scale = scaleOver(presence);
    const landed: string[] = [];
    scale.onApplied(() => landed.push(currentScale()));
    scale.apply(1.2);
    // Act
    presence.show();
    // Assert
    expect(landed).toEqual([]);
  });

  it("tells a listener after the scale lands", () => {
    // Arrange
    const scale = scaleOver(fakePresence(true, true));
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
    const scale = scaleOver(fakePresence(true, true));
    // Act
    scale.apply(1.2);
    // Assert
    const record = await forwardedRecord(capture, FEED_TEXT_SCALE_APPLIED);
    expect(record).toMatchObject({ level: { case: "info" }, context: { scale: 1.2, when: "shown", restyle_ms: 7 } });
  });

  it("records a hidden page's landing on its show at info", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const presence = fakePresence(true, false);
    const scale = scaleOver(presence);
    scale.apply(1.2);
    // Act
    presence.show();
    // Assert
    const record = await forwardedRecord(capture, FEED_TEXT_SCALE_APPLIED);
    expect(record).toMatchObject({ level: { case: "info" }, context: { scale: 1.2, when: "on-show" } });
  });

  it("refuses a non-positive scale, recording it at warn and changing nothing", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const scale = scaleOver(fakePresence(true, true));
    // Act
    scale.apply(-1);
    // Assert
    const record = await forwardedRecord(capture, "feed.text-scale.invalid");
    expect([record.level.case, currentScale()]).toEqual(["warn", ""]);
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
    const scale = createFeedTextScale({ doc: document, presence: fakePresence(true, true), now: () => 0, frame: frameQueue().frame });
    let told = 0;
    scale.onApplied(() => told++);
    // Act
    document.documentElement.dispatchEvent(ended(FEED_TEXT_SCALE_PROPERTY));
    // Assert
    expect(told).toBe(1);
  });

  it("tells nothing when another property's transition ends", () => {
    // Arrange
    const scale = createFeedTextScale({ doc: document, presence: fakePresence(true, true), now: () => 0, frame: frameQueue().frame });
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
// the scale the fingers reach once a frame, clamped to the daemon's range,
// without the glide, keeps a push that lands mid-pinch rather than drawing it,
// and tells whatever drew to the scale once, when the pinch ends.
describe("createFeedTextScale's live hold", () => {
  afterEach(() => {
    document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
    document.documentElement.removeAttribute(FEED_TEXT_LIVE_ATTRIBUTE);
  });

  const RANGE = { min: 0.5, max: 3 };

  /** The frames the live scale is written at, run by hand. */
  let frames: FrameQueue;

  /** A shown page's scale at 1.2, with the daemon's range when RANGED. */
  function shownScale(ranged = true) {
    frames = frameQueue();
    const scale = createFeedTextScale({ doc: document, presence: fakePresence(true, true), now: () => 0, frame: frames.frame });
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

  it("draws a live scale at the next frame, not before", () => {
    // Arrange
    const hold = shownScale().beginLive()!;
    // Act
    const answered = hold.draw(1.5);
    const before = currentScale();
    frames.run();
    // Assert
    expect([answered, hold.current(), before, currentScale()]).toEqual([1.5, 1.5, "1.2", "1.5"]);
  });

  it("writes only the latest of a frame's live scales, in one frame", () => {
    // Arrange
    const hold = shownScale().beginLive()!;
    // Act
    hold.draw(1.3);
    hold.draw(1.4);
    hold.draw(1.5);
    frames.run();
    // Assert
    expect([frames.asked(), currentScale()]).toEqual([1, "1.5"]);
  });

  it("asks for another frame once a frame has written", () => {
    // Arrange
    const hold = shownScale().beginLive()!;
    hold.draw(1.3);
    frames.run();
    // Act
    hold.draw(1.4);
    frames.run();
    // Assert
    expect([frames.asked(), currentScale()]).toEqual([2, "1.4"]);
  });

  it("tells the listeners nothing while the fingers move", () => {
    // Arrange
    const scale = shownScale();
    const told = vi.fn();
    scale.onApplied(told);
    const hold = scale.beginLive()!;
    // Act
    hold.draw(1.5);
    frames.run();
    hold.draw(1.7);
    frames.run();
    // Assert
    expect(told).not.toHaveBeenCalled();
  });

  it.each([
    { name: "above the max to the max", want: 3, ask: 7 },
    { name: "below the min to the min", want: 0.5, ask: 0.1 },
    { name: "to the thousandth", want: 1.235, ask: 1.23456 },
  ])("clamps a live scale $name", ({ ask, want }) => {
    // Arrange
    const hold = shownScale().beginLive()!;
    // Act
    const answered = hold.draw(ask);
    frames.run();
    // Assert
    expect([answered, currentScale()]).toEqual([want, String(want)]);
  });

  it("tells the live-frame listeners after each frame writes a new scale, at that scale", () => {
    // Arrange
    const scale = shownScale();
    const seen: (number | null)[] = [];
    scale.onLiveFrame(() => seen.push(scale.liveScale()));
    const hold = scale.beginLive()!;
    // Act
    hold.draw(1.5);
    frames.run();
    hold.draw(1.7);
    frames.run();
    // Assert
    expect(seen).toEqual([1.5, 1.7]);
  });

  it("tells the live-frame listeners nothing at a frame that writes no new scale", () => {
    // Arrange
    const scale = shownScale();
    const told = vi.fn();
    scale.onLiveFrame(told);
    const hold = scale.beginLive()!;
    // Act
    hold.draw(1.2);
    frames.run();
    // Assert
    expect(told).not.toHaveBeenCalled();
  });

  it("tells the live-frame listeners nothing when the pinch ends", () => {
    // Arrange
    const scale = shownScale();
    const told = vi.fn();
    scale.onLiveFrame(told);
    const hold = scale.beginLive()!;
    hold.draw(1.5);
    // Act
    hold.end();
    frames.run();
    // Assert
    expect(told).not.toHaveBeenCalled();
  });

  it.each([
    { name: "no live scale before a pinch", act: () => {}, want: null },
    { name: "the scale drawn when the pinch began", act: (s: FeedTextScale) => s.beginLive(), want: 1.2 },
    {
      name: "no live scale once the pinch ends",
      act: (s: FeedTextScale) => {
        const hold = s.beginLive()!;
        hold.draw(1.5);
        frames.run();
        hold.end();
      },
      want: null,
    },
    { name: "no live scale once the pinch is reverted", act: (s: FeedTextScale) => s.beginLive()!.revert(), want: null },
  ])("answers $name", ({ act, want }) => {
    // Arrange
    const scale = shownScale();
    // Act
    act(scale);
    // Assert
    expect(scale.liveScale()).toBe(want);
  });

  it("answers the live scale a frame wrote, not one still waiting for its frame", () => {
    // Arrange
    const scale = shownScale();
    const hold = scale.beginLive()!;
    hold.draw(1.5);
    frames.run();
    // Act
    hold.draw(1.7);
    // Assert
    expect(scale.liveScale()).toBe(1.5);
  });

  it("keeps a scale pushed mid-pinch rather than drawing it", () => {
    // Arrange
    const scale = shownScale();
    const hold = scale.beginLive()!;
    hold.draw(1.5);
    frames.run();
    // Act
    scale.apply(2);
    // Assert
    expect(currentScale()).toBe("1.5");
  });

  it("ends at the scale it settled at, drawn at once with the glide back on", () => {
    // Arrange
    const scale = shownScale();
    const hold = scale.beginLive()!;
    hold.draw(1.7);
    // Act
    const settled = hold.end();
    // Assert
    expect([settled, currentScale(), document.documentElement.hasAttribute(FEED_TEXT_LIVE_ATTRIBUTE)]).toEqual([1.7, "1.7", false]);
  });

  it("tells the listeners once when the pinch ends, at the settled scale", () => {
    // Arrange
    const scale = shownScale();
    const seen: string[] = [];
    scale.onApplied(() => seen.push(currentScale()));
    const hold = scale.beginLive()!;
    hold.draw(1.5);
    frames.run();
    hold.draw(1.7);
    // Act
    hold.end();
    // Assert
    expect(seen).toEqual(["1.7"]);
  });

  it("tells nobody when the pinch ends where it began", () => {
    // Arrange
    const scale = shownScale();
    const told = vi.fn();
    scale.onApplied(told);
    const hold = scale.beginLive()!;
    hold.draw(1.5);
    frames.run();
    hold.draw(1.2);
    // Act
    hold.end();
    // Assert
    expect([told.mock.calls.length, currentScale()]).toEqual([0, "1.2"]);
  });

  it("writes nothing at a frame that comes after the pinch was reverted", () => {
    // Arrange
    const hold = shownScale().beginLive()!;
    hold.draw(1.7);
    hold.revert();
    // Act
    frames.run();
    // Assert
    expect(currentScale()).toBe("1.2");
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
    frames.run();
    // Act
    hold.revert();
    // Assert
    expect([currentScale(), document.documentElement.hasAttribute(FEED_TEXT_LIVE_ATTRIBUTE)]).toEqual(["1.2", false]);
  });

  it("tells the listeners on a revert to a pushed scale the page already draws", () => {
    // Arrange
    const scale = shownScale();
    const hold = scale.beginLive()!;
    scale.apply(1.5);
    hold.draw(1.5);
    frames.run();
    const told = vi.fn();
    scale.onApplied(told);
    // Act
    hold.revert();
    // Assert
    expect([told.mock.calls.length, currentScale()]).toEqual([1, "1.5"]);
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
