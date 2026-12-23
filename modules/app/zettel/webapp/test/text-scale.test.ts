// @vitest-environment jsdom
/**
 * text-scale — the one zoom every surface shares. The feed's surface is
 * driven at length by test/feed/feed-text-scale.test.ts; these pin what the
 * surface itself decides: the property written, the live attribute worn, the
 * operations recorded, and that two surfaces on one page never touch each
 * other's zoom.
 */
import { afterEach, describe, expect, it } from "vitest";
import {
  applyTextScalePush,
  createTextScale,
  textScaleApplied,
  type TextScaleSurface,
} from "../src/text-scale.js";
import { captureLogRecords, forwardedRecord } from "./log-capture.js";
import { frameQueue } from "./frame-queue.js";

const SURFACE: TextScaleSurface = { name: "sidebar", property: "--test-text-scale", liveAttribute: "data-test-text-live" };
const OTHER: TextScaleSurface = { name: "feed", property: "--other-text-scale", liveAttribute: "data-other-text-live" };

/** A shown page's scale for SURFACE_, drawing on PAINT's frames. */
function scaleFor(surface: TextScaleSurface, paint = frameQueue()) {
  return createTextScale({
    surface,
    doc: document,
    presence: { embedded: false, shown: () => true, onChange: () => () => undefined },
    now: () => 0,
    frame: paint.frame,
  });
}

/** The value DOC's root holds for PROPERTY. */
function value(property: string): string {
  return document.documentElement.style.getPropertyValue(property);
}

afterEach(() => {
  for (const surface of [SURFACE, OTHER]) {
    document.documentElement.style.removeProperty(surface.property);
    document.documentElement.removeAttribute(surface.liveAttribute);
  }
});

describe("createTextScale", () => {
  it("writes a pushed scale onto the surface's own property", () => {
    // Arrange
    const scale = scaleFor(SURFACE);
    // Act
    scale.apply(1.3);
    // Assert
    expect(value(SURFACE.property)).toBe("1.3");
  });

  it("leaves another surface's property alone", () => {
    // Arrange
    const scale = scaleFor(SURFACE);
    scaleFor(OTHER).apply(2);
    // Act
    scale.apply(1.3);
    // Assert
    expect([value(SURFACE.property), value(OTHER.property)]).toEqual(["1.3", "2"]);
  });

  it("wears the surface's live attribute while a pinch holds it, and drops it at the end", () => {
    // Arrange
    const paint = frameQueue();
    const scale = scaleFor(SURFACE, paint);
    scale.apply(1);
    scale.setRange({ min: 0.5, max: 3 });
    const hold = scale.beginLive();
    if (hold === null) throw new Error("no hold");
    hold.draw(1.5);
    paint.drain();
    const during = [document.documentElement.hasAttribute(SURFACE.liveAttribute), value(SURFACE.property)];
    // Act
    const settled = hold.end();
    // Assert
    expect([during, settled, document.documentElement.hasAttribute(SURFACE.liveAttribute)]).toEqual([[true, "1.5"], 1.5, false]);
  });

  it("records a landing under the surface's own operation", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const scale = scaleFor(SURFACE);
    // Act
    scale.apply(1.2);
    // Assert
    const record = await forwardedRecord(capture, textScaleApplied("sidebar"));
    expect(record).toMatchObject({ level: { case: "info" }, context: { scale: 1.2, when: "shown" } });
  });

  it("records a scale that is no size under the surface's own operation", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const scale = scaleFor(SURFACE);
    // Act
    scale.apply(0);
    // Assert
    const record = await forwardedRecord(capture, "sidebar.text-scale.invalid");
    expect([record.level.case, value(SURFACE.property)]).toEqual(["warn", ""]);
  });
});

describe("textScaleApplied", () => {
  it.each([
    ["feed", "feed.text-scale.applied"],
    ["sidebar", "sidebar.text-scale.applied"],
  ] as const)("names %s's landing %s", (surface, operation) => {
    // Act / Assert
    expect(textScaleApplied(surface)).toBe(operation);
  });
});

describe("applyTextScalePush", () => {
  it("takes the push's range before its scale, so a pinch clamps to it", () => {
    // Arrange
    const paint = frameQueue();
    const scale = scaleFor(SURFACE, paint);
    // Act
    applyTextScalePush(scale, { scale: 1.1, minScale: 0.5, maxScale: 2 });
    const hold = scale.beginLive();
    hold?.draw(9);
    paint.drain();
    // Assert
    expect([hold === null, value(SURFACE.property)]).toEqual([false, "2"]);
  });
});
