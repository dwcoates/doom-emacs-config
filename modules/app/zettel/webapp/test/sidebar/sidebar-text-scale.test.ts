// @vitest-environment jsdom
/** sidebar-text-scale — the sidebar's surface of the shared zoom. */
import { afterEach, describe, expect, it } from "vitest";
import {
  RAIL_ON_SCREEN,
  SIDEBAR_TEXT_LIVE_ATTRIBUTE,
  SIDEBAR_TEXT_SCALE_PROPERTY,
  SIDEBAR_TEXT_SCALE_SURFACE,
  createSidebarTextScale,
} from "../../src/sidebar/sidebar-text-scale.js";
import { FEED_TEXT_SCALE_PROPERTY, FEED_TEXT_SCALE_SURFACE } from "../../src/feed/feed-text-scale.js";
import { frameQueue } from "../frame-queue.js";

afterEach(() => {
  document.documentElement.style.removeProperty(SIDEBAR_TEXT_SCALE_PROPERTY);
  document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
});

/** The value the page's root holds for PROPERTY. */
function value(property: string): string {
  return document.documentElement.style.getPropertyValue(property);
}

describe("the sidebar's zoom surface", () => {
  it("is its own property and live attribute, apart from the feed's", () => {
    // Act / Assert
    expect(SIDEBAR_TEXT_SCALE_SURFACE).toEqual({
      name: "sidebar",
      property: "--sidebar-text-scale",
      liveAttribute: "data-sidebar-text-live",
    });
    expect([SIDEBAR_TEXT_SCALE_SURFACE.property === FEED_TEXT_SCALE_SURFACE.property, SIDEBAR_TEXT_LIVE_ATTRIBUTE === FEED_TEXT_SCALE_SURFACE.liveAttribute]).toEqual([false, false]);
  });
});

describe("createSidebarTextScale", () => {
  it("writes a pushed scale onto the sidebar's property, leaving the feed's", () => {
    // Arrange
    const scale = createSidebarTextScale({ doc: document, presence: RAIL_ON_SCREEN, now: () => 0, frame: frameQueue().frame });
    // Act
    scale.apply(1.6);
    // Assert
    expect([value(SIDEBAR_TEXT_SCALE_PROPERTY), value(FEED_TEXT_SCALE_PROPERTY)]).toEqual(["1.6", ""]);
  });
});

describe("RAIL_ON_SCREEN", () => {
  it("is a page shown now and never hidden, so a push lands the moment it arrives", () => {
    // Act
    const unsubscribe = RAIL_ON_SCREEN.onChange(() => undefined);
    // Assert
    expect([RAIL_ON_SCREEN.shown(), RAIL_ON_SCREEN.embedded, typeof unsubscribe]).toEqual([true, false, "function"]);
  });
});
