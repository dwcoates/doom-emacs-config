/**
 * THE ONE WHEEL-QUIET COUNT: every module that waits for a wheel stream to end
 * counts through createWheelQuiet, never a frame count of its own.
 */
import { describe, expect, it } from "vitest";
import { WHEEL_QUIET_FRAMES } from "../src/wheel-quiet.js";
import { WALK_HOLD_QUIET_FRAMES } from "../src/scroll.js";
import scrollSource from "../src/scroll.ts?raw";
import pinchZoomSource from "../src/feed/pinch-zoom.ts?raw";

describe("the wheel-quiet count's callers", () => {
  it("gives the walk's hold the one bound", () => {
    expect(WALK_HOLD_QUIET_FRAMES).toBe(WHEEL_QUIET_FRAMES);
  });

  it.each([
    ["src/scroll.ts", scrollSource],
    ["src/feed/pinch-zoom.ts", pinchZoomSource],
  ])("%s counts through createWheelQuiet", (_file, source) => {
    expect(source).toContain("createWheelQuiet(");
    expect(source).not.toMatch(/quiet\s*>=\s*WALK_HOLD_QUIET_FRAMES/);
  });
});
