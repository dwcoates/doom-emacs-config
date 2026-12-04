import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { describe, expect, it, vi } from "vitest";
import { WHEEL_QUIET_FRAMES, createWheelQuiet } from "../src/wheel-quiet.js";
import { WALK_HOLD_QUIET_FRAMES } from "../src/scroll.js";
import { frameQueue } from "./frame-queue.js";

/** A count over a hand-run frame queue, and what it reported. */
function arrange() {
  const frames = frameQueue();
  const onQuiet = vi.fn();
  const quiet = createWheelQuiet(onQuiet, frames.frame);
  /** Run N frames. */
  const run = (n: number): void => {
    for (let i = 0; i < n; i += 1) frames.run();
  };
  return { frames, onQuiet, quiet, run };
}

describe("createWheelQuiet", () => {
  it("calls the stream over once the quiet bound passes with no wheel", () => {
    // Arrange
    const { onQuiet, quiet, run } = arrange();
    // Act
    quiet.start();
    run(WHEEL_QUIET_FRAMES);
    // Assert
    expect(onQuiet).toHaveBeenCalledExactlyOnceWith({ framesWaited: WHEEL_QUIET_FRAMES, longestGapFrames: 0 });
  });

  it("does not call the stream over a frame before the bound", () => {
    // Arrange
    const { onQuiet, quiet, run } = arrange();
    // Act
    quiet.start();
    run(WHEEL_QUIET_FRAMES - 1);
    // Assert
    expect(onQuiet).not.toHaveBeenCalled();
  });

  it("restarts the quiet run on a wheel and reports the gap it broke", () => {
    // Arrange
    const { onQuiet, quiet, run } = arrange();
    quiet.start();
    run(WHEEL_QUIET_FRAMES - 1);
    // Act
    quiet.wheeled();
    run(1);
    run(WHEEL_QUIET_FRAMES);
    // Assert
    expect(onQuiet).toHaveBeenCalledExactlyOnceWith({
      framesWaited: 2 * WHEEL_QUIET_FRAMES,
      longestGapFrames: WHEEL_QUIET_FRAMES - 1,
    });
  });

  it("counts a wheel told before the start against its first frame", () => {
    // Arrange
    const { onQuiet, quiet, run } = arrange();
    quiet.wheeled();
    // Act
    quiet.start();
    run(WHEEL_QUIET_FRAMES);
    // Assert
    expect(onQuiet).not.toHaveBeenCalled();
  });

  it("forgets a wheel told before forget", () => {
    // Arrange
    const { onQuiet, quiet, run } = arrange();
    quiet.wheeled();
    quiet.forget();
    // Act
    quiet.start();
    run(WHEEL_QUIET_FRAMES);
    // Assert
    expect(onQuiet).toHaveBeenCalledOnce();
  });

  it("runs nothing more once cancelled", () => {
    // Arrange
    const { frames, onQuiet, quiet, run } = arrange();
    quiet.start();
    // Act
    quiet.cancel();
    run(WHEEL_QUIET_FRAMES);
    // Assert
    expect(onQuiet).not.toHaveBeenCalled();
    expect(frames.pending()).toBe(0);
  });

  it("stops scheduling frames once the stream is over", () => {
    // Arrange
    const { frames, quiet, run } = arrange();
    quiet.start();
    // Act
    run(WHEEL_QUIET_FRAMES);
    // Assert
    expect(frames.pending()).toBe(0);
  });

  it("answers what it has seen so far mid-count", () => {
    // Arrange
    const { quiet, run } = arrange();
    quiet.start();
    // Act
    run(2);
    // Assert
    expect(quiet.stats()).toEqual({ framesWaited: 2, longestGapFrames: 0 });
  });
});

// THE ONE WHEEL-QUIET COUNT: every module that waits for a wheel stream to end
// counts through createWheelQuiet, never a frame count of its own.
describe("the wheel-quiet count's callers", () => {
  it("gives the walk's hold the one bound", () => {
    expect(WALK_HOLD_QUIET_FRAMES).toBe(WHEEL_QUIET_FRAMES);
  });

  it.each(["src/scroll.ts", "src/feed/pinch-zoom.ts"])("%s counts through createWheelQuiet", (file) => {
    // Arrange
    const source = readFileSync(resolve(process.cwd(), file), "utf8");
    // Assert
    expect(source).toContain("createWheelQuiet(");
    expect(source).not.toMatch(/quiet\s*>=\s*WALK_HOLD_QUIET_FRAMES/);
  });
});
