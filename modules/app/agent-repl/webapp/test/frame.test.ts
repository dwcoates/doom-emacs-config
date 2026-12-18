// The one way a page module waits for the next animation frame. See
// src/frame.ts.
import { readFileSync } from "node:fs";
import { afterEach, describe, expect, it, vi } from "vitest";

import { nextFrame, oncePerFrame } from "../src/frame.js";
import { frameQueue } from "./frame-queue.js";

/** Stub the page's frame scheduler; answers the callbacks it was handed. */
function stubFrames(): FrameRequestCallback[] {
  const queued: FrameRequestCallback[] = [];
  vi.stubGlobal("requestAnimationFrame", (callback: FrameRequestCallback) => {
    queued.push(callback);
    return queued.length;
  });
  return queued;
}

afterEach(() => {
  vi.unstubAllGlobals();
});

describe("nextFrame", () => {
  it("runs nothing before the frame", () => {
    // Arrange
    stubFrames();
    let ran = false;

    // Act
    nextFrame(() => {
      ran = true;
    });

    // Assert
    expect(ran).toBe(false);
  });

  it("runs the callback at the next frame", () => {
    // Arrange
    const queued = stubFrames();
    let ran = 0;
    nextFrame(() => {
      ran += 1;
    });

    // Act
    queued[0](16);

    // Assert
    expect(ran).toBe(1);
  });

  it("hands the callback nothing, not the frame's timestamp", () => {
    // Arrange
    const queued = stubFrames();
    let handed: unknown[] = [];
    nextFrame((...args: unknown[]) => {
      handed = args;
    });

    // Act
    queued[0](16);

    // Assert
    expect(handed).toEqual([]);
  });
});

describe("oncePerFrame", () => {
  it("runs nothing before the frame", () => {
    // Arrange
    const frames = frameQueue();
    const fn = vi.fn();
    const ask = oncePerFrame(frames.frame, fn);
    // Act
    ask();
    // Assert
    expect(fn).not.toHaveBeenCalled();
  });

  it("runs once at the next frame however many times it was asked", () => {
    // Arrange
    const frames = frameQueue();
    const fn = vi.fn();
    const ask = oncePerFrame(frames.frame, fn);
    // Act
    ask();
    ask();
    ask();
    frames.run();
    // Assert
    expect([frames.asked(), fn.mock.calls.length]).toEqual([1, 1]);
  });

  it("runs again at a later frame when asked after the last one ran", () => {
    // Arrange
    const frames = frameQueue();
    const fn = vi.fn();
    const ask = oncePerFrame(frames.frame, fn);
    ask();
    frames.run();
    // Act
    ask();
    frames.run();
    // Assert
    expect(fn.mock.calls.length).toBe(2);
  });

  it("puts an ask made while it runs on the next frame", () => {
    // Arrange
    const frames = frameQueue();
    let runs = 0;
    const ask = oncePerFrame(frames.frame, () => {
      runs += 1;
      if (runs === 1) ask();
    });
    ask();
    // Act
    frames.run();
    const afterFirst = runs;
    frames.run();
    // Assert
    expect([afterFirst, runs]).toEqual([1, 2]);
  });
});

// THE CALL SITES SHARE ONE COALESCER: a module that hand-rolls its own
// "scheduled" flag around a frame would pass its own tests while drifting
// from `oncePerFrame`, so its call sites are scanned for it.
describe("oncePerFrame's call sites", () => {
  it.each(["src/feed/feed-text-scale.ts", "src/bubble/body.ts", "src/sidebar/sidebar.ts"])(
    "%s coalesces its frames through oncePerFrame",
    (path) => {
      // Arrange
      const source = readFileSync(new URL(`../${path}`, import.meta.url), "utf8");
      // Act
      const shared = /oncePerFrame\(/.test(source);
      const handRolled = /let (scheduled|framed) = false/.test(source);
      // Assert
      expect([shared, handRolled]).toEqual([true, false]);
    },
  );
});
