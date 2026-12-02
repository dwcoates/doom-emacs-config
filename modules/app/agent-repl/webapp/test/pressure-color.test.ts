import { describe, expect, it } from "vitest";
import { MalformedView } from "../src/rpc/malformed.js";
import { coldGateFigureColor, coldGatePercentColor, paceColor, pressurePercentColor, windowFillPercent } from "../src/pressure-color.js";

describe("pressurePercentColor", () => {
  // The hue is the first field of the `hsl(H S% L%)` string.
  const hueOf = (color: string): number => Number(/^hsl\((\d+)\s/.exec(color)?.[1]);

  it.each([
    ["flat green well below 15", 5, 140],
    ["still green at 15", 15, 140],
    ["yellow at 30 (300k of 1M)", 30, 60],
    ["halfway between yellow and orange at 40", 40, 45],
    ["orange at 50 (500k of 1M)", 50, 30],
    ["halfway between orange and red at 62.5", 62.5, 15],
    ["red at 75 (750k of 1M)", 75, 0],
    ["red at 100", 100, 0],
  ])("is %s", (_name, percent, hue) => {
    expect(hueOf(pressurePercentColor(percent))).toBe(hue);
  });
});

describe("coldGatePercentColor", () => {
  const hueOf = (color: string): number => Number(/^hsl\((\d+)\s/.exec(color)?.[1]);

  it.each([
    ["green at 19", 19, 140],
    ["still green at 20", 20, 140],
    ["blended between green and yellow at 27", 27, 103],
    ["yellow at 35", 35, 60],
    ["blended between yellow and orange at 40", 40, 50],
    ["orange at 50", 50, 30],
    ["blended between orange and red at 60", 60, 15],
    ["red at 70", 70, 0],
    ["red past 70", 95, 0],
  ])("is %s", (_name, percent, hue) => {
    // Act / Assert
    expect(hueOf(coldGatePercentColor(percent))).toBe(hue);
  });
});

describe("windowFillPercent", () => {
  it("is the fill as a whole percent", () => {
    // Act / Assert
    expect(windowFillPercent(0.409, "X.window_fill")).toBe(41);
  });

  it("refuses a fill above one at its path", () => {
    // Act / Assert
    expect(() => windowFillPercent(1.5, "X.window_fill")).toThrow(MalformedView);
  });

  it("refuses a fill below zero", () => {
    // Act / Assert
    expect(() => windowFillPercent(-0.1, "X.window_fill")).toThrow(MalformedView);
  });
});

describe("coldGateFigureColor", () => {
  it("colors a fill through the cold-gate stops", () => {
    // Act / Assert
    expect(coldGateFigureColor(0.35, "X.window_fill")).toBe(coldGatePercentColor(35));
  });
});

describe("paceColor", () => {
  const hueOf = (color: string): number => Number(/^hsl\((\d+)\s/.exec(color)?.[1]);

  it.each([
    ["red well under 0.4x", 0.1, 0],
    ["red at 0.4x", 0.4, 0],
    ["blended between red and orange at 0.5x", 0.5, 15],
    ["orange at 0.6x", 0.6, 30],
    ["yellow at 0.8x", 0.8, 60],
    ["blended between yellow and green at 0.9x", 0.9, 100],
    ["green at 1x", 1, 140],
    ["blended between green and yellow at 1.125x", 1.125, 100],
    ["yellow at 1.25x", 1.25, 60],
    ["orange at 1.5x", 1.5, 30],
    ["blended between orange and red at 1.75x", 1.75, 15],
    ["red at 2x", 2, 0],
    ["red past 2x", 3.5, 0],
  ])("is %s", (_name, pace, hue) => {
    expect(hueOf(paceColor(pace))).toBe(hue);
  });
});
