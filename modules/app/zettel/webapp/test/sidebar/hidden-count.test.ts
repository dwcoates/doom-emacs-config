// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { drawHiddenCount, hiddenCountText } from "../../src/sidebar/hidden-count.js";

describe("drawHiddenCount", () => {
  it.each([
    [0, "sb-a", "(0)"],
    [3, "sb-b", "(3)"],
  ])("draws %i members in parentheses under its class", (n, className, want) => {
    const count = drawHiddenCount(n, className);
    expect([count.tagName, count.className, count.textContent]).toEqual(["SPAN", className, want]);
  });
});

describe("hiddenCountText", () => {
  it("wraps the number in parentheses", () => {
    expect(hiddenCountText(12)).toBe("(12)");
  });
});
