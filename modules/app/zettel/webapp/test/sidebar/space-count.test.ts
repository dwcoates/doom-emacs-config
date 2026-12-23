// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { FOLD_HIDES_CLASS } from "../../src/sidebar/fold-hides.js";
import { drawSpaceCount, SPACE_COUNT_CLASS } from "../../src/sidebar/space-count.js";
import { cascadedValue, inRail } from "../stylesheet.js";

describe("drawSpaceCount", () => {
  it.each([
    [1, "(1)"],
    [6, "(6)"],
  ])("draws %i workspaces in parentheses", (n, want) => {
    const count = drawSpaceCount(n);
    expect([count?.className, count?.textContent]).toEqual([SPACE_COUNT_CLASS, want]);
  });

  it("draws nothing for a space that hides no workspace", () => {
    expect(drawSpaceCount(0)).toBeNull();
  });

  it("is no fold indicator", () => {
    expect(drawSpaceCount(2)?.classList.contains(FOLD_HIDES_CLASS)).toBe(false);
  });

  // The fold's show rule hid the count on an open header (stage 10 recheck, 0.652.1).
  it.each([
    ["a folded subsection that hides a workspace", "sb-subsection folded", true],
    ["an open subsection", "sb-subsection", false],
    ["an open subsection still carrying the daemon's indicator", "sb-subsection", true],
    ["a folded subsection hiding nothing", "sb-subsection folded", false],
  ])("is shown on %s", (_what, classes, hides) => {
    const box = document.createElement("div");
    box.className = classes;
    if (hides) box.setAttribute("data-fold-hides", "");
    const head = document.createElement("div");
    head.className = "sb-subsection-head";
    const count = drawSpaceCount(2) as HTMLElement;
    head.append(count);
    box.append(head);
    expect(inRail(box, () => cascadedValue(count, "display"))).not.toBe("none");
  });

  it("stands off a subsection header's name as a row's count does", () => {
    const head = document.createElement("div");
    head.className = "sb-subsection-head";
    const count = drawSpaceCount(2) as HTMLElement;
    head.append(count);
    expect(inRail(head, () => cascadedValue(count, "margin-left"))).toBe("0.3em");
  });
});
