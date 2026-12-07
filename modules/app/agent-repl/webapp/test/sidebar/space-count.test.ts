// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { drawFoldCount, FOLD_HIDES_CLASS } from "../../src/sidebar/fold-hides.js";
import { drawSpaceCount } from "../../src/sidebar/space-count.js";
import { cascadedValue, inRail } from "../stylesheet.js";

describe("drawSpaceCount", () => {
  it.each([
    [0, "(0)"],
    [6, "(6)"],
  ])("draws %i members in parentheses as a folded row's count is", (members, want) => {
    const count = drawSpaceCount(members);
    expect([count.className, count.textContent]).toEqual([FOLD_HIDES_CLASS, want]);
  });

  it.each([0, 2, 6])("is the very element drawFoldCount draws for %i", (n) => {
    expect(drawSpaceCount(n).outerHTML).toBe(drawFoldCount(n).outerHTML);
  });

  it.each([
    ["a folded subsection that hides a workspace", "sb-subsection folded", true, "inline"],
    ["an open subsection", "sb-subsection", true, "none"],
    ["a folded subsection hiding nothing", "sb-subsection folded", false, "none"],
  ])("is shown on %s: display %s", (_what, classes, hides, display) => {
    const box = document.createElement("div");
    box.className = classes;
    if (hides) box.setAttribute("data-fold-hides", "");
    const head = document.createElement("div");
    head.className = "sb-subsection-head";
    const count = drawSpaceCount(2);
    head.append(count);
    box.append(head);
    expect(inRail(box, () => cascadedValue(count, "display"))).toBe(display);
  });

  it("stands off a subsection header's name as a row's count does", () => {
    const head = document.createElement("div");
    head.className = "sb-subsection-head";
    const count = drawSpaceCount(2);
    head.append(count);
    expect(inRail(head, () => cascadedValue(count, "margin-left"))).toBe("0.3em");
  });
});
