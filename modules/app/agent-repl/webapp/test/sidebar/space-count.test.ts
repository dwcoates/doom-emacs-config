// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { drawSpaceCount, SPACE_COUNT_CLASS } from "../../src/sidebar/space-count.js";
import { cascadedValue, inRail } from "../stylesheet.js";

describe("drawSpaceCount", () => {
  it.each([
    [0, "0"],
    [6, "6"],
  ])("draws %i members bare, with no parentheses", (members, want) => {
    const count = drawSpaceCount(members);
    expect([count.className, count.textContent]).toEqual([SPACE_COUNT_CLASS, want]);
  });

  it("stands off a subsection header's name in the name's own weight", () => {
    const head = document.createElement("div");
    head.className = "sb-subsection-head";
    const count = drawSpaceCount(2);
    head.append(count);
    expect(inRail(head, () => [cascadedValue(count, "margin-left"), cascadedValue(count, "font-weight")])).toEqual(["0.35em", "400"]);
  });
});
