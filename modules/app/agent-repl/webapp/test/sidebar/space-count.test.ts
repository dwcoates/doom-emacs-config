// @vitest-environment jsdom
import { readdirSync, readFileSync } from "node:fs";
import { resolve } from "node:path";
import { describe, expect, it } from "vitest";
import { FOLD_HIDES_CLASS } from "../../src/sidebar/fold-hides.js";
import { drawSpaceCount, SPACE_COUNT_CLASS } from "../../src/sidebar/space-count.js";
import { cascadedValue, inRail } from "../stylesheet.js";

describe("drawSpaceCount", () => {
  it.each([
    [0, "0"],
    [6, "6"],
  ])("draws %i members as a bare number", (members, want) => {
    const count = drawSpaceCount(members);
    expect([count.className, count.textContent]).toEqual([SPACE_COUNT_CLASS, want]);
  });

  it("is no fold indicator", () => {
    expect(drawSpaceCount(2).classList.contains(FOLD_HIDES_CLASS)).toBe(false);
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
    const count = drawSpaceCount(2);
    head.append(count);
    box.append(head);
    expect(inRail(box, () => cascadedValue(count, "display"))).not.toBe("none");
  });

  it("stands off a subsection header's name as a row's count does", () => {
    const head = document.createElement("div");
    head.className = "sb-subsection-head";
    const count = drawSpaceCount(2);
    head.append(count);
    expect(inRail(head, () => cascadedValue(count, "margin-left"))).toBe("0.3em");
  });
});

// EVERY SPACE HEADER DRAWS ITS COUNT THROUGH THE ONE DRAWER: a header that
// hand-rolled its own count, or reused the fold's "(N)", fails here.
describe("the space headers' count", () => {
  const sidebarDir = resolve(process.cwd(), "src/sidebar");
  const sources = readdirSync(sidebarDir)
    .filter((f) => f.endsWith(".ts"))
    .map((f) => [f, readFileSync(resolve(sidebarDir, f), "utf8")] as const);

  it.each(["space-header.ts", "queue-space.ts"])("is drawn by drawSpaceCount in %s", (file) => {
    const source = sources.find(([f]) => f === file)?.[1] ?? "";
    expect([source.includes("drawSpaceCount("), source.includes("drawFoldCount(")]).toEqual([true, false]);
  });

  it("names its class in space-count.ts alone", () => {
    expect(sources.filter(([, text]) => text.includes(SPACE_COUNT_CLASS) || text.includes('"sb-space-count"')).map(([f]) => f)).toEqual(["space-count.ts"]);
  });
});
