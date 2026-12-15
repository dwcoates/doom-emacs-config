import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, expect, it } from "vitest";
import { filesUnder, srcDir } from "../files-under.js";

const sidebarDir = join(srcDir, "sidebar");

// EVERY SPACE HEADER DRAWS ITS COUNT THROUGH THE ONE DRAWER: a header that
// hand-rolled its own count, or reused the fold's "(N)", fails here.
describe("the space headers' count", () => {
  const sources = filesUnder(sidebarDir).map((f) => [f.slice(sidebarDir.length + 1), readFileSync(f, "utf8")] as const);

  it.each(["space-header.ts", "queue-space.ts"])("is drawn by drawSpaceCount in %s", (file) => {
    const source = sources.find(([f]) => f === file)?.[1] ?? "";
    expect([source.includes("drawSpaceCount("), source.includes("drawFoldCount(")]).toEqual([true, false]);
  });

  it.each(["fold-hides.ts", "space-count.ts"])("draws its \"(N)\" through drawHiddenCount in %s", (file) => {
    const source = sources.find(([f]) => f === file)?.[1] ?? "";
    expect(source.includes("drawHiddenCount(")).toBe(true);
  });

  it("builds the \"(N)\" text in hidden-count.ts alone", () => {
    const own = sources.filter(([f]) => ["fold-hides.ts", "space-count.ts", "space-header.ts", "queue-space.ts", "hidden-count.ts"].includes(f));
    expect(own.filter(([, text]) => text.includes("`(${")).map(([f]) => f)).toEqual(["hidden-count.ts"]);
  });

  it("names its class in space-count.ts alone", () => {
    expect(sources.filter(([, text]) => text.includes("sb-space-count") || text.includes("SPACE_COUNT_CLASS")).map(([f]) => f)).toEqual(["space-count.ts"]);
  });
});

// THE ONE TEST of a merge's arm: the glyph and the queue's session parse share it.
describe("a merge's arm test", () => {
  it.each([
    ["tones.ts", 'startsWith("merg")', 1],
    ["queue-space.ts", "isMergeArm(", 1],
  ] as const)("is the only merge-arm test in %s", (file, needle, want) => {
    const source = readFileSync(join(sidebarDir, file), "utf8");
    expect(source.split(needle).length - 1).toBe(want);
  });
});
