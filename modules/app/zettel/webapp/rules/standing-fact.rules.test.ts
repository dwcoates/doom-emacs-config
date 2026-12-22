/**
 * Every fact one module hears and another draws is held through
 * src/standing-fact.ts: none of these holders keeps its own listeners.
 */
import { readFileSync } from "node:fs";
import path from "node:path";
import { describe, expect, it } from "vitest";
import { srcDir } from "./files-under.js";

const HOLDERS = ["footer/moved.ts", "footer/restart-line.ts", "footer/editor-notice.ts", "held/editor-ingress.ts"];

describe("every holder of a standing fact goes through standing-fact", () => {
  it.each(HOLDERS)("%s holds its fact through the helper and keeps no listeners of its own", (file) => {
    const source = readFileSync(path.join(srcDir, file), "utf8");
    expect([source.includes("createStandingFact"), source.includes("createListeners")]).toEqual([true, false]);
  });
});
