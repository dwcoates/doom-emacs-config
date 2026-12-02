/**
 * THE SIDEBAR'S ONE "+" (src/sidebar/add-control.ts): no other module in src
 * spells the plus's class, so a hand-rolled "+" that would drift from the
 * others' look fails here.
 */
import path from "node:path";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";
import { codeUnder } from "../files-under.js";

const here = path.dirname(fileURLToPath(import.meta.url));
const SRC = path.join(here, "../../src");

describe("the sidebar's one plus", () => {
  it("is drawn only by drawAddControl: no other module spells its class", () => {
    // Arrange
    const files = [...codeUnder(SRC)].filter(([file]) => !`${path.sep}${file}`.endsWith(`${path.sep}add-control.ts`));
    // Act
    const handRolled = files.filter(([, code]) => /["'`]sb-add["'`]/.test(code)).map(([file]) => file);
    // Assert
    expect(handRolled).toEqual([]);
  });

  it("is drawn by every site that draws a plus", () => {
    // Arrange
    const sites = ["sidebar/subsections.ts", "sidebar/threads.ts", "sidebar/new-project.ts"];
    const code = new Map([...codeUnder(SRC)].map(([file, text]) => [file.split(path.sep).join("/"), text]));
    // Act
    const drawing = sites.filter((site) => [...code].some(([file, text]) => file.endsWith(site) && /\bdrawAddControl\(/.test(text)));
    // Assert
    expect(drawing).toEqual(sites);
  });
});
