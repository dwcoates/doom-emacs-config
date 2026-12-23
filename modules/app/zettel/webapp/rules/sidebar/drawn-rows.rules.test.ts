/**
 * EACH FADE FINDS A WORKSPACE'S DRAWN ELEMENTS THROUGH ITS ONE LOOKUP: the
 * fold fade through `drawnRowsOf` (rows alone), the selection fade through
 * `drawnSelectables` (rows and the space headers they stand for). Their
 * sources read for the lookup.
 */
import { describe, expect, it } from "vitest";
import selectionFadeSource from "../../src/sidebar/selection-fade.ts?raw";
import foldFadeSource from "../../src/sidebar/fold-fade.ts?raw";

describe("the fades' lookups", () => {
  it("are the shared ones", () => {
    // Arrange
    const sources = [
      { source: foldFadeSource, lookup: "drawnRowsOf(root, id)" },
      { source: selectionFadeSource, lookup: "drawnSelectables(root)" },
    ];

    // Assert
    expect(sources.map(({ source, lookup }) => [source.includes(lookup), source.includes('getAttribute("data-roster-row") === id')])).toEqual([
      [true, false],
      [true, false],
    ]);
  });
});
