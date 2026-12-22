/**
 * THE SELECTION'S HIGHLIGHT IS ONE (owner request, 2026-12-22): a selected
 * repository or subsection header is drawn by the same declarations a selected
 * workspace row is, under the pointer and not. The stylesheet is read for the
 * rules that name both.
 */
import { describe, expect, it } from "vitest";
import stylesheet from "../../src/styles.css?raw";
import { rulesOf } from "../stylesheet-text.js";

const HEADERS = ":is(.repo-head, .sb-subsection-head)";

/** The declarations of every rule whose selector list holds SELECTOR. */
const declarationsOf = (selector: string): string[] =>
  rulesOf(stylesheet)
    .filter((rule) => rule.selectors.includes(selector))
    .map((rule) => rule.declarations.trim());

describe("the selection's highlight", () => {
  it.each([
    { part: "rounded fill", row: "#ws-sidebar .ws.current > .row", header: `#ws-sidebar ${HEADERS}.current` },
    { part: "white tab number", row: "#ws-sidebar .ws.current > .row .sb-num", header: `#ws-sidebar ${HEADERS}.current > .sb-num` },
    {
      part: "rising tab number",
      row: "#ws-sidebar .ws.selection-number-rise > .row .sb-num",
      header: `#ws-sidebar ${HEADERS}.selection-number-rise > .sb-num`,
    },
  ])("draws a header's $part by the rule that draws a row's", ({ row, header }) => {
    // Arrange / Act
    const rules = rulesOf(stylesheet).filter((rule) => rule.selectors.includes(row));

    // Assert
    expect(rules.map((rule) => rule.selectors.includes(header))).toContain(true);
    expect(declarationsOf(header)).toEqual(rules.filter((rule) => rule.selectors.includes(header)).map((rule) => rule.declarations.trim()));
  });

  it("keeps a selected header's fill under the pointer, outranking the header's hover", () => {
    // Arrange / Act
    const fill = declarationsOf(`#ws-sidebar:not(.sb-hover-suspended) ${HEADERS}.current:hover`);

    // Assert
    expect(fill).toEqual(declarationsOf("#ws-sidebar .ws.current > .row"));
  });
});
