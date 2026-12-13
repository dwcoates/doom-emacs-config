// @vitest-environment jsdom
// What a fold gesture paints on the rows beneath its box. See src/sidebar/fold-cover.ts.
import { describe, expect, it } from "vitest";
import { paintFoldCover, rowsCoveredBy } from "../../src/sidebar/fold-cover.js";
import { DRAWN_IF_COVERED_ATTRIBUTE } from "../../src/sidebar/row.js";

/** A row named NAME, drawn if covered when SPARED, with CHILDREN in its `.kids`. */
function row(name: string, options: { spared?: boolean; folded?: boolean } = {}, ...children: HTMLElement[]): HTMLElement {
  const ws = document.createElement("div");
  ws.className = "ws";
  ws.setAttribute("data-name", name);
  ws.classList.toggle("folded", options.folded === true);
  if (options.spared === true) ws.setAttribute(DRAWN_IF_COVERED_ATTRIBUTE, "");
  const kids = document.createElement("div");
  kids.className = "kids";
  kids.append(...children);
  ws.append(Object.assign(document.createElement("div"), { className: "row" }), kids);
  return ws;
}

/** A space's box holding ROWS in its rows list. */
function box(className: string, ...rows: HTMLElement[]): HTMLElement {
  const element = document.createElement("div");
  element.className = className;
  const body = document.createElement("div");
  body.className = "rows";
  body.append(...rows);
  element.append(body);
  return element;
}

const names = (rows: HTMLElement[]): string[] => rows.map((r) => r.getAttribute("data-name") ?? "");
const classesOf = (element: HTMLElement): string[] => [...element.classList].filter((c) => c !== "ws");

describe("rowsCoveredBy", () => {
  it.each([
    {
      name: "every row beneath the box at every depth",
      build: () => box("sb-subsection", row("a", {}, row("a1", {}, row("a11"))), row("b")),
      want: ["a", "a1", "a11", "b"],
    },
    {
      name: "not the rows of a nested subsection, which answer to their own fold",
      build: () => box("repo", row("a"), box("sb-subsection", row("inner"))),
      want: ["a"],
    },
    {
      name: "not the rows of a nested keyed space box",
      build: () => {
        const nested = box("repo", row("inner"));
        nested.setAttribute("data-section", "space:x");
        return box("repo", row("a"), nested);
      },
      want: ["a"],
    },
    {
      name: "a row whose own children are folded, but not the rows beneath it",
      build: () => box("sb-subsection", row("a", { folded: true }, row("hidden-child")), row("b")),
      want: ["a", "b"],
    },
    { name: "nothing in an empty box", build: () => box("sb-subsection"), want: [] },
  ])("finds $name", ({ build, want }) => {
    // Arrange
    const space = build();

    // Act
    const rows = rowsCoveredBy(space);

    // Assert
    expect(names(rows)).toEqual(want);
  });
});

describe("paintFoldCover", () => {
  it("collapsing covers every row and surfaces only the rows the daemon says a fold would draw", () => {
    // Arrange
    const spared = row("spared", { spared: true });
    const idle = row("idle");
    const space = box("sb-subsection", spared, idle);

    // Act
    paintFoldCover(space, true);

    // Assert
    expect([classesOf(spared), classesOf(idle)]).toEqual([["covered", "surfaced"], ["covered"]]);
  });

  it("expanding uncovers every row and drops every surfaced mark", () => {
    // Arrange
    const spared = row("spared", { spared: true });
    const idle = row("idle");
    const space = box("sb-subsection", spared, idle);
    paintFoldCover(space, true);

    // Act
    paintFoldCover(space, false);

    // Assert
    expect([classesOf(spared), classesOf(idle)]).toEqual([[], []]);
  });

  it("leaves the rows beneath a row whose own children are folded as they were", () => {
    // Arrange
    const child = row("child", { spared: true });
    child.classList.add("covered");
    const parent = row("parent", { folded: true }, child);
    const space = box("sb-subsection", parent);

    // Act
    paintFoldCover(space, false);

    // Assert
    expect([classesOf(parent), classesOf(child)]).toEqual([["folded"], ["covered"]]);
  });

  it("leaves the rows of a nested space as they were", () => {
    // Arrange
    const inner = row("inner", { spared: true });
    const space = box("repo", box("sb-subsection", inner));

    // Act
    paintFoldCover(space, true);

    // Assert
    expect(classesOf(inner)).toEqual([]);
  });
});
