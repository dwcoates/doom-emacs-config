// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { cascadedValue, inRail } from "../stylesheet.js";

/** The painted value of PROPERTY on the element at SELECTOR inside DRAWN, mounted in the rail. */
function paintedOf(drawn: HTMLElement, selector: string, property: string): string {
  return inRail(drawn, () => {
    const el = drawn.querySelector(selector);
    if (el === null) throw new Error(`the drawing has no ${selector}`);
    return cascadedValue(el, property);
  });
}

/** BOX's classes: its kind, plus the folded class when FOLDED. */
function boxOf(kind: string, folded: boolean, hides: boolean, inner: string): HTMLElement {
  const box = document.createElement("div");
  box.className = folded ? `${kind} folded` : kind;
  if (hides) box.setAttribute("data-fold-hides", "");
  box.innerHTML = inner;
  return box;
}

/** A repository section box whose header holds a label and a fold indicator. */
const repoSection = (folded: boolean, hides: boolean): HTMLElement =>
  boxOf("repo repo-section", folded, hides, `<div class="repo-head"><span class="sb-label">doom</span><span class="sb-fold-hides">(3)</span></div>`);

/** A subsection box whose header holds a label and its member count (space-count.ts). */
const subsection = (folded: boolean, hides: boolean): HTMLElement =>
  boxOf("sb-subsection", folded, hides, `<div class="sb-subsection-head"><span class="sb-subsection-label">mine</span><span class="sb-space-count">(2)</span></div>`);

/** A workspace row whose name holds a fold indicator beside it. */
const workspaceRow = (folded: boolean, hides: boolean): HTMLElement =>
  boxOf("ws", folded, hides, `<div class="row"><span class="name">feature</span><span class="sb-fold-hides">(1)</span></div>`);

const BOXES = [
  ["repository section's label", repoSection, ".sb-label"],
  ["subsection's label", subsection, ".sb-subsection-label"],
  ["workspace row's name", workspaceRow, ".name"],
] as const;

describe("a folded container's name", () => {
  it.each(
    BOXES.flatMap(([what, build, selector]) => [
      [`a folded ${what} whose fold hides a workspace`, () => build(true, true), selector, true],
      [`a folded ${what} whose fold hides nothing`, () => build(true, false), selector, build === workspaceRow ? false : true],
      [`an open ${what}`, () => build(false, false), selector, false],
    ]),
  )("%s is struck through = %s", (_what, build, selector, struck) => {
    expect(paintedOf(build(), selector, "text-decoration").includes("line-through")).toBe(struck);
  });

  it.each(BOXES.map(([what, build]) => [what, build] as const))("leaves a folded %s's count unstruck", (_what, build) => {
    expect(paintedOf(build(true, true), ".sb-fold-hides, .sb-space-count", "text-decoration").includes("line-through")).toBe(false);
  });
});

describe("a parent row's fold indicator", () => {
  it.each(
    BOXES.filter(([what]) => what === "workspace row's name").flatMap(([what, build]) => [
      [`a folded ${what} whose fold hides a workspace`, () => build(true, true), "inline"],
      // An unfolded parent still counts what a cold-gated child's own fold hides.
      [`an unfolded ${what} still carrying the daemon's indicator`, () => build(false, true), "inline"],
    ]),
  )("%s shows its count: display %s", (_what, build, display) => {
    expect(paintedOf(build(), ".sb-fold-hides", "display")).toBe(display);
  });

  it("is never shown on a folded repository section's header", () => {
    expect(paintedOf(repoSection(true, true), ".sb-fold-hides", "display")).toBe("none");
  });

});

// A SPACE'S COUNT IS NO FOLD INDICATOR (space-count.ts): it shows folded or not.
describe("a subsection header's member count", () => {
  it.each([
    ["folded, hiding a workspace", true, true],
    ["folded, hiding nothing", true, false],
    ["open", false, false],
    ["open, still carrying the daemon's indicator", false, true],
  ])("is shown on a subsection %s", (_what, folded, hides) => {
    expect(paintedOf(subsection(folded, hides), ".sb-space-count", "display")).not.toBe("none");
  });
});
