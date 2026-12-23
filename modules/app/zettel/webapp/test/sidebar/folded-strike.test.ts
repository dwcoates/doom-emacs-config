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

/** A repository section box whose header holds a label. */
const repoSection = (folded: boolean): HTMLElement =>
  boxOf("repo repo-section", folded, false, `<div class="repo-head"><span class="sb-label">doom</span></div>`);

/** A subsection box whose header holds a label and its member count (space-count.ts). */
const subsection = (folded: boolean): HTMLElement =>
  boxOf("sb-subsection", folded, false, `<div class="sb-subsection-head"><span class="sb-subsection-label">mine</span><span class="sb-space-count">(2)</span></div>`);

/** A workspace row whose name holds a fold indicator beside it. */
const workspaceRow = (folded: boolean, hides: boolean): HTMLElement =>
  boxOf("ws", folded, hides, `<div class="row"><span class="name">feature</span><span class="sb-fold-hides">(1)</span></div>`);

const SPACES = [
  ["repository section's label", repoSection, ".sb-label"],
  ["subsection's label", subsection, ".sb-subsection-label"],
] as const;

describe("a folded container's name", () => {
  it.each(
    SPACES.flatMap(([what, build, selector]) => [
      [`a folded ${what}`, () => build(true), selector, true],
      [`an open ${what}`, () => build(false), selector, false],
    ]).concat([
      ["a folded workspace row's name whose fold hides a workspace", () => workspaceRow(true, true), ".name", true],
      ["a folded workspace row's name whose fold hides nothing", () => workspaceRow(true, false), ".name", true],
      ["an open workspace row's name", () => workspaceRow(false, false), ".name", false],
    ]) as [string, () => HTMLElement, string, boolean][],
  )("%s is struck through = %s", (_what, build, selector, struck) => {
    expect(paintedOf(build(), selector, "text-decoration").includes("line-through")).toBe(struck);
  });

  it.each([
    ["subsection", () => subsection(true), ".sb-space-count"],
    ["workspace row", () => workspaceRow(true, true), ".sb-fold-hides"],
  ] as const)("leaves a folded %s's count unstruck", (_what, build, count) => {
    expect(paintedOf(build(), count, "text-decoration").includes("line-through")).toBe(false);
  });
});

describe("a parent row's fold indicator", () => {
  it.each([
    ["a folded workspace row whose fold hides a workspace", true],
    // An unfolded parent still counts what a cold-gated child's own fold hides.
    ["an unfolded workspace row still carrying the daemon's indicator", false],
  ])("%s shows its count", (_what, folded) => {
    expect(paintedOf(workspaceRow(folded, true), ".sb-fold-hides", "display")).toBe("inline");
  });
});

// A SPACE'S COUNT IS NO FOLD INDICATOR (space-count.ts): it shows folded or not.
describe("a subsection header's member count", () => {
  it.each([
    ["folded", true],
    ["open", false],
  ])("is shown on a subsection %s", (_what, folded) => {
    expect(paintedOf(subsection(folded), ".sb-space-count", "display")).not.toBe("none");
  });
});
