// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { cascadedValue, inRail } from "../stylesheet.js";

/** The painted text-decoration of the element at SELECTOR inside DRAWN, mounted in the rail. */
function strikeOf(drawn: HTMLElement, selector: string): string {
  return inRail(drawn, () => {
    const el = drawn.querySelector(selector);
    if (el === null) throw new Error(`the drawing has no ${selector}`);
    return cascadedValue(el, "text-decoration");
  });
}

/** A repository section box whose header holds a label and a count. */
function repoSection(folded: boolean): HTMLElement {
  const box = document.createElement("div");
  box.className = folded ? "repo repo-section folded" : "repo repo-section";
  box.innerHTML = `<div class="repo-head"><span class="sb-label">doom</span><span class="sb-count">(3)</span></div>`;
  return box;
}

/** A subsection box whose header holds a label and a count. */
function subsection(folded: boolean): HTMLElement {
  const box = document.createElement("div");
  box.className = folded ? "sb-subsection folded" : "sb-subsection";
  box.innerHTML = `<div class="sb-subsection-head"><span class="sb-subsection-label">mine</span><span class="sb-count">(2)</span></div>`;
  return box;
}

/** A workspace row whose box does or does not wear the folded class. */
function workspaceRow(folded: boolean): HTMLElement {
  const box = document.createElement("div");
  box.className = folded ? "ws folded" : "ws";
  box.innerHTML = `<div class="row"><span class="name">feature</span></div>`;
  return box;
}

describe("a folded container's name", () => {
  it.each([
    ["a folded repository section's label", () => repoSection(true), ".sb-label", true],
    ["an open repository section's label", () => repoSection(false), ".sb-label", false],
    ["a folded repository section's count", () => repoSection(true), ".sb-count", false],
    ["a folded subsection's label", () => subsection(true), ".sb-subsection-label", true],
    ["an open subsection's label", () => subsection(false), ".sb-subsection-label", false],
    ["a folded subsection's count", () => subsection(true), ".sb-count", false],
    ["a folded workspace row's name", () => workspaceRow(true), ".name", true],
    ["an open workspace row's name", () => workspaceRow(false), ".name", false],
  ])("%s is struck through = %s", (_what, build, selector, struck) => {
    expect(strikeOf(build(), selector).includes("line-through")).toBe(struck);
  });
});
