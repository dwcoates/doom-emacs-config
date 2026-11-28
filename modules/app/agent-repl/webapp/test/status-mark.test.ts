// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { drawStatusMark } from "../src/status-mark.js";
import { GLYPH_IMAGES, NO_MARKERS, ROSTER_ARM_CLASS, ROSTER_STATUS_CASES } from "../src/sidebar/tones.js";

/** The markup the DOM holds once glyph NAME's shared picture is drawn into a mark. */
function drawnPicture(name: string): string {
  const host = document.createElement("span");
  host.innerHTML = GLYPH_IMAGES[name] ?? "";
  return host.innerHTML;
}

describe("the status mark", () => {
  it.each([...ROSTER_STATUS_CASES])("paints %s the shared vocabulary's color", (arm) => {
    const mark = drawStatusMark(arm, "R.status", NO_MARKERS);
    expect(mark.classList.contains(ROSTER_ARM_CLASS[arm])).toBe(true);
  });

  it.each([...ROSTER_STATUS_CASES])("names %s's glyph", (arm) => {
    expect(drawStatusMark(arm, "R.status", NO_MARKERS).hasAttribute("data-glyph")).toBe(true);
  });

  it("draws a failed turn end as a turquoise dot", () => {
    const mark = drawStatusMark("turnFailed", "R.status", NO_MARKERS);
    expect(mark.classList.contains("tone-turquoise")).toBe(true);
    expect(mark.getAttribute("data-glyph")).toBe("dot");
  });

  it("draws an active merge as the exchange glyph in a glyph box", () => {
    const mark = drawStatusMark("merging", "R.status", NO_MARKERS);
    expect([mark.getAttribute("data-glyph"), mark.classList.contains("st-glyph"), mark.innerHTML]).toEqual([
      "exchange",
      true,
      drawnPicture("exchange"),
    ]);
  });

  it.each(["mergeQueued", "mergeFailed", "merged"] as const)(
    "draws %s as the merge glyph in a glyph box",
    (arm) => {
      const mark = drawStatusMark(arm, "R.status", NO_MARKERS);
      expect([mark.getAttribute("data-glyph"), mark.classList.contains("st-glyph"), mark.innerHTML]).toEqual([
        "merge",
        true,
        drawnPicture("merge"),
      ]);
    },
  );

  it("inks a failed merge's glyph red on its green tone", () => {
    const mark = drawStatusMark("mergeFailed", "R.status", NO_MARKERS);
    expect([mark.classList.contains("tone-green"), mark.classList.contains("ink-red")]).toEqual([true, true]);
  });

  it("inks a compaction's dot orange on its red tone", () => {
    const mark = drawStatusMark("compacting", "R.status", NO_MARKERS);
    expect([mark.classList.contains("tone-red"), mark.classList.contains("ink-orange")]).toEqual([true, true]);
  });

  it("inks a thinking dot in its own tone", () => {
    const mark = drawStatusMark("thinking", "R.status", NO_MARKERS);
    expect([...mark.classList].filter((c) => c.startsWith("ink-"))).toEqual([]);
  });

  it("draws a grey dot for an incidentally inactive workspace", () => {
    const mark = drawStatusMark("inactive", "R.status", NO_MARKERS);
    expect([mark.getAttribute("data-glyph"), mark.classList.contains("tone-none"), mark.textContent]).toEqual([
      "dot",
      true,
      "",
    ]);
  });

  it("draws a snowflake for a cold gate", () => {
    expect(drawStatusMark("coldGate", "R.status", NO_MARKERS).innerHTML).toBe(drawnPicture("snowflake"));
  });

  it("draws no picture for a workspace with no session", () => {
    expect(drawStatusMark("none", "R.status", NO_MARKERS).textContent).toBe("");
  });

  // THE MARK STANDS STILL (owner request, 2026-10-14): the name breathes in
  // its place.
  it.each(["thinking", "merging", "init", "compacting"] as const)("holds a %s mark still", (arm) => {
    expect(drawStatusMark(arm, "R.status", NO_MARKERS).classList.contains("breathes")).toBe(false);
  });

});