/** The silence timer between vendor messages (src/engine/update-gaps.ts). */
import { describe, expect, it } from "vitest";
import { UpdateGaps } from "../../src/engine/update-gaps.js";

function harness(): { gaps: UpdateGaps; seen: number[]; at: (ms: number) => void } {
  let now = 0;
  const seen: number[] = [];
  return { gaps: new UpdateGaps((s) => seen.push(s), () => now), seen, at: (ms) => (now = ms) };
}

describe("UpdateGaps", () => {
  it("times the prompt's send to the first message, then each message to the next", () => {
    // Arrange
    const { gaps, seen, at } = harness();

    // Act
    at(1000);
    gaps.promptSent();
    at(3000);
    gaps.heard();
    at(3500);
    gaps.heard();

    // Assert
    expect(seen).toEqual([2, 0.5]);
  });

  it("counts nothing for a message heard while no prompt runs", () => {
    // Arrange
    const { gaps, seen, at } = harness();

    // Act
    at(5000);
    gaps.heard();

    // Assert
    expect(seen).toEqual([]);
  });

  it("drops the gap an ask opened inside, and times the next one", () => {
    // Arrange
    const { gaps, seen, at } = harness();
    at(0);
    gaps.promptSent();

    // Act
    at(1000);
    gaps.askOpened();
    at(90_000);
    gaps.heard();
    at(90_400);
    gaps.heard();

    // Assert
    expect(seen).toEqual([0.4]);
  });

  it("ends the run at the turn's end, so idle time between prompts is no gap", () => {
    // Arrange
    const { gaps, seen, at } = harness();
    at(0);
    gaps.promptSent();
    at(100);
    gaps.heard();

    // Act
    gaps.turnEnded();
    at(600_000);
    gaps.heard();
    gaps.promptSent();
    at(600_300);
    gaps.heard();

    // Assert
    expect(seen).toEqual([0.1, 0.3]);
  });

  it("keeps the running gap when a second prompt joins the running turn", () => {
    // Arrange
    const { gaps, seen, at } = harness();
    at(0);
    gaps.promptSent();

    // Act
    at(2000);
    gaps.promptSent();
    at(3000);
    gaps.heard();

    // Assert
    expect(seen).toEqual([3]);
  });
});
