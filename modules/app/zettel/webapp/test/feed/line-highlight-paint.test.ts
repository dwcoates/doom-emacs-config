// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { cascadedValueIn, cascadedValue, inDocument } from "../stylesheet.js";

/** Each highlight's line class, and the box's own left-edge property its rails are lit from. */
const HIGHLIGHTS: readonly { state: string; left: string }[] = [
  { state: "composing", left: "--composer-left" },
  { state: "revealed", left: "--reveal-left" },
  { state: "hovered", left: "--hover-left" },
  { state: "referenced", left: "--reference-left" },
  { state: "composing-cited", left: "--composer-cited-left" },
];

const RAILS_GRADIENT =
  "linear-gradient(to right, currentColor var(--line-hl-left), var(--line-hl-ink) var(--line-hl-left))";

describe("a highlighted response line's paint", () => {
  for (const { state, left } of HIGHLIGHTS) {
    describe(`when ${state}`, () => {
      const line = `mp-line mp-line-${state}`;

      it("leaves the content text its own color", () => {
        // Arrange, Act
        const content = cascadedValueIn(line, "mp-content", "color");
        // Assert
        expect(content).not.toBe("var(--line-hl-ink)");
      });

      it("colors the numeral", () => {
        // Arrange, Act
        const label = cascadedValueIn(line, "mp-label", "color");
        // Assert
        expect(label).toBe("var(--line-hl-ink)");
      });

      it("colors a wrap line's rule under the numeral", () => {
        // Arrange, Act
        const pad = cascadedValueIn(line, "mp-label-pad", "color");
        // Assert
        expect(pad).toBe("var(--line-hl-ink)");
      });

      it("lights the rails only from the box's own left edge on", () => {
        // Arrange
        const el = document.createElement("div");
        el.className = line;
        // Act
        const edge = inDocument(el, (drawn) => cascadedValue(drawn, "--line-hl-left"));
        const rails = cascadedValueIn(line, "mp-connectors", "background-image");
        // Assert
        expect(edge).toBe(`var(${left})`);
        expect(rails).toBe(RAILS_GRADIENT);
      });
    });
  }

  it("lights a line two boxes cover from the pointer's box edge", () => {
    // Arrange
    const el = document.createElement("div");
    el.className = "mp-line mp-line-revealed mp-line-hovered";
    // Act
    const edge = inDocument(el, (drawn) => cascadedValue(drawn, "--line-hl-left"));
    // Assert
    expect(edge).toBe("var(--hover-left)");
  });

  it("leaves an unhighlighted line's rails unpainted", () => {
    // Arrange, Act
    const rails = cascadedValueIn("mp-line", "mp-connectors", "background-image");
    // Assert
    expect(rails).not.toBe(RAILS_GRADIENT);
  });
});
