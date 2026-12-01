// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { cascadedValueIn } from "../stylesheet.js";

const HIGHLIGHTS = ["composing", "revealed", "hovered", "referenced", "composing-cited"];

describe("a highlighted response line's paint", () => {
  for (const state of HIGHLIGHTS) {
    it(`colors the content, never the entry numeral, when ${state}`, () => {
      // Arrange
      const line = `mp-line mp-line-${state}`;
      // Act
      const content = cascadedValueIn(line, "mp-content", "color");
      const label = cascadedValueIn(line, "mp-label", "color");
      // Assert
      expect(content).toBe("var(--line-hl-ink)");
      expect(label).not.toBe("var(--line-hl-ink)");
    });
  }
});
