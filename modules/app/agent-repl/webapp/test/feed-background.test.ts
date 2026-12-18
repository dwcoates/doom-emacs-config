// @vitest-environment jsdom
/** The feed's scroll zone paints a red background (`#feed-scroll` in `src/styles.css`). */
import { describe, expect, it } from "vitest";
import { cascadedValue, inDocument } from "./stylesheet.js";

describe("feed background", () => {
  it("paints the feed's scroll zone red", () => {
    // Arrange
    const zone = document.createElement("div");
    zone.id = "feed-scroll";

    // Act
    const paint = inDocument(zone, () => cascadedValue(zone, "background-color"));

    // Assert
    expect(paint).toBe("rgb(255, 0, 0)");
  });
});
