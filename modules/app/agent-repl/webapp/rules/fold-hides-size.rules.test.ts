// A workspace row's "(N)" fold indicator is drawn at the subsection header's size. See src/styles.css.
import { readFileSync } from "node:fs";
import { describe, expect, it } from "vitest";

const css = readFileSync(new URL("../src/styles.css", import.meta.url), "utf8");

describe("a workspace row's fold indicator size", () => {
  it("is the subsection header's 0.7rem times the indicator's 0.85em, not a share of the larger row font", () => {
    // Arrange
    const rowRule = /#ws-sidebar \.row > \.sb-fold-hides \{ font-size: calc\(0\.7rem \* 0\.85 \* var\(--sidebar-text-scale\)\); \}/;
    const headRule = /#ws-sidebar \.sb-subsection-head \{[^}]*font-size: calc\(0\.7rem \* var\(--sidebar-text-scale\)\);/;
    // Act
    const found = [rowRule.test(css), headRule.test(css)];
    // Assert
    expect(found).toEqual([true, true]);
  });
});
