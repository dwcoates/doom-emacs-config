/** The sidebar's shown section is asked for in one place (src/sidebar/section-heading.ts's showSection). */
import path from "node:path";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";
import { codeUnder } from "../files-under.js";

const SRC = path.join(path.dirname(fileURLToPath(import.meta.url)), "../../src");

describe("showSection", () => {
  it("is the only place src builds a show_section ask", () => {
    // Arrange
    const sources = [...codeUnder(SRC)];

    // Act
    const builders = sources.filter(([, code]) => code.includes('case: "showSection"')).map(([file]) => file);

    // Assert
    expect(builders).toEqual([path.join("sidebar", "section-heading.ts")]);
  });
});
