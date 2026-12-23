// @vitest-environment node
/**
 * THE WEBAPP LINTS CLEAN, and the merge gate holds it so.
 *
 * `npm run lint` was run by nothing the gate runs, so 31 errors (unused
 * variables, unnecessary type assertions, `any` leaks) reached master. This
 * rule runs the same eslint over the same files in the `webapp-rules` suite,
 * which the gate runs first, and fails on any error.
 */
import { describe, expect, it } from "vitest";
import { errorLines, webappEslintErrors, webappEslintIgnores } from "./eslint-errors.js";

/**
 * The type-aware lint of the whole webapp: 19s measured on an idle host and
 * 36s beside the other units of a test run (2026-12-05). Bounded at 2.5x the
 * loaded time, since a hung lint must not hold the gate.
 */
const LINT_TIMEOUT_MS = 90_000;

describe("the webapp's eslint run", () => {
  it("reports no error in any file", async () => {
    // Act
    const errors = await webappEslintErrors();
    // Assert
    expect(errors).toEqual([]);
  }, LINT_TIMEOUT_MS);
});

describe("the webapp's eslint ignores", () => {
  // A run confined to its declared inputs may not list these directories, so
  // an eslint walk that enters one fails the whole lint.
  it.each(["dist", "coverage", "node_modules", ".typecheck-cache", ".vite-cache", ".node_modules.lock"])("leave out %s/", async (dir) => {
    // Act / Assert
    expect(await webappEslintIgnores(`${dir}/file.js`)).toBe(true);
  });

  it("keep the sources", async () => {
    // Act / Assert
    expect(await webappEslintIgnores("src/main.ts")).toBe(false);
  });
});

describe("errorLines", () => {
  const file = "/app/src/a.ts";

  it("names each error by file, position, rule and text, the path relative to the root", () => {
    // Arrange
    const results = [{ filePath: file, messages: [{ severity: 2 as const, line: 3, column: 7, ruleId: "no-unused-vars", message: "'x' is unused" }] }];
    // Act / Assert
    expect(errorLines(results, "/app")).toEqual(["src/a.ts:3:7 no-unused-vars: 'x' is unused"]);
  });

  it("skips warnings", () => {
    // Arrange
    const results = [{ filePath: file, messages: [{ severity: 1 as const, line: 1, column: 1, ruleId: "r", message: "m" }] }];
    // Act / Assert
    expect(errorLines(results, "/app")).toEqual([]);
  });

  it("names a message with no rule a parse error", () => {
    // Arrange
    const results = [{ filePath: file, messages: [{ severity: 2 as const, line: 1, column: 2, ruleId: null, message: "Unexpected token" }] }];
    // Act / Assert
    expect(errorLines(results, "/app")).toEqual(["src/a.ts:1:2 parse error: Unexpected token"]);
  });
});
