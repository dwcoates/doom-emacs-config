/**
 * ONE TABLE OF TAIL LANDINGS: a rule over the scroll test's source. The test
 * file `test/scroll.test.ts` drives every tail-landing cause from its
 * `TAIL_LANDINGS` table, so a hand-rolled table beside it would drift.
 */
import { describe, expect, it } from "vitest";
import { TAIL_LANDING_CAUSES } from "../src/scroll.js";

describe("test/scroll.test.ts", () => {
  it("has one tail-landing table, with no hand-rolled one beside it", () => {
    // Arrange
    // eslint-disable-next-line @typescript-eslint/no-unnecessary-type-assertion -- eslint resolves import.meta.glob through vite/client and reads the assertion as a no-op; tsc, whose program has no vite/client, does not, and rejects the raw result as `unknown` without it.
    const sources = import.meta.glob("../test/scroll.test.ts", {
      query: "?raw",
      import: "default",
      eager: true,
    }) as Record<string, string>;
    const source = Object.values(sources)[0] ?? "";
    const causes = TAIL_LANDING_CAUSES.join("|");
    // Act -- a table row naming a landing cause and then its act, as an it.each row would.
    const handRolled = source.match(new RegExp(`\\[\\s*"(?:${causes})",\\s*\\(`, "g"));
    // Assert
    expect([source.length > 0, handRolled]).toEqual([true, null]);
  });
});
