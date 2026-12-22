import { describe, expect, it } from "vitest";
import { DENIED_WITHOUT_REASON, denyResult, givenReason } from "../../src/engine/deny-result.js";

describe("givenReason", () => {
  it.each([
    ["a typed reason", "not that one", "not that one"],
    ["no reason", undefined, undefined],
    ["an empty reason", "", undefined],
    ["a blank reason", " \n\t", undefined],
  ])("reads %s", (_name, reason, want) => {
    expect(givenReason(reason)).toBe(want);
  });
});

describe("denyResult", () => {
  it.each([
    ["carries a typed reason verbatim", "  not that one ", "  not that one "],
    ["says none was given when there is no reason", undefined, DENIED_WITHOUT_REASON],
    ["says none was given for an empty reason", "", DENIED_WITHOUT_REASON],
    ["says none was given for a blank reason", "   ", DENIED_WITHOUT_REASON],
  ])("%s", (_name, reason, message) => {
    expect(denyResult(reason)).toEqual({ behavior: "deny", message });
  });
});
