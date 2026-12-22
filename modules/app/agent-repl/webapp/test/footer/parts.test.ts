// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { statusCellWord, statusWords, textLine } from "../../src/footer/parts.js";
import { FOOTER_STATUS_CASES } from "../../src/footer/tones.js";
import { protoArmName } from "../../src/vocab.js";

describe("statusWords", () => {
  it.each(FOOTER_STATUS_CASES.map((arm) => [arm]))("words the %s arm lowercase", (arm) => {
    expect(statusWords(arm)).toBe(protoArmName(arm).replace(/_/g, " "));
  });

  it("puts spaces where the schema spelling has underscores", () => {
    expect(statusWords("networkResume")).toBe("network resume");
  });
});

describe("statusCellWord", () => {
  it("draws a booting session as loading", () => {
    expect(statusCellWord("starting")).toBe("loading");
  });

  it("draws every other arm as its name", () => {
    expect(statusCellWord("networkFault")).toBe("network fault");
  });

  it.each([
    ["finishing", "blocked", "finish blocked"],
    ["finishing", "waiting", "waiting to finish"],
    ["merging", "awaitingFree", "waiting for"],
    ["merging", "conflictResolution", "conflict resolution"],
    ["merging", "preDeploy", "pre-deploy"],
    ["merging", "postDeploy", "post-deploy"],
    ["merging", "testingFix", "testing fix"],
    ["merging", "deployingFix", "deploying fix"],
    ["mergeFailed", "conflicts", "merge conflicts"],
    ["mergeFailed", "tests", "tests failed"],
    ["mergeFailed", "hook", "hook failed"],
    ["mergeFailed", "other", "merge failed"],
    ["agentReplFault", "startFailed", "start failed"],
    ["agentReplFault", "daemonImpaired", "daemon impaired"],
    ["networkFault", "offline", "offline"],
    ["vendorFault", "vendorRetry", "vendor retry"],
    ["vendorFault", "queryDied", "query died"],
    ["interrupted", "byUser", "interrupted by user"],
    ["interrupted", "hostShutdown", "host shutdown"],
    ["loading", "memory", "loading memory"],
    ["loading", "invoked", "loading skill"],
    ["loading", "discovered", "loading skills"],
    ["loading", "listing", "loading skill list"],
    ["degraded", "observation", "observation degraded"],
    ["degraded", "stateUnreported", "state unreported"],
    ["idle", "turnFailed", "turn failed"],
    ["working", "executing", "executing"],
    ["working", "thinking", "thinking"],
  ])("draws the %s/%s step as the status '%s'", (arm, step, expected) => {
    expect(statusCellWord(arm, step)).toBe(expected);
  });
});

describe("textLine", () => {
  it("draws the text verbatim", () => {
    expect(textLine("x", "a · b").textContent).toBe("a · b");
  });

  it("wears the class it was handed", () => {
    expect(textLine("footer-activity-cause", "fmt").className).toBe("footer-activity-cause");
  });
});
