// @vitest-environment jsdom
// Every workspace count in the Open section. See src/sidebar/open-count.ts.
import { describe, expect, it } from "vitest";
import { create } from "@bufbuild/protobuf";
import { RosterOpenCountSchema, RosterOpenRowTabSchema } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { drawRosterOpenCount, openCountText, tabUnfolded } from "../../src/sidebar/open-count.js";
import { tabNumber } from "../../src/sidebar/tab-numbers.js";
import { drawWorkspaceRoster } from "../../src/sidebar/roster.js";
import { OPEN_COUNT_CLASS } from "../../src/sidebar/roster.js";
import { MalformedView } from "../../src/rpc/malformed.js";
import { repoSection, roster, row, sidebarContext } from "./harness.js";

const NUMBERED = create(RosterOpenRowTabSchema, { tab: { case: "numbered", value: { number: 4 } } });
const FOLDED = create(RosterOpenRowTabSchema, { tab: { case: "folded", value: {} } });
const UNNUMBERED = create(RosterOpenRowTabSchema, { tab: { case: "unnumbered", value: {} } });
const UNTABBED = create(RosterOpenRowTabSchema, { tab: { case: "untabbed", value: {} } });

describe("openCountText", () => {
  it("spells the unfolded rows over every row", () => {
    expect(openCountText({ workspaces: 7, unfolded: 3 })).toBe("(3/7)");
  });
});

describe("drawRosterOpenCount", () => {
  it("answers the daemon's count", () => {
    expect(drawRosterOpenCount(create(RosterOpenCountSchema, { workspaces: 4, unfolded: 4 }), "c")).toEqual({ workspaces: 4, unfolded: 4 });
  });
  it("refuses more unfolded rows than rows", () => {
    expect(() => drawRosterOpenCount(create(RosterOpenCountSchema, { workspaces: 1, unfolded: 2 }), "c")).toThrow(MalformedView);
  });
});

describe("tabUnfolded", () => {
  it("is true for a numbered tab", () => {
    expect(tabUnfolded(NUMBERED, "t")).toBe(true);
  });
  it("is true for a tab unnumbered outside the narrowed space, which no fold hides", () => {
    expect(tabUnfolded(UNNUMBERED, "t")).toBe(true);
  });
  it("is false for an untabbed header", () => {
    expect(tabUnfolded(UNTABBED, "t")).toBe(false);
  });
  it("is false for a folded tab", () => {
    expect(tabUnfolded(FOLDED, "t")).toBe(false);
  });
  it("refuses a missing tab", () => {
    expect(() => tabUnfolded(undefined, "t")).toThrow(MalformedView);
  });
  it("refuses a tab with no arm", () => {
    expect(() => tabUnfolded(create(RosterOpenRowTabSchema, {}), "t")).toThrow(MalformedView);
  });
  it("counts an unnumbered row as unfolded though it paints no number", () => {
    expect([NUMBERED, UNNUMBERED, FOLDED].map((tab) => [tabUnfolded(tab, "t"), tabNumber(tab, "t")])).toEqual([
      [true, 4],
      [true, undefined],
      [false, undefined],
    ]);
  });
});

describe("the Open heading's count", () => {
  it("is spelled unfolded over total", () => {
    // Arrange
    const wire = roster({ repos: [repoSection({ id: "repo-1", rows: [row({ id: "p" })] })], openCount: 9, openUnfolded: 8 });

    // Act
    const drawn = drawWorkspaceRoster(wire, sidebarContext());

    // Assert
    expect(drawn.querySelector(`.${OPEN_COUNT_CLASS}`)?.textContent).toBe("(8/9)");
  });
});
