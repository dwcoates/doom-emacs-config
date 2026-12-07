// The one walk of the Open section's tree. See src/sidebar/entries.ts.
import { describe, expect, it } from "vitest";
import { create } from "@bufbuild/protobuf";
import {
  RosterOpenRowFoldCoverSchema,
  RosterRepositoryViewSchema,
  RosterSubsectionKeySchema,
  type RosterOpenRow,
  type RosterRepositoryView,
} from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import {
  familyRows,
  isSubsectionKind,
  openBlockRows,
  openChildren,
  openKin,
  openRowWorkspace,
  openRowWorkspaces,
  repositorySpaceRegions,
  repositorySpaces,
  spaceEntries,
  spaceOf,
} from "../../src/sidebar/entries.js";
import { MalformedView } from "../../src/rpc/malformed.js";
import { openRow, repoSection, row } from "./harness.js";
import { repositoryLead, subsectionLead, withRepositoryBlocks } from "../roster-families.js";

/** The owner's example: a, [foo: d e], b, c, with b nesting its child k. */
function example(): RosterOpenRow {
  return repoSection({
    id: "repo-1",
    rows: [row({ id: "a" }), row({ id: "b", children: [row({ id: "k" })] }), row({ id: "c" })],
    subsections: [{ id: "foo", rows: [row({ id: "d" }), row({ id: "e" })], before: "b" }],
  });
}

/** The Open section holding SPACES. */
const view = (...spaces: RosterOpenRow[]): RosterRepositoryView => create(RosterRepositoryViewSchema, { spaces });

/** The workspace ids of pathed open rows, in order. */
const ids = (rows: Array<{ row: { row?: { workspace?: { workspace?: { id: string } } } } }>): string[] =>
  rows.map((open) => open.row.row?.workspace?.workspace?.id ?? "?");

describe("spaceOf", () => {
  it("answers nothing for a workspace's row", () => {
    expect(spaceOf(openRow(row({ id: "a" })), "r")).toBeUndefined();
  });

  it("reads a repository's space: its name, its repository and its lead", () => {
    // Act
    const space = spaceOf(repoSection({ id: "repo-1", label: "Doom" }), "r");
    // Assert
    expect([space?.name, space?.kind.case === "repository" ? space.kind.repository.id : null, space?.lead.id]).toEqual([
      "Doom",
      "repo-1",
      "lead-repo-1",
    ]);
  });

  it.each([
    ["subsection", "subsection", undefined],
    ["oneShots", "oneShots", undefined],
    ["subsection", "subsection", 3],
    ["oneShots", "oneShots", 1],
  ] as const)("reads a %s space's key and its count of %s members", (kind, want, members) => {
    // Arrange
    const sub = repoSection({ id: "r", subsections: [{ id: "s1", kind, members }] }).children[0];
    // Act
    const space = spaceOf(sub, "r");
    // Assert
    expect(space?.kind).toEqual({ case: want, id: "s1", members });
  });

  it("reads the merge queue's space", () => {
    const sub = repoSection({ id: "r", subsections: [{ id: "mq", kind: "mergeQueue" }] }).children[0];
    expect(spaceOf(sub, "r")?.kind.case).toBe("mergeQueue");
  });

  it("refuses a space with no kind", () => {
    // Arrange
    const lead = repoSection({ id: "r" });
    if (lead.space !== undefined) lead.space.kind = { case: undefined };
    // Act / Assert
    expect(() => spaceOf(lead, "r")).toThrow(/r\.space\.kind/);
  });

  it("refuses a space with no name", () => {
    // Arrange
    const lead = repoSection({ id: "r" });
    if (lead.space?.name !== undefined) lead.space.name.text = "";
    // Act / Assert
    expect(() => spaceOf(lead, "r")).toThrow(MalformedView);
  });

  it("refuses a repository's space naming no repository", () => {
    // Arrange
    const lead = repoSection({ id: "r" });
    if (lead.space?.kind.case === "repository") lead.space.kind.value.key = undefined;
    // Act / Assert
    expect(() => spaceOf(lead, "r")).toThrow(/kind\.repository\.key/);
  });

  it("refuses a subsection naming no subsection", () => {
    // Arrange
    const sub = repoSection({ id: "r", subsections: [{ id: "s1" }] }).children[0];
    if (sub.space?.kind.case === "subsection") sub.space.kind.value.key = create(RosterSubsectionKeySchema, { subsectionId: "" });
    // Act / Assert
    expect(() => spaceOf(sub, "r")).toThrow(MalformedView);
  });
});

describe("isSubsectionKind", () => {
  it.each([
    [{ case: "repository" as const, repository: { id: "r" } as never, divergence: {} as never }, false],
    [{ case: "subsection" as const, id: "s", members: undefined }, true],
    [{ case: "oneShots" as const, id: "o", members: undefined }, true],
    [{ case: "mergeQueue" as const, header: {} as never }, true],
  ])("says whether %o is drawn as a subsection", (kind, want) => {
    expect(isSubsectionKind(kind)).toBe(want);
  });
});

describe("openRowWorkspace", () => {
  it("answers the row's workspace", () => {
    expect(openRowWorkspace(openRow(row({ id: "a" })), "r").id).toBe("a");
  });

  it("refuses a row naming no workspace", () => {
    const open = openRow(row({ id: "a" }));
    open.row = { ...open.row!, workspace: undefined };
    expect(() => openRowWorkspace(open, "r")).toThrow(/r\.row\.workspace/);
  });
});

describe("repositorySpaces", () => {
  it("reads each root with its path and its repository's space", () => {
    // Act
    const got = repositorySpaces(view(example(), repoSection({ id: "repo-2" })), "v").map((s) => [s.path, s.space.kind.repository.id]);
    // Assert
    expect(got).toEqual([
      ["v.spaces[0]", "repo-1"],
      ["v.spaces[1]", "repo-2"],
    ]);
  });

  it("refuses a root leading no space", () => {
    expect(() => repositorySpaces(view(openRow(row({ id: "a" }))), "v")).toThrow(/a root of the Open section leads no repository's space/);
  });

  it("refuses a root leading a subsection", () => {
    expect(() => repositorySpaces(view(subsectionLead("s", [])), "v")).toThrow(MalformedView);
  });
});

describe("spaceEntries", () => {
  it("reads the lead's members in drawn order, rows and subsections interleaved", () => {
    // Act
    const got = spaceEntries(example(), "s").map((entry) => [entry.case, entry.path]);
    // Assert
    expect(got).toEqual([
      ["row", "s.children[0]"],
      ["subsection", "s.children[1]"],
      ["row", "s.children[2]"],
      ["row", "s.children[3]"],
    ]);
  });

  it("refuses a repository's space standing inside another", () => {
    // Arrange
    const outer = repositoryLead("outer", [repositoryLead("inner", [])]);
    // Act / Assert
    expect(() => spaceEntries(outer, "s")).toThrow(/a repository's space stands inside another space/);
  });
});

describe("repositorySpaceRegions", () => {
  it("reads the lead's own members first, then each subsection's members", () => {
    expect(repositorySpaceRegions(example(), "s").map(ids)).toEqual([["a", "b", "c"], ["d", "e"]]);
  });

  it("paths a subsection's members under its header", () => {
    expect(repositorySpaceRegions(example(), "s")[1].map((open) => open.path)).toEqual(["s.children[1].children[0]", "s.children[1].children[1]"]);
  });
});

describe("openChildren and openBlockRows", () => {
  /** P with own child o, then a repo-2 block of x. */
  const kin = () => withRepositoryBlocks(openRow(row({ id: "p", children: [row({ id: "o" })] })), [{ repo: "repo-2", rows: [row({ id: "x" })] }]);

  it("reads the own-repository children alone", () => {
    expect(ids(openChildren(kin(), "r"))).toEqual(["o"]);
  });

  it("reads the blocks' rows alone", () => {
    expect(ids(openBlockRows(kin(), "r"))).toEqual(["x"]);
  });
});

describe("openKin", () => {
  /** P with own child o, then a repo-2 block of x and y and a repo-3 block of z. */
  const kin = () =>
    withRepositoryBlocks(openRow(row({ id: "p", children: [row({ id: "o" })] })), [
      { repo: "repo-2", rows: [row({ id: "x" }), row({ id: "y" })] },
      { repo: "repo-3", rows: [row({ id: "z" })] },
    ]);

  it("reads the own-repository children, then every block's rows in order", () => {
    expect(ids(openKin(kin(), "r"))).toEqual(["o", "x", "y", "z"]);
  });

  it("reads a drawn row's kin with neither children nor blocks as none", () => {
    expect(openKin({}, "r")).toEqual([]);
  });

  it("paths each block row under its block", () => {
    expect(openKin(kin(), "r").map((k) => k.path)).toEqual([
      "r.children[0]",
      "r.repositoryBlocks[0].rows[0]",
      "r.repositoryBlocks[0].rows[1]",
      "r.repositoryBlocks[1].rows[0]",
    ]);
  });
});

describe("openRowWorkspaces", () => {
  it("reads every space's rows with their workspace ids, each lead before its members", () => {
    // Act
    const got = openRowWorkspaces(view(example(), repoSection({ id: "repo-2", rows: [row({ id: "z" })] })), "v").map((open) => open.id);
    // Assert
    expect(got).toEqual(["lead-repo-1", "a", "foo", "d", "e", "b", "k", "c", "lead-repo-2", "z"]);
  });

  it("reads a lead's block rows after its members", () => {
    // Arrange
    const lead = repoSection({ id: "repo-1", rows: [row({ id: "a" })], blocks: [{ repo: "repo-2", rows: [row({ id: "x" })] }] });
    // Act
    const got = openRowWorkspaces(view(lead), "v").map((open) => open.id);
    // Assert
    expect(got).toEqual(["lead-repo-1", "a", "x"]);
  });

  it("paths each row under its space", () => {
    expect(openRowWorkspaces(view(example()), "v").map((open) => open.path).slice(0, 3)).toEqual([
      "v.spaces[0]",
      "v.spaces[0].children[0]",
      "v.spaces[0].children[1]",
    ]);
  });

  it("refuses a workspace with two open rows", () => {
    // Arrange
    const u = view(repoSection({ id: "repo-1", rows: [row({ id: "a" }), row({ id: "a" })] }));
    // Act
    const read = (): unknown => openRowWorkspaces(u, "v");
    // Assert
    expect(read).toThrow(/workspace a has two open rows/);
  });

  it("refuses a space nested under a workspace's row", () => {
    // Arrange
    const parent = openRow(row({ id: "p" }));
    parent.children.push(subsectionLead("s", []));
    // Act / Assert
    expect(() => openRowWorkspaces(view(repositoryLead("r", [parent])), "v")).toThrow(/a space stands where only a workspace's row may/);
  });

  it("refuses a space among a subsection's members", () => {
    expect(() => openRowWorkspaces(view(repositoryLead("r", [subsectionLead("s", [subsectionLead("t", [])])])), "v")).toThrow(
      /v\.spaces\[0\]\.children\[0\]\.children\[0\]\.space/,
    );
  });

  it("refuses a space among a repository lead's block rows", () => {
    // Arrange
    const lead = repositoryLead("r", []);
    withRepositoryBlocks(lead, [{ repo: "r2", rows: [row({ id: "x" })] }]);
    lead.repositoryBlocks[0].rows[0] = subsectionLead("s", []);
    // Act / Assert
    expect(() => openRowWorkspaces(view(lead), "v")).toThrow(MalformedView);
  });

  it("refuses a covered subsection header", () => {
    // Arrange
    const sub = subsectionLead("s", []);
    sub.foldCover = create(RosterOpenRowFoldCoverSchema, { cover: { case: "hidden", value: {} } });
    // Act / Assert
    expect(() => openRowWorkspaces(view(repositoryLead("r", [sub])), "v")).toThrow(/a fold covers a space's header/);
  });

  // THE FOLD COVER IS REQUIRED HERE, where the open rows are read: the drawer
  // reads an absent cover as no fold over the row, whatever list it draws.
  it("refuses an open row with no fold cover", () => {
    // Arrange
    const lead = repoSection({ id: "repo-1", rows: [row({ id: "a" })] });
    lead.children[0].foldCover = undefined;
    // Act / Assert
    expect(() => openRowWorkspaces(view(lead), "v")).toThrow(/v\.spaces\[0\]\.children\[0\]\.fold_cover/);
  });
});

describe("familyRows", () => {
  /** P with child o (itself with grandchild g), then a repo-2 block of x. */
  const family = () =>
    withRepositoryBlocks(openRow(row({ id: "p", children: [row({ id: "o", children: [row({ id: "g" })] })] })), [
      { repo: "repo-2", rows: [row({ id: "x" })] },
    ]);

  it("answers a row with no kin alone", () => {
    expect(familyRows(openRow(row({ id: "p" })), "r").map((at) => at.path)).toEqual(["r"]);
  });

  it("walks the family depth-first, each row before its kin", () => {
    expect(ids(familyRows(family(), "r"))).toEqual(["p", "o", "g", "x"]);
  });

  it("paths every nested row under its parent's path", () => {
    expect(familyRows(family(), "r").map((at) => at.path)).toEqual(["r", "r.children[0]", "r.children[0].children[0]", "r.repositoryBlocks[0].rows[0]"]);
  });
});
