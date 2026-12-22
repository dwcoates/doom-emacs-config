import { create } from "@bufbuild/protobuf";
import { describe, expect, it } from "vitest";
import { RosterOpenRowChildrenCollapsedSchema, RosterRowSchema, type RosterOpenRow, type RosterRow } from "../../proto/gen/ts/frontend/v1/sidebar_pb";
import { backlogRow, numberTabs, openRow, repositoryLead, spaceRow, subsectionLead, withFamily, withRepositoryBlocks } from "./roster-families.js";

function row(id: string, children: RosterRow[] = []): RosterRow {
  return withFamily(create(RosterRowSchema, { workspace: { workspace: { id, dir: `/w/${id}` } } }), children);
}

/** Every row of the trees SPACES with its tab, depth first: its id and its number, "folded" or "untabbed". */
function tabs(spaces: readonly RosterOpenRow[]): Array<[string, number | string]> {
  const out: Array<[string, number | string]> = [];
  const visit = (open: RosterOpenRow): void => {
    const tab = open.tab?.tab;
    out.push([open.row?.workspace?.workspace?.id ?? "?", tab?.case === "numbered" ? tab.value.number : (tab?.case ?? "?")]);
    open.children.forEach(visit);
    for (const block of open.repositoryBlocks) block.rows.forEach(visit);
  };
  spaces.forEach(visit);
  return out;
}

/** HEADER with its fold collapsed. Answers HEADER. */
function collapse(header: RosterOpenRow): RosterOpenRow {
  if (header.childrenFold !== undefined) header.childrenFold.fold = { case: "collapsed", value: create(RosterOpenRowChildrenCollapsedSchema, {}) };
  return header;
}

describe("openRow", () => {
  it("nests the family recorded by withFamily, each child an open row", () => {
    // Arrange
    const parent = row("p", [row("c1"), row("c2", [row("g")])]);
    // Act
    const open = openRow(parent);
    // Assert
    expect(open.children.map((child) => child.row?.workspace?.workspace?.id)).toEqual(["c1", "c2"]);
    expect(open.children[1]?.children[0]?.row?.workspace?.workspace?.id).toBe("g");
  });

  it("folds every tab until numberTabs numbers it", () => {
    expect(openRow(row("p", [row("c")])).children[0]?.tab?.tab.case).toBe("folded");
  });

  it("gives a row with no recorded family no children", () => {
    expect(openRow(create(RosterRowSchema, {})).children).toEqual([]);
  });

  it("gives a row with children their expanded fold", () => {
    expect(openRow(row("p", [row("c")])).childrenFold?.fold.case).toBe("expanded");
  });

  it("gives a row with no children no fold", () => {
    expect(openRow(row("p")).childrenFold).toBeUndefined();
  });
});

describe("withRepositoryBlocks", () => {
  it("gives a row its first child's fold when a block brings it", () => {
    expect(withRepositoryBlocks(openRow(row("p")), [{ repo: "r2", rows: [row("x")] }]).childrenFold?.fold.case).toBe("expanded");
  });
});

describe("spaceRow", () => {
  it("draws the lead as its space's header over its members", () => {
    // Act
    const space = spaceRow(row("lead"), { name: "Team", kind: { case: "subsection", value: { key: { subsectionId: "lead" } } } }, [openRow(row("m"))]);
    // Assert
    expect([space.space?.name?.text, space.space?.kind.case, space.children.map((c) => c.row?.workspace?.workspace?.id)]).toEqual([
      "Team",
      "subsection",
      ["m"],
    ]);
  });

  it("leaves the lead untabbed unless told", () => {
    expect(spaceRow(row("lead"), { name: "s", kind: { case: "mergeQueue", value: {} } }, []).tab?.tab.case).toBe("untabbed");
  });

  it("gives a lead that takes a tab a folded tab until numbered", () => {
    expect(spaceRow(row("lead"), { name: "s", kind: { case: "mergeQueue", value: {} }, tabbed: true }, []).tab?.tab.case).toBe("folded");
  });

  it("gives a space with no member no fold", () => {
    expect(spaceRow(row("lead"), { name: "s", kind: { case: "mergeQueue", value: {} } }, []).childrenFold).toBeUndefined();
  });

  it("folds a space told collapsed", () => {
    const space = spaceRow(row("lead"), { name: "s", kind: { case: "mergeQueue", value: {} }, collapsed: true }, [openRow(row("m"))]);
    expect(space.childrenFold?.fold.case).toBe("collapsed");
  });

  it("refuses a lead given a recorded family", () => {
    expect(() => spaceRow(row("lead", [row("c")]), { name: "s", kind: { case: "mergeQueue", value: {} } }, [])).toThrow(
      "a space's lead takes its members as its children",
    );
  });
});

describe("backlogRow", () => {
  it("is the row alone", () => {
    expect(backlogRow(row("p")).row?.workspace?.workspace?.id).toBe("p");
  });

  it("refuses a row given a family", () => {
    expect(() => backlogRow(row("p", [row("c")]))).toThrow("a backlogged row has no family");
  });
});

describe("numberTabs", () => {
  it("numbers the rows 1..N depth first across subsections and repositories, leaving untabbed headers untabbed", () => {
    // Arrange
    const spaces = [repositoryLead("r1", [openRow(row("a", [row("a1")])), subsectionLead("s", [openRow(row("c"))]), openRow(row("b"))]), repositoryLead("r2", [openRow(row("d"))])];
    // Act
    numberTabs(spaces);
    // Assert
    expect(tabs(spaces)).toEqual([
      ["lead-r1", "untabbed"],
      ["a", 1],
      ["a1", 2],
      ["s", "untabbed"],
      ["c", 3],
      ["b", 4],
      ["lead-r2", "untabbed"],
      ["d", 5],
    ]);
  });

  it("folds the rows a collapsed repository covers and skips them in the numbering", () => {
    // Arrange
    const spaces = [collapse(repositoryLead("r1", [openRow(row("a"))])), repositoryLead("r2", [openRow(row("b"))])];
    // Act
    numberTabs(spaces);
    // Assert
    expect(tabs(spaces)).toEqual([
      ["lead-r1", "untabbed"],
      ["a", "folded"],
      ["lead-r2", "untabbed"],
      ["b", 1],
    ]);
  });

  it("numbers an unfolded subsection's rows inside a collapsed repository", () => {
    // Arrange
    const spaces = [collapse(repositoryLead("r1", [openRow(row("a")), subsectionLead("s", [openRow(row("x"))])]))];
    // Act
    numberTabs(spaces);
    // Assert
    expect(tabs(spaces)).toEqual([
      ["lead-r1", "untabbed"],
      ["a", "folded"],
      ["s", "untabbed"],
      ["x", 1],
    ]);
  });

  it("numbers a header whose lead takes a tab where it stands", () => {
    // Arrange
    const spaces = [spaceRow(row("lead"), { name: "r", kind: { case: "mergeQueue", value: {} }, tabbed: true }, [openRow(row("m"))])];
    // Act
    numberTabs(spaces);
    // Assert
    expect(tabs(spaces)).toEqual([
      ["lead", 1],
      ["m", 2],
    ]);
  });

  it("numbers only the listed rows, by their place in the list, folding the rest", () => {
    // Arrange
    const spaces = [repositoryLead("r", [openRow(row("a")), openRow(row("b")), openRow(row("c"))])];
    // Act
    numberTabs(spaces, ["c", "a"]);
    // Assert
    expect(tabs(spaces)).toEqual([
      ["lead-r", "untabbed"],
      ["a", 2],
      ["b", "folded"],
      ["c", 1],
    ]);
  });
});
