// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { create } from "@bufbuild/protobuf";
import {
  RosterOpenRowSchema,
  RosterRepositoryViewSchema,
  type RosterOpenRow,
  type RosterRepositoryView,
  RosterOpenRowRepositoryBlockSchema,
  RosterOpenRowTabSchema,
} from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import {
  TAB_NUMBER_ATTRIBUTE,
  TAB_NUMBER_CLASS,
  drawTabNumberSlot,
  fillNumberSlot,
  paintTabNumbers,
  tabNumber,
  tabNumbers,
} from "../../src/sidebar/tab-numbers.js";
import { captureLogRecords } from "../log-capture.js";
import { repositoryLead, subsectionLead } from "../roster-families.js";

/** An open row for ID: numbered N, or folded when N is null; with CHILDREN. */
function open(id: string, n: number | null, ...children: RosterOpenRow[]): RosterOpenRow {
  return create(RosterOpenRowSchema, {
    row: { workspace: { workspace: { id, dir: `/w/${id}` } } },
    foldCover: { cover: { case: "uncovered", value: {} } },
    tab: { tab: n === null ? { case: "folded", value: {} } : { case: "numbered", value: { number: n } } },
    children,
  });
}

/** PARENT with one repository block per entry of BLOCKS, each holding its rows. */
function withBlocks(parent: RosterOpenRow, ...blocks: RosterOpenRow[][]): RosterOpenRow {
  parent.repositoryBlocks = blocks.map((rows, i) =>
    create(RosterOpenRowRepositoryBlockSchema, { repository: { id: `repo-${i}` }, divider: { name: `r${i}` }, rows }),
  );
  return parent;
}

/** An Open section of one repository: OWN rows, then one subsection per SUBS. */
function view(own: RosterOpenRow[], ...subs: RosterOpenRow[][]): RosterRepositoryView {
  return create(RosterRepositoryViewSchema, {
    spaces: [repositoryLead("r", [...own, ...subs.map((rows, index) => subsectionLead(`sub-${index}`, rows))])],
  });
}

/** HEADER with its lead's tab numbered N. Answers HEADER. */
function numbered(header: RosterOpenRow, n: number): RosterOpenRow {
  header.tab = create(RosterOpenRowTabSchema, { tab: { case: "numbered", value: { number: n } } });
  return header;
}

/** A roster row box for ID holding one number slot, under ROOT. */
function slotFor(root: HTMLElement, id: string): HTMLElement {
  const ws = document.createElement("div");
  ws.setAttribute("data-roster-row", id);
  const line = document.createElement("div");
  const slot = drawTabNumberSlot();
  line.appendChild(slot);
  ws.appendChild(line);
  root.appendChild(ws);
  return slot;
}

describe("tabNumbers", () => {
  it.each<{ name: string; view: RosterRepositoryView; want: Array<[string, number]> }>([
    { name: "reads each open row's own number", view: view([open("b", 1), open("a", 2)]), want: [["b", 1], ["a", 2]] },
    { name: "reads a nested row's number", view: view([open("p", 1, open("k", 2))]), want: [["p", 1], ["k", 2]] },
    { name: "reads a subsection's rows", view: view([open("a", 1)], [open("s", 2)]), want: [["a", 1], ["s", 2]] },
    { name: "gives a folded tab no number", view: view([open("a", 1), open("f", null), open("c", 2)]), want: [["a", 1], ["c", 2]] },
    { name: "numbers nothing in an empty section", view: view([]), want: [] },
    {
      name: "reads a block's rows after the own-repository children, block by block",
      view: view([withBlocks(open("p", 1, open("o", 2)), [open("x", 3)], [open("y", 4, open("yk", 5))])]),
      want: [["p", 1], ["o", 2], ["x", 3], ["y", 4], ["yk", 5]],
    },
  ])("$name", ({ view: v, want }) => {
    // Act
    const numbers = tabNumbers(v, "WorkspaceRoster.repository");

    // Assert
    expect([...numbers]).toEqual(want);
  });

  it("reads a subsection's rows where it stands between two rows", () => {
    // Arrange
    const v = create(RosterRepositoryViewSchema, {
      spaces: [repositoryLead("r", [open("a", 1), subsectionLead("sub", [open("x", 2)]), open("b", 3)])],
    });

    // Act
    const numbers = tabNumbers(v, "WorkspaceRoster.repository");

    // Assert
    expect([...numbers.entries()]).toEqual([
      ["a", 1],
      ["x", 2],
      ["b", 3],
    ]);
  });

  it("gives an untabbed space's header no number", () => {
    // Arrange
    const v = view([open("a", 1)], [open("s", 2)]);

    // Act
    const numbers = tabNumbers(v, "WorkspaceRoster.repository");

    // Assert
    expect([numbers.has("lead-r"), numbers.has("sub-0")]).toEqual([false, false]);
  });

  it("reads a numbered space's header's number where it stands", () => {
    // Arrange
    const v = create(RosterRepositoryViewSchema, {
      spaces: [numbered(repositoryLead("r", [open("a", 2), numbered(subsectionLead("sub", [open("x", 4)]), 3)]), 1)],
    });

    // Act
    const numbers = tabNumbers(v, "WorkspaceRoster.repository");

    // Assert
    expect([...numbers.entries()]).toEqual([
      ["lead-r", 1],
      ["a", 2],
      ["sub", 3],
      ["x", 4],
    ]);
  });

  it("refuses an open row with no tab as a malformed view", () => {
    // Arrange
    const v = view([create(RosterOpenRowSchema, { row: { workspace: { workspace: { id: "a", dir: "/w/a" } } }, foldCover: { cover: { case: "uncovered", value: {} } } })]);

    // Act
    const read = (): unknown => tabNumbers(v, "WorkspaceRoster.repository");

    // Assert
    expect(read).toThrow(MalformedView);
    expect(read).toThrow(/spaces\[0\]\.children\[0\]\.tab/);
  });

  it("refuses an open row with no tab arm as a malformed view", () => {
    // Arrange
    const v = view([create(RosterOpenRowSchema, { row: { workspace: { workspace: { id: "a", dir: "/w/a" } } }, foldCover: { cover: { case: "uncovered", value: {} } }, tab: {} })]);

    // Act
    const read = (): unknown => tabNumbers(v, "WorkspaceRoster.repository");

    // Assert
    expect(read).toThrow(/spaces\[0\]\.children\[0\]\.tab\.tab/);
  });

  it("refuses a workspace with two open rows as a malformed view", () => {
    // Arrange
    const v = view([open("a", 1), open("a", 2)]);

    // Act
    const read = (): unknown => tabNumbers(v, "WorkspaceRoster.repository");

    // Assert
    expect(read).toThrow(/workspace a has two open rows/);
  });
});

describe("tabNumber", () => {
  it("answers a numbered tab's number", () => {
    expect(tabNumber(create(RosterOpenRowTabSchema, { tab: { case: "numbered", value: { number: 3 } } }), "t")).toBe(3);
  });
  it("answers nothing for a folded tab", () => {
    expect(tabNumber(create(RosterOpenRowTabSchema, { tab: { case: "folded", value: {} } }), "t")).toBeUndefined();
  });
  it("answers nothing for an unnumbered tab outside the narrowed space", () => {
    expect(tabNumber(create(RosterOpenRowTabSchema, { tab: { case: "unnumbered", value: {} } }), "t")).toBeUndefined();
  });
  it("answers nothing for an untabbed header's tab", () => {
    expect(tabNumber(create(RosterOpenRowTabSchema, { tab: { case: "untabbed", value: {} } }), "t")).toBeUndefined();
  });
  it("refuses a missing tab", () => {
    expect(() => tabNumber(undefined, "t")).toThrow(MalformedView);
  });
  it("refuses a tab with no arm", () => {
    expect(() => tabNumber(create(RosterOpenRowTabSchema, {}), "t")).toThrow(MalformedView);
  });
});

describe("drawTabNumberSlot", () => {
  it("draws an empty slot of the number class, hidden from assistive tech", () => {
    // Act
    const slot = drawTabNumberSlot();

    // Assert
    expect([slot.className, slot.textContent, slot.getAttribute("aria-hidden")]).toEqual([TAB_NUMBER_CLASS, "", "true"]);
  });
});

describe("paintTabNumbers", () => {
  it("writes each row's number into its slot", () => {
    // Arrange
    const root = document.createElement("div");
    const a = slotFor(root, "a");
    const b = slotFor(root, "b");

    // Act
    paintTabNumbers(root, new Map([["a", 2], ["b", 1]]));

    // Assert
    expect([a.textContent, a.getAttribute(TAB_NUMBER_ATTRIBUTE), b.textContent]).toEqual(["2", "2", "1"]);
  });

  it("numbers a nested row by its own workspace, not its parent's", () => {
    // Arrange
    const root = document.createElement("div");
    slotFor(root, "parent");
    const parent = root.querySelector<HTMLElement>("[data-roster-row='parent']")!;
    const child = slotFor(parent, "child");

    // Act
    paintTabNumbers(root, new Map([["parent", 1], ["child", 2]]));

    // Assert
    expect(child.textContent).toBe("2");
  });

  it("empties the slot of a row whose tab is no longer drawn", () => {
    // Arrange
    const root = document.createElement("div");
    const a = slotFor(root, "a");
    paintTabNumbers(root, new Map([["a", 3]]));

    // Act
    paintTabNumbers(root, new Map());

    // Assert
    expect([a.textContent, a.hasAttribute(TAB_NUMBER_ATTRIBUTE)]).toEqual(["", false]);
  });

  it.each([
    { name: "counts each slot it changes", first: new Map<string, number>(), next: new Map([["a", 2]]), want: 1 },
    { name: "counts no slot already holding its number", first: new Map([["a", 2]]), next: new Map([["a", 2]]), want: 0 },
    { name: "counts a slot it empties", first: new Map([["a", 2]]), next: new Map<string, number>(), want: 1 },
  ])("$name", ({ first, next, want }) => {
    // Arrange
    const root = document.createElement("div");
    slotFor(root, "a");
    paintTabNumbers(root, first);

    // Act
    const painted = paintTabNumbers(root, next);

    // Assert
    expect(painted).toBe(want);
  });

  it("refuses a slot outside any roster row, logging why", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const root = document.createElement("div");
    root.appendChild(drawTabNumberSlot());

    // Act
    const paint = (): number => paintTabNumbers(root, new Map());

    // Assert
    expect(paint).toThrow(/outside any roster row/);
    capture.logger.flush();
    await Promise.resolve();
    expect(capture.sent.find((r) => r.operation === "sidebar.tab-numbers.orphan-slot")?.level.case).toBe("error");
  });
});

describe("an unnumbered row", () => {
  it("paints no number in its slot, as a numbered row's slot without its number", () => {
    // Arrange
    const root = document.createElement("div");
    const numbered = slotFor(root, "a");
    const unnumbered = slotFor(root, "b");
    const v = view([open("a", 1), create(RosterOpenRowSchema, { row: { workspace: { workspace: { id: "b", dir: "/w/b" } } }, foldCover: { cover: { case: "uncovered", value: {} } }, tab: { tab: { case: "unnumbered", value: {} } } })]);
    // Act
    paintTabNumbers(root, tabNumbers(v, "WorkspaceRoster.repository"));
    // Assert
    expect([numbered.textContent, unnumbered.textContent, unnumbered.hasAttribute(TAB_NUMBER_ATTRIBUTE), unnumbered.className]).toEqual(["1", "", false, numbered.className]);
  });
});

describe("fillNumberSlot", () => {
  it("paints the number and names it on the slot", () => {
    const slot = drawTabNumberSlot();
    expect([fillNumberSlot(slot, 4), slot.textContent, slot.getAttribute(TAB_NUMBER_ATTRIBUTE)]).toEqual([true, "4", "4"]);
  });

  it("empties the slot for no number", () => {
    const slot = drawTabNumberSlot();
    fillNumberSlot(slot, 4);
    expect([fillNumberSlot(slot, undefined), slot.textContent, slot.hasAttribute(TAB_NUMBER_ATTRIBUTE)]).toEqual([true, "", false]);
  });

  it("answers no change for the number it already shows", () => {
    const slot = drawTabNumberSlot();
    fillNumberSlot(slot, 4);
    expect(fillNumberSlot(slot, 4)).toBe(false);
  });
});
