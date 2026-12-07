// @vitest-environment jsdom
// The fold indicator a folded box draws. See src/sidebar/fold-hides.ts.
import { describe, expect, it } from "vitest";
import { create } from "@bufbuild/protobuf";
import { RosterFoldHidesSchema, RosterOpenRowChildrenFoldSchema } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import { FOLD_HIDES_ATTRIBUTE, FOLD_HIDES_CLASS, drawRosterFoldHides, paintFoldHides, paintFoldHidesMark } from "../../src/sidebar/fold-hides.js";
import { drawRosterFamily } from "../../src/sidebar/row.js";
import { drawWorkspaceRoster } from "../../src/sidebar/roster.js";
import { appContext, openRow, repoSection, roster, row, sidebarContext } from "./harness.js";

const hides = (workspaces: number) => create(RosterFoldHidesSchema, { workspaces });

/** A box holding a header with a name and, after it, a control. */
function box(): { box: HTMLElement; name: HTMLElement } {
  const outer = document.createElement("div");
  outer.innerHTML = `<div class="head"><span class="name">n</span><span class="control">x</span></div>`;
  return { box: outer, name: outer.querySelector(".name") as HTMLElement };
}

/** What BOX shows of its fold indicator: its attribute and the "(N)" beside NAME. */
const shown = (drawn: { box: HTMLElement; name: HTMLElement }) => [
  drawn.box.hasAttribute(FOLD_HIDES_ATTRIBUTE),
  drawn.name.nextElementSibling?.className,
  drawn.name.nextElementSibling?.textContent,
];

describe("drawRosterFoldHides", () => {
  it("answers how many workspaces the fold hides", () => {
    expect(drawRosterFoldHides(hides(3), "h")).toBe(3);
  });
  it("answers none for no indicator", () => {
    expect(drawRosterFoldHides(undefined, "h")).toBeUndefined();
  });
  it("refuses an indicator hiding no workspace", () => {
    expect(() => drawRosterFoldHides(hides(0), "h")).toThrow(MalformedView);
  });
});

describe("paintFoldHides", () => {
  it("marks the box and draws (N) right after its name", () => {
    // Arrange
    const drawn = box();

    // Act
    const changed = paintFoldHides(drawn.box, drawn.name, hides(2), "h");

    // Assert
    expect([changed, ...shown(drawn)]).toEqual([true, true, FOLD_HIDES_CLASS, "(2)"]);
  });

  it("draws nothing for no indicator", () => {
    // Arrange
    const drawn = box();

    // Act
    const changed = paintFoldHides(drawn.box, drawn.name, undefined, "h");

    // Assert
    expect([changed, ...shown(drawn)]).toEqual([false, false, "control", "x"]);
  });

  it("takes the indicator away once the fold hides nothing", () => {
    // Arrange
    const drawn = box();
    paintFoldHides(drawn.box, drawn.name, hides(2), "h");

    // Act
    const changed = paintFoldHides(drawn.box, drawn.name, undefined, "h");

    // Assert
    expect([changed, ...shown(drawn)]).toEqual([true, false, "control", "x"]);
  });

  it("repaints a changed count in place, keeping one indicator", () => {
    // Arrange
    const drawn = box();
    paintFoldHides(drawn.box, drawn.name, hides(2), "h");

    // Act
    const changed = paintFoldHides(drawn.box, drawn.name, hides(5), "h");

    // Assert
    expect([changed, ...shown(drawn), drawn.box.querySelectorAll(`.${FOLD_HIDES_CLASS}`).length]).toEqual([true, true, FOLD_HIDES_CLASS, "(5)", 1]);
  });

  it("leaves an unchanged indicator untouched", () => {
    // Arrange
    const drawn = box();
    paintFoldHides(drawn.box, drawn.name, hides(2), "h");
    const before = drawn.name.nextElementSibling;

    // Act
    const changed = paintFoldHides(drawn.box, drawn.name, hides(2), "h");

    // Assert
    expect([changed, drawn.name.nextElementSibling === before]).toEqual([false, true]);
  });

  it("refuses an indicator hiding no workspace, painting nothing", () => {
    // Arrange
    const drawn = box();

    // Act / Assert
    expect(() => paintFoldHides(drawn.box, drawn.name, hides(0), "h")).toThrow(MalformedView);
    expect(shown(drawn)).toEqual([false, "control", "x"]);
  });
});

describe("a row's fold indicator", () => {
  /** A parent ws-1 whose collapsed children fold carries HIDES. */
  function parent(hidden: number | undefined) {
    const open = openRow(row({ id: "ws-1", children: [row({ id: "ws-2" }), row({ id: "ws-3" })] }));
    open.childrenFold = create(RosterOpenRowChildrenFoldSchema, { fold: { case: "collapsed", value: {} } });
    if (hidden !== undefined) open.foldHides = hides(hidden);
    return open;
  }

  it("draws (N) after the row's name while its fold hides a workspace", () => {
    const drawn = drawRosterFamily(parent(1), sidebarContext(appContext()), "R");
    expect([drawn.hasAttribute(FOLD_HIDES_ATTRIBUTE), drawn.querySelector(`:scope > .row > .name + .${FOLD_HIDES_CLASS}`)?.textContent]).toEqual([
      true,
      "(1)",
    ]);
  });

  it("draws no count and no mark while its fold hides nothing", () => {
    const drawn = drawRosterFamily(parent(undefined), sidebarContext(appContext()), "R");
    expect([drawn.hasAttribute(FOLD_HIDES_ATTRIBUTE), drawn.querySelector(`:scope > .row > .${FOLD_HIDES_CLASS}`), drawn.querySelector(".sb-count")]).toEqual([
      false,
      null,
      null,
    ]);
  });
});

describe("every fold indicator", () => {
  // ONE SHAPE: a repository's space, a subsection's and a row each paint theirs
  // through paintFoldHides, so a hand-rolled site that drew its own count
  // would differ here.
  it("is the one mark a repository section, a subsection and a row all wear, the row alone counting", () => {
    // Arrange
    const folded = openRow(row({ id: "p", children: [row({ id: "c" })] }));
    folded.childrenFold = create(RosterOpenRowChildrenFoldSchema, { fold: { case: "collapsed", value: {} } });
    folded.foldHides = hides(1);
    const section = repoSection({
      id: "repo-1",
      collapsed: true,
      foldHides: 4,
      subsections: [{ id: "sub-1", rows: [row({ id: "s" })], collapsed: true, foldHides: 2 }],
    });
    section.children = [folded, ...section.children];

    // Act
    const drawn = drawWorkspaceRoster(roster({ repos: [section] }), sidebarContext());

    // Assert
    const shapes = [
      [".repo-section", ":scope > .repo-head > .sb-label"],
      [".sb-subsection", ":scope > .sb-subsection-head > .sb-subsection-label"],
      ["[data-roster-row='p']", ":scope > .row > .name"],
    ].map(([boxAt, nameAt]) => {
      const host = drawn.querySelector(boxAt) as HTMLElement;
      const next = (host.querySelector(nameAt) as HTMLElement).nextElementSibling;
      return [host.hasAttribute(FOLD_HIDES_ATTRIBUTE), next?.classList.contains(FOLD_HIDES_CLASS) ?? false];
    });
    expect(shapes).toEqual([
      [true, false],
      [true, false],
      [true, true],
    ]);
  });
});

describe("paintFoldHidesMark", () => {
  it.each([
    { name: "marks a box whose fold hides a workspace", was: false, hides: 2, want: [true, true] },
    { name: "unmarks a box whose fold hides none", was: true, hides: undefined, want: [true, false] },
    { name: "leaves a marked box marked, answering no change", was: true, hides: 3, want: [false, true] },
    { name: "leaves an unmarked box unmarked, answering no change", was: false, hides: undefined, want: [false, false] },
  ])("$name", ({ was, hides, want }) => {
    // Arrange
    const box = document.createElement("div");
    box.toggleAttribute(FOLD_HIDES_ATTRIBUTE, was);
    // Act
    const changed = paintFoldHidesMark(box, hides === undefined ? undefined : create(RosterFoldHidesSchema, { workspaces: hides }), "F");
    // Assert
    expect([changed, box.hasAttribute(FOLD_HIDES_ATTRIBUTE), box.children.length]).toEqual([...want, 0]);
  });

  it("refuses an indicator hiding no workspace", () => {
    expect(() => paintFoldHidesMark(document.createElement("div"), create(RosterFoldHidesSchema, { workspaces: 0 }), "F")).toThrow(MalformedView);
  });
});
