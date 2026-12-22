// @vitest-environment jsdom
// The header of a space, drawn in place of its lead's row. See src/sidebar/space-header.ts.
import { create } from "@bufbuild/protobuf";
import { afterEach, describe, expect, it } from "vitest";
import { SelectInEditorResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_select_in_editor_pb";
import { UpdateSidebarViewResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_sidebar_view_pb";
import {
  RosterFoldHidesSchema,
  RosterOpenRowSpaceMergeQueueCountSchema,
  RosterOpenRowSpaceMergeQueuePausedSchema,
  RosterOpenRowTabSchema,
  RosterRepoDivergenceSchema,
  RosterRowViewedSchema,
  type RosterOpenRow,
} from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import { spaceOf, type RepositorySpace, type Space } from "../../src/sidebar/entries.js";
import { FOLD_HIDES_CLASS } from "../../src/sidebar/fold-hides.js";
import { SPACE_COUNT_CLASS } from "../../src/sidebar/space-count.js";
import { drawRepositoryBox, drawSubsectionBox } from "../../src/sidebar/space-header.js";
import { QUEUE_LAST_MERGE_CLASS, QUEUE_PAUSED_ATTRIBUTE } from "../../src/sidebar/queue-space.js";
import {
  drawRepositorySpace,
  drawRosterRepoDivergence,
  drawSpaceBlocks,
  drawSubsectionSpace,
  headerTakesTab,
  HEADER_INK_ATTRIBUTE,
  repaintSpaceHeader,
  spaceHeadOf,
  spaceKindName,
  SPACE_ICON_ATTRIBUTE,
  SPACE_RING_CLASS,
} from "../../src/sidebar/space-header.js";
import { drawOneShotIcon } from "../../src/status-mark.js";
import { withRepositoryBlocks } from "../roster-families.js";
import { appContext, repoSection, row, sidebarContext } from "./harness.js";

/**
 * A sidebar whose daemon records every select and space fold, in order;
 * `first` settles with the first.
 */
function recording(): { calls: string[]; first: Promise<string>; sc: ReturnType<typeof sidebarContext> } {
  const calls: string[] = [];
  let heard: (call: string) => void = () => undefined;
  const first = new Promise<string>((resolve) => (heard = resolve));
  const note = (call: string): void => {
    calls.push(call);
    heard(call);
  };
  const sc = sidebarContext(
    appContext({
      selectInEditor: (request) => {
        note(`select ${request.workspace?.id ?? ""}${request.narrowKeys === undefined ? "" : " narrowed"}`);
        return create(SelectInEditorResponseSchema, { result: { case: "success", value: { route: { case: "relayed", value: {} } } } });
      },
      updateSidebarView: (request) => {
        const change = request.change;
        note(
          change.case === "foldSection" && change.value.section.case === "space"
            ? `${change.value.fold.case ?? "?"} ${change.value.section.value.id}`
            : `view ${change.case ?? "?"}`,
        );
        return create(UpdateSidebarViewResponseSchema, { result: { case: "success", value: {} } });
      },
    }),
  );
  return { calls, first, sc };
}

/** Repository repo-1's lead, with the init's members, and its space as read. */
function repository(init: Parameters<typeof repoSection>[0] = { id: "repo-1" }): { lead: RosterOpenRow; space: RepositorySpace } {
  const lead = repoSection(init);
  return { lead, space: spaceOf(lead, "R") as RepositorySpace };
}

/** Subsection-kind KIND's header from a repository holding it, and its space as read. */
function subsection(
  kind: "subsection" | "oneShots" | "mergeQueue",
  init: { collapsed?: boolean; current?: boolean; rows?: ReturnType<typeof row>[]; foldHides?: number; tabbed?: boolean; hidden?: number } = {},
): { lead: RosterOpenRow; space: Space } {
  const lead = repoSection({ id: "repo-1", subsections: [{ id: "s1", kind, ...init }] }).children[0];
  return { lead, space: spaceOf(lead, "S") as Space };
}

/** An empty merge queue's space, PAUSED or running: a header alone, hiding none. */
function emptyQueue(paused: boolean): { lead: RosterOpenRow; space: Space } {
  const lead = repoSection({ id: "repo-1", subsections: [{ id: "s1", kind: "mergeQueue" }] }).children[0];
  const kind = lead.space?.kind;
  if (kind?.case !== "mergeQueue") throw new Error("the fixture's space is no merge queue");
  kind.value.count = create(RosterOpenRowSpaceMergeQueueCountSchema, { hidden: 0 });
  if (paused) kind.value.run = { case: "paused", value: create(RosterOpenRowSpaceMergeQueuePausedSchema, {}) };
  return { lead, space: spaceOf(lead, "S") as Space };
}

/** The parts of a header, by class, in order. */
const parts = (head: HTMLElement): string[] => [...head.children].map((el) => el.className);

describe("spaceKindName", () => {
  it.each([
    [{ case: "repository" as const, repository: { id: "r" } as never, divergence: {} as never }, "repository"],
    [{ case: "subsection" as const, id: "s", hidden: undefined }, "subsection"],
    [{ case: "oneShots" as const, id: "o", hidden: undefined }, "one-shots"],
    [{ case: "mergeQueue" as const, header: {} as never }, "merge-queue"],
  ])("names %o", (kind, want) => {
    expect(spaceKindName(kind)).toBe(want);
  });
});

describe("drawRosterRepoDivergence", () => {
  it.each([
    [{ state: { case: "pending" as const, value: {} } }, "ahead/behind not measured yet"],
    [{ state: { case: "counted" as const, value: { branch: "master", upstream: "origin/master", ahead: 2, behind: 7 } } }, "master: 2 ahead, 7 behind origin/master"],
    [{ state: { case: "noUpstream" as const, value: { branch: "main" } } }, "main tracks no upstream"],
    [{ state: { case: "failed" as const, value: { reason: "offline" } } }, "ahead/behind unknown: offline"],
  ])("words %o", (divergence, want) => {
    expect(drawRosterRepoDivergence(create(RosterRepoDivergenceSchema, divergence), "d")).toBe(want);
  });

  it("refuses an unset measurement arm as a malformed view", () => {
    expect(() => drawRosterRepoDivergence(create(RosterRepoDivergenceSchema, {}), "divergence")).toThrow(MalformedView);
  });
});

describe("headerTakesTab", () => {
  it.each([
    [{ case: "numbered" as const, value: { number: 3 } }, true],
    [{ case: "folded" as const, value: {} }, true],
    [{ case: "untabbed" as const, value: {} }, false],
  ])("reads %o", (tab, want) => {
    // Arrange
    const { lead } = repository();
    lead.tab = create(RosterOpenRowTabSchema, { tab });
    // Act / Assert
    expect(headerTakesTab(lead, "R")).toBe(want);
  });

  it("refuses a header with no tab", () => {
    const { lead } = repository();
    lead.tab = undefined;
    expect(() => headerTakesTab(lead, "R")).toThrow(/R\.tab/);
  });
});

describe("drawRepositorySpace", () => {
  afterEach(() => document.body.replaceChildren());

  it("draws today's repository section box, naming its repository and its fold", () => {
    // Act
    const drawn = drawRepositorySpace(repository().lead, repository().space, sidebarContext(), "R");
    // Assert
    expect([drawn.element.className, drawn.element.getAttribute("data-repository"), drawn.element.getAttribute("data-section")]).toEqual([
      "repo repo-section",
      "repo-1",
      "space:lead-repo-1",
    ]);
  });

  it("draws the header as the lead's row of kind repository", () => {
    const drawn = drawRepositorySpace(repository().lead, repository().space, sidebarContext(), "R");
    expect([drawn.head.className, drawn.head.getAttribute("data-space-lead"), drawn.head.getAttribute("data-space-kind")]).toEqual([
      "repo-head",
      "lead-repo-1",
      "repository",
    ]);
  });

  it("labels the header with the space's name, the divergence its hover", () => {
    const { lead, space } = repository({ id: "repo-1", label: "Doom", divergence: { state: { case: "noUpstream", value: { branch: "main" } } } });
    const drawn = drawRepositorySpace(lead, space, sidebarContext(), "R");
    expect([drawn.label.className, drawn.label.textContent, drawn.label.title]).toEqual(["sb-label", "Doom", "main tracks no upstream"]);
  });

  it("draws an untabbed header as today's: its label and its new-subsection control", () => {
    const drawn = drawRepositorySpace(repository().lead, repository().space, sidebarContext(), "R");
    expect(parts(drawn.head)).toEqual(["sb-label", "sb-add"]);
  });

  it("draws a tab slot before the label of a header whose lead takes a tab", () => {
    const { lead, space } = repository({ id: "repo-1", lead: { tabbed: true } });
    expect(parts(drawRepositorySpace(lead, space, sidebarContext(), "R").head)).toEqual(["sb-num", "sb-label", "sb-add"]);
  });

  it("stamps its rows list as the repository's own", () => {
    const drawn = drawRepositorySpace(repository().lead, repository().space, sidebarContext(), "R");
    expect([drawn.body.className, drawn.body.getAttribute("data-subsection")]).toEqual(["rows", ""]);
  });

  it.each([true, false])("draws the header selected while its lead is the selection (%s)", (current) => {
    const { lead, space } = repository({ id: "repo-1", lead: { current } });
    const head = drawRepositorySpace(lead, space, sidebarContext(), "R").head;
    expect([head.classList.contains("current"), head.hasAttribute("data-current")]).toEqual([current, current]);
  });

  it("draws the header selected while its lead's page is shown ahead of the roster", () => {
    const sc = sidebarContext();
    sc.shownAhead = () => "lead-repo-1";
    expect(drawRepositorySpace(repository().lead, repository().space, sc, "R").head.classList.contains("current")).toBe(true);
  });

  it("rises the header's number when the highlight moved to its lead", () => {
    const sc = sidebarContext();
    sc.selectionFade.highlight("ws-elsewhere");
    const { lead, space } = repository({ id: "repo-1", lead: { current: true } });
    expect(drawRepositorySpace(lead, space, sc, "R").head.classList.contains("selection-number-rise")).toBe(true);
  });

  it.each([true, false])("folds the box as the wire says (%s)", (collapsed) => {
    const { lead, space } = repository({ id: "repo-1", collapsed, rows: [row({ id: "ws-1" })] });
    expect(drawRepositorySpace(lead, space, sidebarContext(), "R").element.classList.contains("folded")).toBe(collapsed);
  });

  it("makes the header a fold control only while the space has members", () => {
    const empty = drawRepositorySpace(repository().lead, repository().space, sidebarContext(), "R").head;
    const { lead, space } = repository({ id: "repo-1", rows: [row({ id: "ws-1" })] });
    const full = drawRepositorySpace(lead, space, sidebarContext(), "R").head;
    expect([empty.hasAttribute("data-section-fold"), full.getAttribute("data-folded")]).toEqual([false, "false"]);
  });

  it("draws nothing for a fold hiding a workspace", () => {
    const { lead, space } = repository({ id: "repo-1", collapsed: true, foldHides: 3, rows: [row({ id: "ws-1" })] });
    const drawn = drawRepositorySpace(lead, space, sidebarContext(), "R");
    expect([parts(drawn.head), drawn.element.hasAttribute("data-fold-hides")]).toEqual([["sb-label", "sb-add"], false]);
  });
});

describe("drawSubsectionSpace", () => {

  it.each([
    ["subsection", "s1", "s1"],
    ["oneShots", "s1", "s1"],
    ["mergeQueue", null, null],
  ] as const)("stamps a %s space's box and rows list with its key (%s)", (kind, box, rows) => {
    const { lead, space } = subsection(kind);
    const drawn = drawSubsectionSpace(lead, space, sidebarContext(), "S");
    expect([drawn.element.getAttribute("data-subsection"), drawn.body.getAttribute("data-subsection")]).toEqual([box, rows]);
  });

  it.each([
    ["subsection", "subsection"],
    ["oneShots", "one-shots"],
    ["mergeQueue", "merge-queue"],
  ] as const)("draws today's subsection box for a %s space", (kind, name) => {
    const { lead, space } = subsection(kind);
    const drawn = drawSubsectionSpace(lead, space, sidebarContext(), "S");
    expect([drawn.element.classList.contains("sb-subsection"), drawn.head.className, drawn.label.className, drawn.element.getAttribute("data-space-kind")]).toEqual([
      true,
      "sb-subsection-head",
      "sb-subsection-label",
      name,
    ]);
  });

  it.each([
    ["subsection", ["sb-subsection-label", "sb-subsection-delete"]],
    ["oneShots", ["st st-glyph", "sb-subsection-label"]],
    ["mergeQueue", ["sb-mq-glyph", "sb-subsection-label", SPACE_COUNT_CLASS]],
  ] as const)("draws only a subsection the user made with its ×: %s", (kind, want) => {
    const { lead, space } = subsection(kind);
    expect(parts(drawSubsectionSpace(lead, space, sidebarContext(), "S").head)).toEqual(want);
  });

  it.each([
    ["subsection", "double-click to rename"],
    ["oneShots", ""],
  ] as const)("offers the rename on the name of a %s space: %s", (kind, title) => {
    const { lead, space } = subsection(kind);
    expect(drawSubsectionSpace(lead, space, sidebarContext(), "S").label.title).toBe(title);
  });

  it("draws a tab slot before the name of a header whose lead takes a tab", () => {
    const { lead, space } = subsection("mergeQueue", { tabbed: true });
    expect(parts(drawSubsectionSpace(lead, space, sidebarContext(), "S").head)).toEqual(["sb-num", "sb-mq-glyph", "sb-subsection-label", SPACE_COUNT_CLASS]);
  });

  it("draws neither a mark nor a fold count for a fold hiding a workspace", () => {
    const { lead, space } = subsection("subsection", { collapsed: true, foldHides: 2, rows: [row({ id: "ws-1" })] });
    const drawn = drawSubsectionSpace(lead, space, sidebarContext(), "S");
    expect([drawn.element.hasAttribute("data-fold-hides"), drawn.head.querySelector(`.${FOLD_HIDES_CLASS}`)]).toEqual([false, null]);
  });

  it.each([
    ["subsection", false, ["sb-subsection-label", SPACE_COUNT_CLASS, "sb-subsection-delete"]],
    ["subsection", true, ["sb-subsection-label", SPACE_COUNT_CLASS, "sb-subsection-delete"]],
    ["oneShots", false, ["st st-glyph", "sb-subsection-label", SPACE_COUNT_CLASS]],
    ["oneShots", true, ["st st-glyph", "sb-subsection-label", SPACE_COUNT_CLASS]],
  ] as const)("draws a %s space's hidden count after its name, folded %s", (kind, collapsed, want) => {
    const { lead, space } = subsection(kind, { hidden: 2, collapsed, rows: [row({ id: "ws-1" })] });
    const head = drawSubsectionSpace(lead, space, sidebarContext(), "S").head;
    expect([parts(head), head.querySelector(`.${SPACE_COUNT_CLASS}`)?.textContent]).toEqual([want, "(2)"]);
  });

  it.each([["subsection"], ["oneShots"]] as const)("draws no count on a %s space that hides nothing", (kind) => {
    const { lead, space } = subsection(kind, { hidden: 0, rows: [row({ id: "ws-1" })] });
    expect(drawSubsectionSpace(lead, space, sidebarContext(), "S").head.querySelector(`.${SPACE_COUNT_CLASS}`)).toBeNull();
  });

  it.each([["subsection"], ["oneShots"]] as const)("draws no count on a %s space from a daemon of the previous build", (kind) => {
    const { lead, space } = subsection(kind);
    expect(drawSubsectionSpace(lead, space, sidebarContext(), "S").head.querySelector(`.${SPACE_COUNT_CLASS}`)).toBeNull();
  });

  it("refuses a repository's space", () => {
    const { lead, space } = repository();
    expect(() => drawSubsectionSpace(lead, space, sidebarContext(), "S")).toThrow(/drawn as a subsection/);
  });
});

describe("the header's click rule", () => {
  afterEach(() => document.body.replaceChildren());

  it.each([{ collapsed: false }, { collapsed: true }])(
    "only selects a repository whose lead is not the selection and never asks its fold (collapsed $collapsed)",
    async ({ collapsed }) => {
      // Arrange
      const { calls, first, sc } = recording();
      const { lead, space } = repository({ id: "repo-1", collapsed, rows: [row({ id: "ws-1" })] });
      const drawn = drawRepositorySpace(lead, space, sc, "R");
      document.body.appendChild(drawn.element);
      // Act
      drawn.head.click();
      // Assert
      expect([await first, calls]).toEqual(["select lead-repo-1", ["select lead-repo-1"]]);
      expect(drawn.element.classList.contains("folded")).toBe(collapsed);
    },
  );

  it.each([
    { collapsed: false, ask: "collapse" },
    { collapsed: true, ask: "expand" },
  ])("asks the other fold of a selected repository by naming its lead ($ask)", async ({ collapsed, ask }) => {
    // Arrange
    const { first, sc } = recording();
    const { lead, space } = repository({ id: "repo-1", collapsed, lead: { current: true }, rows: [row({ id: "ws-1" })] });
    const drawn = drawRepositorySpace(lead, space, sc, "R");
    document.body.appendChild(drawn.element);
    // Act
    drawn.head.click();
    // Assert
    expect(await first).toBe(`${ask} lead-repo-1`);
  });

  it("selects again a selected space with no members", async () => {
    const { first, sc } = recording();
    const { lead, space } = repository({ id: "repo-1", lead: { current: true } });
    const drawn = drawRepositorySpace(lead, space, sc, "R");
    document.body.appendChild(drawn.element);
    drawn.head.click();
    expect(await first).toBe("select lead-repo-1");
  });

  it("only selects the merge queue space's lead when it is not the selection", async () => {
    const { calls, first, sc } = recording();
    const { lead, space } = subsection("mergeQueue", { rows: [row({ id: "ws-1" })] });
    const drawn = drawSubsectionSpace(lead, space, sc, "S");
    document.body.appendChild(drawn.element);
    drawn.head.click();
    expect([await first, calls]).toEqual(["select s1", ["select s1"]]);
  });

  it("only selects a subsection's lead when it is not the selection", async () => {
    const { calls, first, sc } = recording();
    const { lead, space } = subsection("subsection", { rows: [row({ id: "ws-1" })] });
    const drawn = drawSubsectionSpace(lead, space, sc, "S");
    document.body.appendChild(drawn.element);
    drawn.head.click();
    expect([await first, calls]).toEqual(["select s1", ["select s1"]]);
  });

  it("folds the one-shots space while its lead is the selection", async () => {
    const { first, sc } = recording();
    const { lead, space } = subsection("oneShots", { current: true, rows: [row({ id: "ws-1" })] });
    const drawn = drawSubsectionSpace(lead, space, sc, "S");
    document.body.appendChild(drawn.element);
    drawn.head.click();
    expect(await first).toBe("collapse s1");
  });

  it("neither selects nor folds on a click of a subsection's ×", () => {
    // Arrange
    const { calls, sc } = recording();
    const { lead, space } = subsection("subsection", { current: true, rows: [row({ id: "ws-1" })] });
    const drawn = drawSubsectionSpace(lead, space, sc, "S");
    document.body.appendChild(drawn.element);
    // Act
    (drawn.head.querySelector(".sb-subsection-delete") as HTMLElement).click();
    // Assert
    expect([calls.filter((call) => !call.startsWith("view")), drawn.element.classList.contains("folded")]).toEqual([[], false]);
  });
});

describe("drawSpaceBlocks", () => {
  it("draws one block per repository the lead holds workspaces of, in order", () => {
    const lead = withRepositoryBlocks(repoSection({ id: "repo-1" }), [
      { repo: "repo-2", rows: [row({ id: "x" })] },
      { repo: "repo-3", rows: [row({ id: "y" })] },
    ]);
    expect(drawSpaceBlocks(lead, sidebarContext(), "R").map((block) => block.getAttribute("data-repository-block"))).toEqual(["repo-2", "repo-3"]);
  });

  it("draws none for a lead with no other repository's workspace", () => {
    expect(drawSpaceBlocks(repoSection({ id: "repo-1" }), sidebarContext(), "R")).toEqual([]);
  });
});

describe("spaceHeadOf", () => {
  it("answers the box's one header", () => {
    const drawn = drawRepositorySpace(repository().lead, repository().space, sidebarContext(), "R");
    expect(spaceHeadOf(drawn.element, "R")).toBe(drawn.head);
  });

  it("refuses a box drawn with no header", () => {
    expect(() => spaceHeadOf(document.createElement("div"), "R")).toThrow(/drawn with 0 headers/);
  });
});

describe("repaintSpaceHeader", () => {
  it("repaints the highlight a switch moved, in place", () => {
    // Arrange
    const drawn = drawRepositorySpace(repository().lead, repository().space, sidebarContext(), "R");
    const { lead, space } = repository({ id: "repo-1", lead: { current: true } });
    // Act
    const repainted = repaintSpaceHeader(drawn.element, lead, space, sidebarContext(), "R");
    // Assert
    expect([repainted, drawn.head.classList.contains("current")]).toEqual([1, true]);
  });

  it("rises the header's number when a repaint moves the highlight to its lead", () => {
    // Arrange
    const sc = sidebarContext();
    sc.selectionFade.highlight("ws-elsewhere");
    const drawn = drawRepositorySpace(repository().lead, repository().space, sc, "R");
    const { lead, space } = repository({ id: "repo-1", lead: { current: true } });
    // Act
    repaintSpaceHeader(drawn.element, lead, space, sc, "R");
    // Assert
    expect(drawn.head.classList.contains("selection-number-rise")).toBe(true);
  });

  it("repaints nothing for a changed fold indicator", () => {
    // Arrange
    const { lead: before, space } = repository({ id: "repo-1", collapsed: true, rows: [row({ id: "ws-1" })] });
    const drawn = drawRepositorySpace(before, space, sidebarContext(), "R");
    const { lead } = repository({ id: "repo-1", collapsed: true, rows: [row({ id: "ws-1" })] });
    lead.foldHides = create(RosterFoldHidesSchema, { workspaces: 1 });
    // Act
    const repainted = repaintSpaceHeader(drawn.element, lead, space, sidebarContext(), "R");
    // Assert
    expect([repainted, drawn.element.hasAttribute("data-fold-hides"), drawn.head.querySelector(`.${FOLD_HIDES_CLASS}`)]).toEqual([0, false, null]);
  });

  it.each([
    ["drawing", (lead: RosterOpenRow, space: RepositorySpace): void => void drawRepositorySpace(lead, space, sidebarContext(), "R")],
    [
      "repainting",
      (lead: RosterOpenRow, space: RepositorySpace): void => {
        const { lead: sound } = repository({ id: "repo-1", collapsed: true, rows: [row({ id: "ws-1" })] });
        repaintSpaceHeader(drawRepositorySpace(sound, space, sidebarContext(), "R").element, lead, space, sidebarContext(), "R");
      },
    ],
  ] as const)("refuses a fold indicator hiding no workspace when %s a header", (_when, act) => {
    // Arrange
    const { lead, space } = repository({ id: "repo-1", collapsed: true, rows: [row({ id: "ws-1" })] });
    lead.foldHides = create(RosterFoldHidesSchema, { workspaces: 0 });
    // Act / Assert
    expect(() => act(lead, space)).toThrow(MalformedView);
  });

  it("makes the header a fold control once its space gains its first member", async () => {
    // Arrange
    const { first, sc } = recording();
    const empty = repository({ id: "repo-1", lead: { current: true } });
    const drawn = drawRepositorySpace(empty.lead, empty.space, sc, "R");
    document.body.appendChild(drawn.element);
    const { lead, space } = repository({ id: "repo-1", lead: { current: true }, rows: [row({ id: "ws-1" })] });
    // Act
    const repainted = repaintSpaceHeader(drawn.element, lead, space, sc, "R");
    const folded = drawn.head.getAttribute("data-folded");
    drawn.head.click();
    // Assert
    expect([repainted, folded, await first]).toEqual([1, "false", "collapse lead-repo-1"]);
    document.body.replaceChildren();
  });

  it("drops the header's fold once its space loses its last member", async () => {
    // Arrange
    const { first, sc } = recording();
    const { lead: before, space } = repository({ id: "repo-1", lead: { current: true }, rows: [row({ id: "ws-1" })] });
    const drawn = drawRepositorySpace(before, space, sc, "R");
    document.body.appendChild(drawn.element);
    // Act
    const repainted = repaintSpaceHeader(drawn.element, repository({ id: "repo-1", lead: { current: true } }).lead, space, sc, "R");
    drawn.head.click();
    // Assert
    expect([repainted, drawn.head.hasAttribute("data-section-fold"), await first]).toEqual([1, false, "select lead-repo-1"]);
    document.body.replaceChildren();
  });

  it("repaints nothing for the wire it was drawn from", () => {
    const { lead, space } = repository();
    const drawn = drawRepositorySpace(lead, space, sidebarContext(), "R");
    expect(repaintSpaceHeader(drawn.element, lead, space, sidebarContext(), "R")).toBe(0);
  });

  it("refuses a header drawn for another lead", () => {
    const drawn = drawRepositorySpace(repository().lead, repository().space, sidebarContext(), "R");
    const { lead, space } = repository({ id: "repo-1", lead: { id: "other" } });
    expect(() => repaintSpaceHeader(drawn.element, lead, space, sidebarContext(), "R")).toThrow(/drawn for another lead/);
  });
});

describe("the one-shots and merge queue spaces' ring and icon", () => {
  it.each([
    ["oneShots", true],
    ["subsection", false],
    ["mergeQueue", true],
  ] as const)("rings a %s space: %s", (kind, ringed) => {
    const { lead, space } = subsection(kind);
    expect(drawSubsectionSpace(lead, space, sidebarContext(), "S").element.classList.contains(SPACE_RING_CLASS)).toBe(ringed);
  });

  it("rings no repository's space", () => {
    expect(drawRepositorySpace(repository().lead, repository().space, sidebarContext(), "R").element.classList.contains(SPACE_RING_CLASS)).toBe(false);
  });

  it("draws the one-shot mark before the one-shots space's name", () => {
    const { lead, space } = subsection("oneShots");
    const drawn = drawSubsectionSpace(lead, space, sidebarContext(), "S");
    expect([drawn.label.previousElementSibling?.getAttribute(SPACE_ICON_ATTRIBUTE), drawn.label.previousElementSibling?.getAttribute("data-glyph")]).toEqual([
      "one-shots",
      "target",
    ]);
  });

  it("draws the icon after the tab slot of a one-shots lead that takes a tab", () => {
    const { lead, space } = subsection("oneShots", { tabbed: true });
    const parts = [...drawSubsectionSpace(lead, space, sidebarContext(), "S").head.children].map((el) => el.getAttribute(SPACE_ICON_ATTRIBUTE) ?? el.className);
    expect(parts).toEqual(["sb-num", "one-shots", "sb-subsection-label"]);
  });

  it.each(["subsection", "mergeQueue"] as const)("draws no icon on a %s space's header", (kind) => {
    const { lead, space } = subsection(kind);
    expect(drawSubsectionSpace(lead, space, sidebarContext(), "S").head.querySelector(`[${SPACE_ICON_ATTRIBUTE}]`)).toBeNull();
  });

  it("draws the icon as the one-shot mark's glyph, through the shared drawer", () => {
    const { lead, space } = subsection("oneShots");
    const icon = drawSubsectionSpace(lead, space, sidebarContext(), "S").head.querySelector(`[${SPACE_ICON_ATTRIBUTE}]`) as HTMLElement;
    expect(icon.outerHTML).toBe(withIconAttribute(drawOneShotIcon()).outerHTML);
  });
});

/** ICON as the header marks it. */
function withIconAttribute(icon: HTMLElement): HTMLElement {
  icon.setAttribute(SPACE_ICON_ATTRIBUTE, "one-shots");
  return icon;
}

describe("the header's shift-click", () => {
  afterEach(() => document.body.replaceChildren());

  it("selects the lead with the number keys narrowed", async () => {
    // Arrange
    const { first, sc } = recording();
    const { lead, space } = repository({ id: "repo-1", rows: [row({ id: "ws-1" })] });
    const drawn = drawRepositorySpace(lead, space, sc, "R");
    document.body.appendChild(drawn.element);
    // Act
    drawn.head.dispatchEvent(new MouseEvent("click", { bubbles: true, shiftKey: true }));
    // Assert
    expect(await first).toBe("select lead-repo-1 narrowed");
  });

  it("narrows on the selected space's header, and never folds it", async () => {
    // Arrange
    const { first, calls, sc } = recording();
    const { lead, space } = repository({ id: "repo-1", lead: { current: true }, rows: [row({ id: "ws-1" })] });
    const drawn = drawRepositorySpace(lead, space, sc, "R");
    document.body.appendChild(drawn.element);
    // Act
    drawn.head.dispatchEvent(new MouseEvent("click", { bubbles: true, shiftKey: true }));
    // Assert
    expect([await first, calls, drawn.element.classList.contains("folded")]).toEqual([
      "select lead-repo-1 narrowed",
      ["select lead-repo-1 narrowed"],
      false,
    ]);
  });

  it("takes a tab slot for a lead whose tab is unnumbered", () => {
    const { lead } = repository();
    lead.tab = create(RosterOpenRowTabSchema, { tab: { case: "unnumbered", value: {} } });
    expect(headerTakesTab(lead, "R")).toBe(true);
  });
});

describe("the boxes a space is drawn in", () => {
  it("draws a repository's box: its header's label and an empty rows list", () => {
    const drawn = drawRepositoryBox("doom");
    expect([drawn.element.className, parts(drawn.head), drawn.label.textContent, drawn.body.className, drawn.body.children.length]).toEqual([
      "repo repo-section",
      ["sb-label"],
      "doom",
      "rows",
      0,
    ]);
  });

  it.each([
    ["subsection", 2, "subsection", ["sb-subsection-label", SPACE_COUNT_CLASS], false],
    ["oneShots", 1, "one-shots", ["st st-glyph", "sb-subsection-label", SPACE_COUNT_CLASS], true],
    ["subsection", undefined, "subsection", ["sb-subsection-label"], false],
    ["subsection", 0, "subsection", ["sb-subsection-label"], false],
  ] as const)("draws a %s's box counting %s", (kind, count, name, want, ringed) => {
    const drawn = drawSubsectionBox("notes", kind, count);
    expect([
      drawn.element.classList.contains("sb-subsection"),
      drawn.element.getAttribute("data-space-kind"),
      parts(drawn.head),
      drawn.element.classList.contains("sb-space-ring"),
      drawn.body.className,
    ]).toEqual([true, name, want, ringed, "rows"]);
  });

  it("is the box every Open space header is drawn in", () => {
    // The Open section's drawers build on these boxes, so a hand-built
    // header with other classes fails here.
    const { lead, space } = subsection("oneShots", { hidden: 1 });
    const open = drawSubsectionSpace(lead, space, sidebarContext(), "S");
    const box = drawSubsectionBox(space.name, "oneShots", 1);
    expect([open.element.className, parts(open.head).filter((c) => c !== "sb-num")]).toEqual([box.element.className, parts(box.head)]);
  });
});

describe("an empty merge queue's space", () => {
  it.each([
    ["an empty running queue draws its header alone in its ring", false, null],
    ["an empty paused queue draws its header alone in its paused ring", true, "pause"],
  ])("%s", (_name, paused, wantPaused) => {
    // Arrange
    const { lead, space } = emptyQueue(paused);

    // Act
    const drawn = drawSubsectionSpace(lead, space, sidebarContext(), "S");

    // Assert
    expect([
      drawn.element.classList.contains(SPACE_RING_CLASS),
      drawn.element.getAttribute(QUEUE_PAUSED_ATTRIBUTE),
      drawn.head.querySelector(`.${SPACE_COUNT_CLASS}`),
      drawn.head.querySelector(`.${QUEUE_LAST_MERGE_CLASS}`),
      drawn.body.children.length,
    ]).toEqual([true, wantPaused, null, null, 0]);
  });
});

describe("a header's name wears its lead's status ink", () => {
  afterEach(() => document.body.replaceChildren());

  /** LEAD's own row, set to STATUS with the viewed marker when VIEWED. */
  const setLead = (lead: RosterOpenRow, status: string, viewed = false): void => {
    const lead_row = lead.row;
    if (lead_row === undefined) throw new Error("the fixture's lead has no row");
    lead_row.status = { case: status as "done", value: {} } as never;
    lead_row.viewed = viewed ? create(RosterRowViewedSchema, {}) : undefined;
  };
  const inkOf = (head: HTMLElement): string | null => head.firstElementChild?.nextElementSibling?.getAttribute(HEADER_INK_ATTRIBUTE) ?? head.querySelector(".sb-label, .sb-subsection-label")?.getAttribute(HEADER_INK_ATTRIBUTE) ?? null;

  it.each([
    ["a working lead inks a repository's name red", "thinking", false, "tone-red"],
    ["an unviewed done lead inks a repository's name green", "done", false, "tone-green"],
    ["a viewed done lead leaves a repository's own ink", "done", true, null],
  ])("%s", (_name, status, viewed, want) => {
    // Arrange
    const { lead, space } = repository();
    setLead(lead, status, viewed);
    // Act
    const drawn = drawRepositorySpace(lead, space, sidebarContext(), "R");
    // Assert
    expect(inkOf(drawn.head)).toBe(want);
  });

  it("inks a subsection's name too, whatever its fold", () => {
    // Arrange
    const { lead, space } = subsection("subsection");
    setLead(lead, "thinking");
    // Act
    const drawn = drawSubsectionSpace(lead, space, sidebarContext(), "S");
    // Assert
    expect(inkOf(drawn.head)).toBe("tone-red");
  });

  it("repaints the ink in place when the lead's status changes", () => {
    // Arrange
    const { lead, space } = repository();
    setLead(lead, "done");
    const drawn = drawRepositorySpace(lead, space, sidebarContext(), "R");
    setLead(lead, "thinking");
    // Act
    const repainted = repaintSpaceHeader(drawn.element, lead, space, sidebarContext(), "R");
    // Assert
    expect([inkOf(drawn.head), repainted]).toEqual(["tone-red", 1]);
  });

  it("repaints nothing when the lead's ink is unchanged", () => {
    const { lead, space } = repository();
    setLead(lead, "thinking");
    const drawn = drawRepositorySpace(lead, space, sidebarContext(), "R");
    expect(repaintSpaceHeader(drawn.element, lead, space, sidebarContext(), "R")).toBe(0);
  });
});
