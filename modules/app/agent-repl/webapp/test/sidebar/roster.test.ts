// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { create } from "@bufbuild/protobuf";
import {
  UpdateSidebarViewResponseSchema,
  type UpdateSidebarViewRequest,
  type UpdateSidebarViewResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_sidebar_view_pb";
import {
  RosterLabelSchema,
  RosterOpenRowRecencyGutterSchema,
  RosterSectionHeaderSchema,
  RosterBacklogSectionSchema,
  RosterFinishedRowsSchema,
  RosterCurrentWorkspaceSchema,
  WorkspaceRosterSchema,
  RosterFoldHidesSchema,
  RosterRepositoryViewSchema,
  type RosterOpenRow,
  type RosterBacklogSection,
} from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { FOLD_HIDES_ATTRIBUTE, FOLD_HIDES_CLASS } from "../../src/sidebar/fold-hides.js";
import { SPACE_COUNT_CLASS } from "../../src/sidebar/space-count.js";
import { ADD_CONTROL_CLASS } from "../../src/sidebar/add-control.js";
import { SetWorkspaceBackloggedResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_set_workspace_backlogged_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import type { MergedPages } from "../../src/sidebar/context.js";
import { MERGED_MORE_CLASS, MERGED_PAGE_CLASS, MERGED_PAGE_SIZE } from "../../src/sidebar/merged-pages.js";
import { DEPLOYS_SECTION_ATTRIBUTE } from "../../src/sidebar/deploys-fold.js";
import { RepositoryRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { spaceFoldKey } from "../../src/sidebar/context.js";
import {
  MERGED_GROUP_CLASS,
  MERGED_TODAY_COUNT_CLASS,
  backlogRegions,
  createRosterDrawer,
  rosterDrawChanged,
  disposeWorkspaceRoster,
  drawFoldHeader,
  drawGroupedSection,
  drawHeadedSection,
  drawRepositoryGroup,
  GROUPLESS_ATTRIBUTE,
  drawSectionLabel,
  drawWorkspaceRoster,
  mergedTodayCommitsText,
  OPEN_COUNT_CLASS,
  OPEN_SECTION_CLASS,
  paintRepositorySpace,
  SECTION_LABEL_CLASS,
  todaysMerges,
  mergedTodayCountText,
  mergedGroupFacts,
  mergedSectionFacts,
} from "../../src/sidebar/roster.js";
import { repositorySpaces } from "../../src/sidebar/entries.js";
import { sectionMenu } from "../roster-families.js";
import { RESIZE_HANDLE_CLASS } from "../../src/sidebar/section-resize.js";
import { BAND_SIZED_ATTRIBUTE } from "../../src/sidebar/band-fit.js";
import { REARRANGED_ATTRIBUTE } from "../../src/drag.js";
import { cascadedValue, inRail } from "../stylesheet.js";
import { formatAge } from "../../src/duration.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";
import {
  appContext,
  drawnEntries,
  fakeTicker,
  allMergesLoaded,
  backlogSection,
  groupedBacklogSection,
  mergedBand,
  mergedGroup,
  mergedSection,
  mergedRowsOf,
  noMergesLoaded,
  NOW,
  pagesOfTen,
  repoLeadId,
  repoSection,
  roster,
  row,
  sidebarContext,
  startOfToday,
  startOfTomorrow,
} from "./harness.js";

// Imported at collection, not inside a test, so the transform never counts
// against a test's timeout.

const VIEW_OK = create(UpdateSidebarViewResponseSchema, { result: { case: "success", value: {} } });
const VIEW_UNKNOWN_WORKSPACE = create(UpdateSidebarViewResponseSchema, {
  result: { case: "error", value: { cause: { case: "unknownWorkspace", value: {} } } },
});
/** One settled merge, so the merged band draws. */
const MERGED_ROW = row({ id: "ws-9", finished: true, status: { case: "merged", value: {} } });
/** One hidden workspace, so the backlog draws. */
const BACKLOG_ROW = row({ id: "ws-8" });

async function click(control: Element): Promise<void> {
  (control as HTMLElement).dispatchEvent(new MouseEvent("click", { bubbles: true }));
  await new Promise((resolve) => globalThis.setTimeout(resolve, 0));
}

/** The rail's one pane: the open section, then the hidden and merged bands. */
function pane(drawn: HTMLElement): HTMLElement {
  return drawn.querySelector(".sb-pane") as HTMLElement;
}

/** Each band viewport the faded foot is or is not painted on (styles.css), and whether it is. */
const BAND_FOOT_FADES = [
  { name: "fades a capped Backlog viewport while rows lie below it", cls: "backlog-section", region: "rows", attrs: ["data-band-more"], want: true },
  { name: "leaves a Backlog viewport with nothing below unfaded", cls: "backlog-section", region: "rows", attrs: [], want: false },
  { name: "fades a capped Recently Merged viewport while rows lie below it", cls: "merged-section", region: "rows", attrs: ["data-band-more"], want: true },
  { name: "leaves a Recently Merged viewport with nothing below unfaded", cls: "merged-section", region: "rows", attrs: [], want: false },
  { name: "fades a stretched Recently Merged viewport while rows lie below it", cls: "merged-section", region: "rows", attrs: ["data-band-stretched", "data-band-more"], want: true },
  { name: "fades a capped Open viewport while rows lie below it", cls: "open-section", region: "sb-sections", attrs: ["data-band-more"], want: true },
  { name: "fades a stretched Open viewport while rows lie below it", cls: "open-section", region: "sb-sections", attrs: ["data-band-stretched", "data-band-more"], want: true },
  { name: "leaves an Open viewport with nothing below unfaded", cls: "open-section", region: "sb-sections", attrs: [], want: false },
  { name: "leaves a stretched Open viewport with nothing below unfaded", cls: "open-section", region: "sb-sections", attrs: ["data-band-stretched"], want: false },
];

describe("the sections", () => {
  it("draws one section per repository, in the resolver's order", () => {
    const drawn = drawWorkspaceRoster(
      roster({ repos: [repoSection({ id: "b" }), repoSection({ id: "a" })] }),
      sidebarContext(),
    );
    const keys = [...pane(drawn).querySelectorAll(".repo.repo-section")].map(
      (el) => el.getAttribute("data-section"),
    );
    expect(keys).toEqual([spaceFoldKey(repoLeadId("b")), spaceFoldKey(repoLeadId("a"))]);
  });

  it("draws the repository's label", () => {
    const drawn = drawWorkspaceRoster(
      roster({ repos: [repoSection({ id: "repo-1", label: "doom" })] }),
      sidebarContext(),
    );
    expect(pane(drawn).querySelector(".repo-section .sb-label")?.textContent).toBe("doom");
  });

  // A JUST-REGISTERED REPOSITORY HAS NO ROWS. RegisterRepository (SPC j .)
  // mints a repository with no workspace under it, and the section IS the only
  // evidence the registration landed -- so it draws, header and all, rather
  // than being skipped as an empty band the way recently-merged is.
  it("draws a repository section with no rows at all", () => {
    const drawn = drawWorkspaceRoster(
      roster({ repos: [repoSection({ id: "repo-new", label: "just-registered", rows: [] })] }),
      sidebarContext(),
    );
    const section = pane(drawn).querySelector(
      ".repo-section",
    ) as HTMLElement;
    expect(section).not.toBeNull();
    expect(section.hidden).toBe(false);
  });

  it("draws the label of a repository section with no rows", () => {
    const drawn = drawWorkspaceRoster(
      roster({ repos: [repoSection({ id: "repo-new", label: "just-registered", rows: [] })] }),
      sidebarContext(),
    );
    expect(pane(drawn).querySelector(".repo-section .sb-label")?.textContent).toBe(
      "just-registered",
    );
  });

  it("offers each space with members a fold toggle", () => {
    const drawn = drawWorkspaceRoster(
      roster({ repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })] }),
      sidebarContext(),
    );
    expect(pane(drawn).querySelector(".repo-section [data-section-fold]")).not.toBeNull();
  });

  it.each([
    [false, false],
    [true, true],
  ])("draws a repository section collapsed=%s folded=%s, as the daemon says", (collapsed, folded) => {
    const drawn = drawWorkspaceRoster(
      roster({ repos: [repoSection({ id: "repo-1", collapsed, rows: [row({ id: "ws-1" })] })] }),
      sidebarContext(),
    );
    expect(pane(drawn).querySelector(".open-section .repo")?.classList.contains("folded")).toBe(folded);
  });

  it.each([
    [false, "var(--repo-head-expanded)"],
    [true, "var(--repo-head-collapsed)"],
  ])("colors a repository header collapsed=%s with %s", (collapsed, want) => {
    const drawn = drawWorkspaceRoster(roster({ repos: [repoSection({ id: "repo-1", collapsed, rows: [row({ id: "ws-1" })] })] }), sidebarContext());
    inRail(drawn, (rail) => {
      const header = rail.querySelector(".repo-section > .repo-head") as HTMLElement;
      expect(cascadedValue(header, "color")).toBe(want);
    });
  });

  it.each([".repo-section"])("draws no fold triangle on the %s header, the header itself the fold control", (selector) => {
    const merged = row({ id: "ws-m", finished: true, when: { case: "merged", value: { atMs: BigInt(NOW) } } });
    const drawn = drawWorkspaceRoster(roster({ repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })], merged: mergedSection([merged], false) }), sidebarContext());
    const header = pane(drawn).querySelector<HTMLElement>(`${selector} > .repo-head`)!;
    expect([header.querySelector(".tri"), header.hasAttribute("data-section-fold"), header.textContent?.includes("▾")]).toEqual([null, true, false]);
  });

  it("pads a repository's header above and below 30% less than the band headers'", () => {
    // Arrange
    const drawn = drawWorkspaceRoster(roster({ repos: [repoSection({ id: "repo-1" })] }), sidebarContext());
    // Act
    const pads = inRail(drawn, (rail) => {
      const header = rail.querySelector(".repo-section > .repo-head") as HTMLElement;
      return [
        cascadedValue(header, "padding-top"),
        cascadedValue(header, "padding-bottom"),
        cascadedValue(rail, "--repo-head-pad-top"),
        cascadedValue(rail, "--repo-head-pad-bottom"),
      ];
    });
    // Assert
    expect(pads).toEqual([
      "calc(var(--repo-head-pad-top) * 0.7)",
      "calc(var(--repo-head-pad-bottom) * 0.7)",
      "0.45rem",
      "0.25rem",
    ]);
  });

  it("keeps a repository header's side padding the band headers'", () => {
    // Arrange
    const drawn = drawWorkspaceRoster(roster({ repos: [repoSection({ id: "repo-1" })] }), sidebarContext());
    // Act
    const sides = inRail(drawn, (rail) => {
      const header = rail.querySelector(".repo-section > .repo-head") as HTMLElement;
      return [cascadedValue(header, "padding-left"), cascadedValue(header, "padding-right")];
    });
    // Assert
    expect(sides).toEqual(["0.7rem", "0.7rem"]);
  });

  it("shows the pointer across a repository's whole header", () => {
    const drawn = drawWorkspaceRoster(roster({ repos: [repoSection({ id: "repo-1" })] }), sidebarContext());
    expect(inRail(drawn, (rail) => cascadedValue(rail.querySelector(".repo-section > .repo-head") as HTMLElement, "cursor"))).toBe("pointer");
  });

  it("sets a repository's name a step smaller than the band headers", () => {
    // Arrange
    const drawn = drawWorkspaceRoster(roster({ repos: [repoSection({ id: "repo-1", collapsed: true, foldHides: 1 })] }), sidebarContext());
    // Act
    const sizes = inRail(drawn, (rail) => [
      cascadedValue(rail.querySelector(".repo-section > .repo-head") as HTMLElement, "font-size"),
      cascadedValue(rail.querySelector(".open-section > .repo-head") as HTMLElement, "font-size"),
    ]);
    // Assert
    expect(sizes).toEqual(["calc(0.7rem * var(--sidebar-text-scale))", "calc(0.75rem * var(--sidebar-text-scale))"]);
  });

  it("marks a repository section so its header takes its fold's grey", () => {
    const drawn = drawWorkspaceRoster(roster({ repos: [repoSection({ id: "repo-1" })] }), sidebarContext());
    expect(pane(drawn).querySelector(".open-section .repo")?.classList.contains("repo-section")).toBe(true);
  });
});

/** A daemon that records every UpdateSidebarView and answers ANSWER. */
function viewDaemon(answer: UpdateSidebarViewResponse = VIEW_OK): {
  asked: UpdateSidebarViewRequest[];
  sc: ReturnType<typeof sidebarContext>;
} {
  const asked: UpdateSidebarViewRequest[] = [];
  const sc = sidebarContext(
    appContext({
      updateSidebarView: (request) => {
        asked.push(request);
        return answer;
      },
    }),
  );
  return { asked, sc };
}

/** The section and fold one recorded fold change named. */
function foldAsked(request: UpdateSidebarViewRequest): { section: string | undefined; id: string; fold: string | undefined } {
  if (request.change.case !== "foldSection") return { section: request.change.case, id: "", fold: undefined };
  const section = request.change.value.section;
  const id = section.case === "space" ? section.value.id : "";
  return { section: section.case, id, fold: request.change.value.fold.case };
}

/** Repository repo-1's space, its lead the selection, holding one workspace, collapsed when COLLAPSED. */
const SELECTED_REPOSITORY = (collapsed = false): ReturnType<typeof roster> =>
  roster({ repos: [repoSection({ id: "repo-1", collapsed, lead: { current: true }, rows: [row({ id: "ws-1" })] })] });

const FOLDING_SECTIONS = [
  {
    // A REPOSITORY'S SPACE FOLDS ON A CLICK OF ITS HEADER WHILE ITS LEAD IS
    // THE SELECTION (owner rulings B8 and B9), naming its lead.
    kind: "space",
    roster: (collapsed: boolean) =>
      roster({ repos: [repoSection({ id: "repo-1", collapsed, lead: { current: true }, rows: [row({ id: "ws-1" })] })] }),
    selector: ".repo-section",
    id: repoLeadId("repo-1"),
  },
  // OPEN, RECENTLY MERGED AND BACKLOG NEVER FOLD (owner ruling A6): their
  // header is the section heading (section-heading.test.ts).
] as const;

describe("paintRepositorySpace", () => {
  /** Repository A's space with subsections SUBS, drawn, and its element. */
  const drawnSpace = (subs: string[]): HTMLElement => {
    const drawn = drawWorkspaceRoster(roster({ repos: [repoSection({ id: "a", subsections: subs.map((id) => ({ id })) })] }), sidebarContext());
    return drawn.querySelector(".repo-section") as HTMLElement;
  };
  /** Repository A's space with subsections SUBS, read as the drawer reads it. */
  const wired = (subs: string[]) =>
    repositorySpaces(create(RosterRepositoryViewSchema, { spaces: [repoSection({ id: "a", subsections: subs.map((id) => ({ id })) })] }), "v")[0];

  it("refuses a drawn space whose subsections are not the wire's", () => {
    // Arrange
    const element = drawnSpace(["s1"]);
    const { row: lead, space } = wired(["s1", "s2"]);
    // Act / Assert
    expect(() => paintRepositorySpace(element, lead, space, sidebarContext(), "section")).toThrow(/1 subsections drawn for 2 on the wire/);
  });

  it("refuses a drawn subsection led by another lead than the wire's", () => {
    // Arrange
    const element = drawnSpace(["s1"]);
    const { row: lead, space } = wired(["s2"]);
    // Act / Assert
    expect(() => paintRepositorySpace(element, lead, space, sidebarContext(), "section")).toThrow(/header is drawn for another lead/);
  });

  it("answers nothing repainted for the wire it was drawn from", () => {
    const { row: lead, space } = wired(["s1"]);
    expect(paintRepositorySpace(drawnSpace(["s1"]), lead, space, sidebarContext(), "section")).toBe(0);
  });
});

describe("folding a section is the daemon's view, shared by every page", () => {
  it.each(FOLDING_SECTIONS.flatMap((s) => [
    { ...s, collapsed: false, want: "collapse" },
    { ...s, collapsed: true, want: "expand" },
  ]))("asks for the other fold of a $kind section (collapsed=$collapsed asks $want)", async ({ roster: make, selector, kind, id, collapsed, want }) => {
    const { asked, sc } = viewDaemon();
    const drawn = drawWorkspaceRoster(make(collapsed), sc);
    await click(drawn.querySelector(`${selector} [data-section-fold]`) as Element);
    expect(asked.map(foldAsked)).toEqual([{ section: kind, id, fold: want }]);
  });

  it.each(FOLDING_SECTIONS.map((s) => ({ ...s, want: [s.kind] })))(
    "asks for the other fold of a $kind section from a click on its label, the whole header folding",
    async ({ roster: make, selector, want }) => {
      // Arrange
      const { asked, sc } = viewDaemon();
      const drawn = drawWorkspaceRoster(make(false), sc);
      const section = drawn.querySelector(selector) as HTMLElement;

      // Act
      await click(section.querySelector(`:scope > .repo-head > .${SECTION_LABEL_CLASS}`) as Element);

      // Assert
      expect([asked.map((a) => foldAsked(a).section), section.classList.contains("folded")]).toEqual([want, want.length > 0]);
    },
  );

  it.each(FOLDING_SECTIONS)("folds a $kind section on this page at once, before any push", async ({ roster: make, selector }) => {
    const { sc } = viewDaemon();
    const drawn = drawWorkspaceRoster(make(false), sc);
    const section = drawn.querySelector(selector) as HTMLElement;
    await click(section.querySelector("[data-section-fold]") as Element);
    expect(section.classList.contains("folded")).toBe(true);
  });

  it("keeps the asked fold over a push still carrying the old one", async () => {
    const { sc } = viewDaemon();
    const drawn = drawWorkspaceRoster(SELECTED_REPOSITORY(), sc);
    await click(drawn.querySelector(".repo-section [data-section-fold]") as Element);
    const redrawn = drawWorkspaceRoster(SELECTED_REPOSITORY(), sc);
    expect(redrawn.querySelector(".repo-section")?.classList.contains("folded")).toBe(true);
  });

  it("follows the wire again once a push has carried the asked fold", async () => {
    const { sc } = viewDaemon();
    const drawn = drawWorkspaceRoster(SELECTED_REPOSITORY(), sc);
    await click(drawn.querySelector(".repo-section [data-section-fold]") as Element);
    drawWorkspaceRoster(SELECTED_REPOSITORY(true), sc);
    const later = drawWorkspaceRoster(SELECTED_REPOSITORY(), sc);
    expect(later.querySelector(".repo-section")?.classList.contains("folded")).toBe(false);
  });

  it("draws a fold another page asked for, from the push alone", () => {
    const sc = sidebarContext();
    drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: mergedSection([MERGED_ROW], true) }), sc);
    const pushed = drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: mergedSection([MERGED_ROW], false) }), sc);
    expect(pane(pushed).querySelector(".merged-section")?.classList.contains("folded")).toBe(false);
  });

  it("draws the daemon's refusal of a fold beside the header", async () => {
    const { sc } = viewDaemon(VIEW_UNKNOWN_WORKSPACE);
    const drawn = drawWorkspaceRoster(SELECTED_REPOSITORY(), sc);
    await click(drawn.querySelector(".repo-section [data-section-fold]") as Element);
    expect(pane(drawn).textContent).toContain("the daemon does not know this workspace");
  });

  it("puts a refused fold back as the wire drew it", async () => {
    const { sc } = viewDaemon(VIEW_UNKNOWN_WORKSPACE);
    const drawn = drawWorkspaceRoster(SELECTED_REPOSITORY(), sc);
    const section = drawn.querySelector(".repo-section") as HTMLElement;
    await click(section.querySelector("[data-section-fold]") as Element);
    expect(section.classList.contains("folded")).toBe(false);
  });
});

describe("drawHeadedSection", () => {
  /** A headed section's wire: a header, rows and a fold. */
  function wire(init: { collapsed?: boolean; rows?: ReturnType<typeof row>[] } = {}) {
    const rows = init.rows ?? [];
    return create(RosterBacklogSectionSchema, {
      header: { label: { text: "Head" }, count: { workspaces: rows.length } },
      backlogRows: { rows: rows.map((one) => ({ row: one })) },
      fold: init.collapsed === true ? { case: "collapsed", value: {} } : { case: "expanded", value: {} },
      height: { case: "fitted", value: {} },
    });
  }
  const SHAPE = { foldKey: "k:1", className: "kind-section", target: { case: "recentlyMerged", value: {} }, foldBy: "header" } as const;
  /** Draw SECTION as a headed section of its own open rows. */
  const draw = (section: ReturnType<typeof wire>, sc: Parameters<typeof drawHeadedSection>[1], path: string, shape: Parameters<typeof drawHeadedSection>[3]) =>
    drawHeadedSection(section, sc, path, shape, { rows: section.backlogRows?.rows ?? [] }, `${path}.backlog_rows`);

  it("draws the box with its kind's class and fold key", () => {
    const section = draw(wire(), sidebarContext(), "p", SHAPE);
    expect([section.classList.contains("repo"), section.classList.contains("kind-section"), section.getAttribute("data-section")]).toEqual([
      true,
      true,
      "k:1",
    ]);
  });

  it.each([
    [false, false],
    [true, true],
  ])("folds the box collapsed=%s folded=%s, as the wire says", (collapsed, folded) => {
    const section = draw(wire({ collapsed }), sidebarContext(), "p", SHAPE);
    expect(section.classList.contains("folded")).toBe(folded);
  });

  it("draws the header's label and count", () => {
    const section = draw(wire({ rows: [row({ id: "ws-1" })], collapsed: true }), sidebarContext(), "p", SHAPE);
    expect([section.querySelector(".sb-label")?.textContent, section.querySelector("[data-section-count]")?.textContent]).toEqual(["Head", "(1)"]);
  });

  it("hands the header and the box to the decoration, after the count", () => {
    let handed: [HTMLElement, HTMLElement] | undefined;
    const section = draw(wire(), sidebarContext(), "p", {
      ...SHAPE,
      decorateHeader: (header, box) => {
        handed = [header, box];
        header.appendChild(document.createElement("i"));
      },
    });
    expect([handed?.[0] === section.querySelector(".repo-head"), handed?.[1] === section, section.querySelector(".repo-head")?.lastElementChild?.tagName]).toEqual([
      true,
      true,
      "I",
    ]);
  });

  it("asks the daemon for the other fold of its target", async () => {
    const { asked, sc } = viewDaemon();
    const section = draw(wire(), sc, "p", SHAPE);
    await click(section.querySelector("[data-section-fold]") as Element);
    expect(asked.map(foldAsked)).toEqual([{ section: "recentlyMerged", id: "", fold: "collapse" }]);
  });

  it("refuses a section with no header as a malformed view", () => {
    const bare = wire();
    bare.header = undefined;
    expect(() => draw(bare, sidebarContext(), "p", SHAPE)).toThrow(MalformedView);
  });

  it("draws every row it is handed, a receded one included", () => {
    const section = draw(wire({ rows: [row({ id: "ws-receded", finished: true })] }), sidebarContext(), "p", SHAPE);
    expect(section.querySelector("[data-roster-row='ws-receded']")).not.toBeNull();
  });

  it("runs each row's own click, whatever section it draws", async () => {
    const shown: string[] = [];
    const sc = sidebarContext(
      appContext({
        setWorkspaceBacklogged: (request) => {
          shown.push(request.workspace?.id ?? "");
          return create(SetWorkspaceBackloggedResponseSchema, { result: { case: "success", value: {} } });
        },
      }),
    );
    const section = draw(wire({ rows: [row({ id: "ws-1", click: { click: { case: "show", value: {} } } })] }), sc, "p", SHAPE);
    await click(section.querySelector("[data-select]") as Element);
    expect(shown).toEqual(["ws-1"]);
  });

  it("leaves the box out, marked, when its left-out test says so", () => {
    const section = draw(wire(), sidebarContext(), "p", {
      ...SHAPE,
      leftOut: { when: () => true, attribute: "data-test-empty" },
    });
    expect([section.hidden, section.getAttribute("data-test-empty"), section.querySelector(".repo-head")]).toEqual([
      true,
      "true",
      null,
    ]);
  });

  it("draws the box whole when its left-out test says no", () => {
    const section = draw(wire(), sidebarContext(), "p", {
      ...SHAPE,
      leftOut: { when: () => false, attribute: "data-test-empty" },
    });
    expect([section.hidden, section.querySelector(".repo-head") !== null]).toEqual([false, true]);
  });

  it("still refuses a malformed header in a left-out box", () => {
    const bare = wire();
    bare.header = create(RosterSectionHeaderSchema, { label: { text: "Head" } });
    expect(() =>
      draw(bare, sidebarContext(), "p", { ...SHAPE, leftOut: { when: () => true, attribute: "data-test-empty" } }),
    ).toThrow(MalformedView);
  });

  // EVERY FOLDING SECTION IS ONE SHAPE: each draws its box through
  // drawHeadedSection, so each carries the same header and fold control. A
  // hand-rolled section that drew its own header would carry neither here.
  it.each([
    ["backlog", ".backlog-section", roster({ shown: "backlog", backlog: backlogSection([BACKLOG_ROW]) }), true],
    ["merged", ".merged-section", roster({ shown: "recentlyMerged", merged: mergedSection([MERGED_ROW]) }), true],
  ] as const)("draws the %s section in the one headed shape", (_kind, selector, made, counted) => {
    const drawn = drawWorkspaceRoster(made, sidebarContext());
    const section = drawn.querySelector(selector) as HTMLElement;
    expect([
      section.querySelector(":scope > .repo-head [data-section-title]") !== null,
      section.querySelector(":scope > .repo-head [data-section-count]") !== null,
      section.querySelector(":scope > .rows") !== null,
    ]).toEqual([true, counted, true]);
  });
});

describe("recently merged", () => {
  /** A roster carrying one landed merge -- the band only draws with rows. */
  function landed(): ReturnType<typeof roster> {
    return roster({ shown: "recentlyMerged", merged: mergedSection([row({ id: "ws-9", status: { case: "merged", value: {} } })]),
    });
  }

  it("keeps a merged row, which is finished on the wire, in the band", () => {
    const drawn = drawWorkspaceRoster(
      roster({ shown: "recentlyMerged", merged: mergedSection([
          row({ id: "ws-9", finished: true, status: { case: "merged", value: {} } }),
        ]),
      }),
      sidebarContext(),
    );
    expect(
      pane(drawn).querySelector(".merged-section [data-roster-row='ws-9']"),
    ).not.toBeNull();
  });

  it("is drawn once, in the rail's one pane", () => {
    const drawn = drawWorkspaceRoster(landed(), sidebarContext());
    expect(drawn.querySelectorAll(".merged-section:not([hidden])").length).toBe(1);
  });

  it("draws its rows", () => {
    const drawn = drawWorkspaceRoster(landed(), sidebarContext());
    expect(
      pane(drawn).querySelector(".merged-section [data-roster-row='ws-9']"),
    ).not.toBeNull();
  });

  it("draws its header label", () => {
    const drawn = drawWorkspaceRoster(landed(), sidebarContext());
    expect(
      pane(drawn).querySelector(".merged-section > .repo-head .sb-label")?.textContent,
    ).toBe("Recently Merged");
  });

  it("leaves the band out of the rail while no merge has landed", () => {
    const drawn = drawWorkspaceRoster(roster(), sidebarContext());
    expect(pane(drawn).querySelector(".merged-section")).toBeNull();
  });
});

describe("backlogged workspaces", () => {
  it("draws the hidden row in the rail's one backlog", () => {
    const drawn = drawWorkspaceRoster(roster({ shown: "backlog", backlog: backlogSection([BACKLOG_ROW]) }), sidebarContext());
    expect(drawn.querySelectorAll(".backlog-section [data-roster-row='ws-8']").length).toBe(1);
  });

  it("draws the daemon's heading and count", () => {
    const drawn = drawWorkspaceRoster(roster({ shown: "backlog", backlog: backlogSection([BACKLOG_ROW], 1) }), sidebarContext());
    const section = pane(drawn).querySelector(".backlog-section") as HTMLElement;
    expect([section.querySelector(".sb-label")?.textContent, section.querySelector(".sb-count")?.textContent]).toEqual([
      "Backlog",
      "(1)",
    ]);
  });

  it("keeps the section out of the rail when nothing is hidden", () => {
    const drawn = drawWorkspaceRoster(roster(), sidebarContext());
    expect(pane(drawn).querySelector(".backlog-section")).toBeNull();
  });

  it("refuses a roster with no backlog as a malformed view", () => {
    const bare = { ...roster(), workspaces: create(WorkspaceRosterSchema, { repository: { spaces: [] } }) };
    expect(() => drawWorkspaceRoster(bare, sidebarContext())).toThrow(MalformedView);
  });

});

describe("the create controls", () => {
  it("offers a new project at the right of the Open section's header", () => {
    const drawn = drawWorkspaceRoster(roster({ repos: [repoSection({ id: "repo-1" })] }), sidebarContext());
    const head = pane(drawn).querySelector(".open-section > .repo-head") as HTMLElement;
    expect(head.lastElementChild?.hasAttribute("data-new-project")).toBe(true);
  });

  it("offers a new subsection per repository section", () => {
    const drawn = drawWorkspaceRoster(
      roster({ repos: [repoSection({ id: "repo-1" })] }),
      sidebarContext(),
    );
    expect(pane(drawn).querySelector(".repo-section > .repo-head [data-subsection-create='repo-1']")).not.toBeNull();
  });

  it("asks for the subsection's name in the rail's layer, which outlives a push", async () => {
    const sc = sidebarContext();
    const drawn = drawWorkspaceRoster(roster({ repos: [repoSection({ id: "repo-1" })] }), sc);
    await click(pane(drawn).querySelector(".repo-section > .repo-head .sb-add") as Element);
    expect(sc.arrange.layer.querySelector("[data-subsection-popup] [data-subsection-name]")).not.toBeNull();
  });

  it("does not fold the section when the create control is clicked", async () => {
    const drawn = drawWorkspaceRoster(
      roster({ repos: [repoSection({ id: "repo-1" })] }),
      sidebarContext(),
    );
    const section = pane(drawn).querySelector(".repo-section") as HTMLElement;
    await click(section.querySelector(".sb-add") as Element);
    expect(section.classList.contains("folded")).toBe(false);
  });
});

describe("a malformed roster", () => {
  it("refuses one with no repository view", () => {
    const malformed = { ...roster(), workspaces: create(WorkspaceRosterSchema, {}) };
    expect(() => drawWorkspaceRoster(malformed, sidebarContext())).toThrow(MalformedView);
  });

  it("refuses a current workspace with no identity", () => {
    const malformed = roster();
    malformed.workspaces.current = create(RosterCurrentWorkspaceSchema, {});
    expect(() => drawWorkspaceRoster(malformed, sidebarContext())).toThrow(MalformedView);
  });

  it("refuses a repository's space with no key", () => {
    const malformed = repoSection({ id: "repo-1" });
    if (malformed.space?.kind.case === "repository") malformed.space.kind.value.key = undefined;
    expect(() => drawWorkspaceRoster(roster({ repos: [malformed] }), sidebarContext())).toThrow(MalformedView);
  });

  it("refuses a root that leads no repository's space", () => {
    const malformed = repoSection({ id: "repo-1" });
    malformed.space = undefined;
    expect(() => drawWorkspaceRoster(roster({ repos: [malformed] }), sidebarContext())).toThrow(/leads no repository's space/);
  });

  it("refuses a space's header with no name", () => {
    const malformed = repoSection({ id: "repo-1" });
    if (malformed.space !== undefined) malformed.space.name = undefined;
    expect(() => drawWorkspaceRoster(roster({ repos: [malformed] }), sidebarContext())).toThrow(MalformedView);
  });

  it("refuses a space's fold with no arm", () => {
    const malformed = repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] });
    if (malformed.childrenFold !== undefined) malformed.childrenFold.fold = { case: undefined };
    expect(() => drawWorkspaceRoster(roster({ repos: [malformed] }), sidebarContext())).toThrow(MalformedView);
  });

  it("refuses two spaces of one repository", () => {
    expect(() =>
      drawWorkspaceRoster(roster({ repos: [repoSection({ id: "repo-1" }), repoSection({ id: "repo-1", lead: { id: "other" } })] }), sidebarContext()),
    ).toThrow(/repository repo-1 has two spaces/);
  });
});

describe("the bands' header color", () => {
  it.each([
    ["backlog", ".backlog-section", roster({ shown: "backlog", backlog: backlogSection([BACKLOG_ROW]) })],
    ["merged", ".merged-section", roster({ shown: "recentlyMerged", merged: mergedSection([MERGED_ROW]) })],
  ] as const)("draws the %s band's header in the merged band's purple", (_kind, selector, made) => {
    // Arrange
    const drawn = drawWorkspaceRoster(made, sidebarContext());
    const head = pane(drawn).querySelector(`${selector} > .repo-head`) as HTMLElement;

    // Act
    const color = inRail(drawn, () => cascadedValue(head, "color"));

    // Assert
    expect(color).toBe("var(--blocked)");
  });

  it("leaves a backlogged row's name out of the header's purple", () => {
    // Arrange
    const drawn = drawWorkspaceRoster(roster({ shown: "backlog", backlog: backlogSection([BACKLOG_ROW]) }), sidebarContext());
    const name = pane(drawn).querySelector(".backlog-section [data-roster-row='ws-8'] .name") as HTMLElement;

    // Act
    const color = inRail(drawn, () => cascadedValue(name, "color"));

    // Assert
    expect(color).not.toBe("var(--blocked)");
  });
});

describe("a section's folded count", () => {
  const countOf = (drawn: HTMLElement, selector: string): HTMLElement =>
    pane(drawn).querySelector(`${selector} .sb-count`) as HTMLElement;

  const foldHidesOf = (drawn: HTMLElement): HTMLElement | null => pane(drawn).querySelector(`.repo-section > .repo-head > .${FOLD_HIDES_CLASS}`);

  it("draws no count in a folded repository header whose fold hides a workspace, marking nothing", () => {
    const drawn = drawWorkspaceRoster(
      roster({ repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })], collapsed: true, foldHides: 7 })] }),
      sidebarContext(),
    );
    const section = pane(drawn).querySelector(".repo-section") as HTMLElement;
    expect([foldHidesOf(drawn), section.hasAttribute(FOLD_HIDES_ATTRIBUTE)]).toEqual([null, false]);
  });

  it.each([
    { name: "an unfolded repository header", collapsed: false },
    { name: "a folded repository header whose fold hides nothing", collapsed: true },
  ])("draws no count in $name", ({ collapsed }) => {
    const drawn = drawWorkspaceRoster(roster({ repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })], collapsed })] }), sidebarContext());
    const section = pane(drawn).querySelector(".repo-section") as HTMLElement;
    expect([foldHidesOf(drawn), section.querySelector(":scope > .repo-head > .sb-count"), section.hasAttribute(FOLD_HIDES_ATTRIBUTE)]).toEqual([
      null,
      null,
      false,
    ]);
  });

  it("refuses a fold indicator hiding no workspace", () => {
    const section = repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })], collapsed: true });
    section.foldHides = create(RosterFoldHidesSchema, { workspaces: 0 });
    expect(() => drawWorkspaceRoster(roster({ repos: [section] }), sidebarContext())).toThrow(MalformedView);
  });

  it("shows the count while the backlog is unfolded", () => {
    const drawn = drawWorkspaceRoster(roster({ shown: "backlog", backlog: backlogSection([BACKLOG_ROW], 1, false) }), sidebarContext());
    expect(inRail(drawn, () => cascadedValue(countOf(drawn, ".backlog-section"), "display"))).toBe("inline");
  });

  it("shows the count while the backlog is folded", () => {
    const drawn = drawWorkspaceRoster(roster({ shown: "backlog", backlog: backlogSection([BACKLOG_ROW], 1, true) }), sidebarContext());
    expect(inRail(drawn, () => cascadedValue(countOf(drawn, ".backlog-section"), "display"))).toBe("inline");
  });

  it("draws the backlog's count as every row it holds", () => {
    const rows = [row({ id: "ws-h1" }), row({ id: "ws-h2" }), row({ id: "ws-h3" })];
    const drawn = drawWorkspaceRoster(roster({ shown: "backlog", backlog: backlogSection(rows, 3, false) }), sidebarContext());
    expect([countOf(drawn, ".backlog-section").textContent, pane(drawn).querySelectorAll(".backlog-section .row").length]).toEqual(["(3)", 3]);
  });

  it("draws the Recently Merged section's count of every merge beside its label", () => {
    const drawn = drawWorkspaceRoster(
      roster({ shown: "recentlyMerged", merged: mergedBand([mergedGroup({ id: "repo-1", rows: [MERGED_ROW], count: 40 })]) }),
      sidebarContext(),
    );
    const head = pane(drawn).querySelector(".merged-section > .repo-head") as HTMLElement;
    expect([head.querySelector(".sb-label")?.textContent, head.querySelector("[data-section-count]")?.textContent]).toEqual([
      "Recently Merged",
      "(40)",
    ]);
  });

  it.each([
    { name: "Backlog'", selector: ".backlog-section .sb-count", r: () => roster({ shown: "backlog", backlog: backlogSection([BACKLOG_ROW], 1, false) }) },
    { name: "a folded Recently Merged section's", selector: ".merged-section .sb-count", r: () => roster({ shown: "recentlyMerged", merged: mergedSection([MERGED_ROW], true) }) },
    { name: "an unfolded Recently Merged section's", selector: ".merged-section .sb-count", r: () => roster({ shown: "recentlyMerged", merged: mergedSection([MERGED_ROW], false) }) },
  ])("draws $name count in grey", ({ selector, r }) => {
    const drawn = drawWorkspaceRoster(r(), sidebarContext());
    expect(inRail(drawn, () => cascadedValue(pane(drawn).querySelector(selector) as HTMLElement, "color"))).toBe("var(--muted)");
  });

});

describe("the Recently Merged section's header", () => {
  const mergedAt = (id: string, atMs: number) =>
    row({ id, finished: true, status: { case: "merged", value: {} }, when: { case: "merged", value: { atMs: BigInt(atMs) } } });
  const drawBand = (rows = [mergedAt("ws-1", NOW)], collapsed = false, sc = sidebarContext()): HTMLElement =>
    drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: mergedSection(rows, collapsed) }), sc);
  const head = (drawn: HTMLElement): HTMLElement => pane(drawn).querySelector(".merged-section > .repo-head") as HTMLElement;

  it("draws the daemon's label", () => {
    const drawn = drawBand();
    expect(head(drawn).querySelector(".sb-label")?.textContent).toBe("Recently Merged");
  });

  const todayCount = (drawn: HTMLElement): HTMLElement => head(drawn).querySelector(`.${MERGED_TODAY_COUNT_CLASS}`) as HTMLElement;
  const twoGroups = (collapsed = false) =>
    mergedBand(
      [
        mergedGroup({ id: "repo-1", rows: [mergedAt("ws-1", NOW - 60_000), mergedAt("ws-2", startOfToday() - 1)] }),
        mergedGroup({ id: "repo-2", rows: [mergedAt("ws-3", NOW - 5 * 60_000), mergedAt("ws-4", startOfToday())] }),
      ],
      collapsed,
    );

  it("draws the daemon's count of every merge, then the today count", () => {
    const drawn = drawBand();
    expect([...head(drawn).querySelectorAll(".sb-count")].map((c) => [c.className, c.hasAttribute("data-section-count")])).toEqual([
      ["sb-count", true],
      [`sb-count ${MERGED_TODAY_COUNT_CLASS}`, false],
    ]);
  });

  it("sums every group's merges of today, aged by the latest of them", () => {
    const drawn = drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: twoGroups() }), sidebarContext());
    expect(todayCount(drawn).textContent).toBe("(3 today, last 1m ago)");
  });

  it("counts the latest merge's age up as the shared ticker ticks", () => {
    // Arrange
    const ticker = fakeTicker();
    const drawn = drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: twoGroups() }), sidebarContext(appContext({}, ticker)));
    // Act
    ticker.tick(NOW + 30_000);
    // Assert
    expect(todayCount(drawn).textContent).toBe("(3 today, last 1m 30s ago)");
  });

  it("recounts today's merges once the shared ticker crosses midnight", () => {
    const ticker = fakeTicker();
    const drawn = drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: twoGroups() }), sidebarContext(appContext({}, ticker)));
    ticker.tick(startOfTomorrow());
    expect(todayCount(drawn).textContent).toBe(`(0 today, last ${formatAge(startOfTomorrow() - (NOW - 60_000))} ago)`);
  });

  it.each([
    { property: "display", want: "inline" },
    { property: "font-size", want: "0.85em" },
    { property: "color", want: "var(--muted)" },
    { property: "text-transform", want: "none" },
    { property: "letter-spacing", want: "normal" },
  ])("draws the today count's $property as a group's, folded or not", ({ property, want }) => {
    for (const collapsed of [false, true]) {
      const drawn = drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: twoGroups(collapsed) }), sidebarContext());
      expect(inRail(drawn, () => cascadedValue(todayCount(drawn), property))).toBe(want);
    }
  });

  it("refuses a header whose count is unset as a malformed view", () => {
    const band = mergedSection([mergedAt("ws-1", NOW)], false);
    band.header = create(RosterSectionHeaderSchema, { label: { text: "Recently Merged" } });
    expect(() => drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: band }), sidebarContext())).toThrow(MalformedView);
  });

  /** A band of one group holding COUNT merges, of which LOADED are on the page, folded when COLLAPSED. */
  const partlyBand = (count: number, loaded: number, collapsed: boolean): HTMLElement => {
    const merges = Array.from({ length: count }, (_, i) => mergedAt(`ws-${i}`, NOW - i * 60_000));
    const group = mergedGroup({ id: "repo-1", rows: merges });
    const pages: MergedPages = {
      ...allMergesLoaded(),
      loaded: () => {
        const rows = mergedRowsOf(group).slice(0, loaded);
        return { pages: pagesOfTen(rows), more: loaded < count, rows: rows.length };
      },
    };
    const drawn = drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: mergedBand([group], collapsed) }), sidebarContext(undefined, undefined, undefined, undefined, undefined, pages));
    document.body.replaceChildren(drawn);
    return drawn;
  };
  const sectionCount = (drawn: HTMLElement): HTMLElement => head(drawn).querySelector("[data-section-count]") as HTMLElement;

  // ONE HEADING (stage 10's comparison with the mocks): "Recently Merged
  // (K today, last D ago)", never the count of every merge beside it.
  it.each([
    { name: "draws no count of every merge while a group's merges are not all loaded", count: 12, loaded: 10 },
    { name: "draws no count of every merge once every merge is loaded", count: 12, loaded: 12 },
  ])("$name", ({ count, loaded }) => {
    const drawn = partlyBand(count, loaded, false);
    expect(inRail(drawn, () => cascadedValue(sectionCount(drawn), "display"))).toBe("none");
  });

  it("counts today's merges from the summary, loaded or not", () => {
    const drawn = partlyBand(12, 0, true);
    expect(todayCount(drawn).textContent).toBe("(12 today, last 0s ago)");
  });

  it.each([
    { name: "unfolded", collapsed: false },
    { name: "folded", collapsed: true },
  ])("draws its label in the purple of a merge in progress, $name", ({ collapsed }) => {
    const drawn = drawBand([mergedAt("ws-1", NOW)], collapsed);
    expect(inRail(drawn, () => cascadedValue(head(drawn), "color"))).toBe("var(--blocked)");
  });

  it("refuses a loaded merged row whose when-column is unset", () => {
    const bad = mergedAt("ws-1", NOW);
    bad.when = undefined;
    expect(() => drawBand([bad])).toThrow(MalformedView);
  });

  it("refuses a loaded merged row whose when-column is on another arm than merged", () => {
    const bad = row({ id: "ws-1", finished: true, when: { case: "turnRunning", value: { startedAtMs: BigInt(NOW) } } });
    expect(() => drawBand([bad])).toThrow(MalformedView);
  });
});

describe("mergedTodayCommitsText", () => {
  it.each([
    { name: "no merge as zero commits", today: [], want: "0 commits merged today" },
    { name: "one commit in the singular", today: [{ atMs: NOW, commits: 1 }], want: "1 commit merged today" },
    { name: "every merge's commits summed", today: [{ atMs: NOW, commits: 3 }, { atMs: NOW, commits: 4 }], want: "7 commits merged today" },
    { name: "a zero count as a real count", today: [{ atMs: NOW, commits: 0 }], want: "0 commits merged today" },
    {
      name: "one uncounted merge apart from the sum",
      today: [{ atMs: NOW, commits: 2 }, { atMs: NOW, commits: undefined }],
      want: "2 commits merged today (1 merge not counted)",
    },
    {
      name: "several uncounted merges in the plural",
      today: [{ atMs: NOW, commits: undefined }, { atMs: NOW, commits: undefined }],
      want: "0 commits merged today (2 merges not counted)",
    },
  ])("words $name", ({ today, want }) => {
    expect(mergedTodayCommitsText(today)).toBe(want);
  });
});

describe("todaysMerges", () => {
  it.each([
    { name: "keeps a merge that landed at the start of today", atMs: () => startOfToday(), kept: 1 },
    { name: "drops a merge that landed yesterday", atMs: () => startOfToday() - 1, kept: 0 },
  ])("$name", ({ atMs, kept }) => {
    expect(todaysMerges([{ atMs: atMs(), commits: 1 }], NOW)).toHaveLength(kept);
  });
});

describe("mergedGroupFacts", () => {
  it("reads the summary's count, latest instant and last day's merges, in the summary's order", () => {
    const group = mergedGroup({ id: "repo-1", count: 30, latestMs: NOW, recent: [{ atMs: NOW, commits: 3 }, { atMs: NOW - 60_000 }] });
    expect(mergedGroupFacts(group, "p")).toEqual({
      count: 30,
      latestMs: NOW,
      recent: [
        { atMs: NOW, commits: 3 },
        { atMs: NOW - 60_000, commits: undefined },
      ],
    });
  });

  it("reads the latest merge from the summary though no merge landed in the last day", () => {
    const group = mergedGroup({ id: "repo-1", count: 2, latestMs: NOW - 3 * 86_400_000, recent: [] });
    expect([mergedGroupFacts(group, "p").latestMs, mergedGroupFacts(group, "p").recent]).toEqual([NOW - 3 * 86_400_000, []]);
  });

  it.each([
    { name: "refuses a group with no summary as a malformed view", field: "summary" as const },
    { name: "refuses a summary with no count as a malformed view", field: "count" as const },
    { name: "refuses a summary with no latest merge as a malformed view", field: "latest" as const },
  ])("$name", ({ field }) => {
    const group = mergedGroup({ id: "repo-1", rows: [MERGED_ROW] });
    if (field === "summary") group.summary = undefined;
    else group.summary![field] = undefined;
    expect(() => mergedGroupFacts(group, "p")).toThrow(MalformedView);
  });
});

describe("mergedSectionFacts", () => {
  it("joins every group's last day of merges and takes the latest of their latest", () => {
    const facts = mergedSectionFacts([
      { count: 1, latestMs: 10, recent: [{ atMs: 10, commits: 1 }] },
      { count: 1, latestMs: 30, recent: [{ atMs: 30, commits: undefined }] },
    ]);
    expect(facts).toEqual({ latestMs: 30, recent: [{ atMs: 10, commits: 1 }, { atMs: 30, commits: undefined }] });
  });

  it("has no latest merge when there is no group", () => {
    expect(mergedSectionFacts([])).toEqual({ latestMs: null, recent: [] });
  });
});

describe("mergedTodayCountText", () => {
  it.each([
    { name: "no age while there is no merge", ages: [] as number[], want: "(0 today)" },
    { name: "the latest merge's age though none landed today", ages: [NOW - startOfToday() + 60_000], want: `(0 today, last ${formatAge(NOW - startOfToday() + 60_000)} ago)` },
    { name: "the summary's latest merge's age though none landed in the last day", ages: [] as number[], latestAge: 2 * 86_400_000, want: "(0 today, last 2d ago)" },
    { name: "the latest merge's age in seconds", ages: [45_000], want: "(1 today, last 45s ago)" },
    { name: "minutes and seconds", ages: [5 * 60_000 + 30_000, 2 * 3_600_000], want: "(2 today, last 5m 30s ago)" },
    { name: "hours and minutes, the seconds dropped", ages: [3_600_000 + 5 * 60_000 + 59_000], want: "(1 today, last 1h 5m ago)" },
    { name: "a whole hour as one unit", ages: [2 * 3_600_000], want: "(1 today, last 2h ago)" },
    { name: "a stamp a moment ahead of the clock as 0s", ages: [-400], want: "(1 today, last 0s ago)" },
  ])("words $name", ({ ages, latestAge, want }: { ages: number[]; latestAge?: number; want: string }) => {
    // Arrange
    const recent = ages.map((age) => ({ atMs: NOW - age, commits: 1 }));
    const latestMs = latestAge !== undefined ? NOW - latestAge : recent.length === 0 ? null : Math.max(...recent.map((m) => m.atMs));
    // Act / Assert
    expect(mergedTodayCountText({ recent, latestMs }, NOW)).toBe(want);
  });
});

describe("the Recently Merged heading's commit hover", () => {
  const merged = (id: string, atMs: number, commits?: number) =>
    row({
      id,
      finished: true,
      status: { case: "merged", value: {} },
      when: { case: "merged", value: { atMs: BigInt(atMs) } },
      detail: commits === undefined ? {} : { commits: { count: commits } },
    });
  const header = (drawn: HTMLElement): HTMLElement =>
    pane(drawn).querySelector(".merged-section > .repo-head") as HTMLElement;
  const groupHeader = (drawn: HTMLElement): HTMLElement =>
    pane(drawn).querySelector(".merged-group-head") as HTMLElement;
  const drawBand = (rows: ReturnType<typeof row>[], sc = sidebarContext()): HTMLElement =>
    drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: mergedSection(rows, false) }), sc);

  it("draws a group's header as its repository's name alone", () => {
    const drawn = drawBand([merged("ws-1", NOW, 3)]);
    expect([...groupHeader(drawn).children].map((el) => el.className)).toEqual([SECTION_LABEL_CLASS]);
  });

  it("sums the commits of only the merges that landed today", () => {
    // Act
    const drawn = drawBand([merged("ws-1", NOW, 3), merged("ws-2", startOfToday(), 5), merged("ws-3", startOfToday() - 1, 100)]);
    // Assert
    expect(header(drawn).title).toBe("8 commits merged today");
  });

  it("names a merge the daemon sent no count for", () => {
    const drawn = drawBand([merged("ws-1", NOW, 3), merged("ws-2", NOW)]);
    expect(header(drawn).title).toBe("3 commits merged today (1 merge not counted)");
  });

  it("sums every group's commits on the heading", () => {
    // Arrange
    const band = mergedBand(
      [mergedGroup({ id: "repo-1", rows: [merged("ws-1", NOW, 2)] }), mergedGroup({ id: "repo-2", rows: [merged("ws-2", NOW, 40)] })],
      false,
    );
    // Act
    const drawn = drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: band }), sidebarContext());
    // Assert
    expect([header(drawn).title, ...[...pane(drawn).querySelectorAll<HTMLElement>(".merged-group-head")].map((h) => h.title)]).toEqual([
      "42 commits merged today",
      "",
      "",
    ]);
  });

  it("drops a merge once the shared ticker crosses midnight", () => {
    // Arrange
    const ticker = fakeTicker();
    const drawn = drawBand([merged("ws-1", NOW, 3)], sidebarContext(appContext({}, ticker)));
    // Act
    ticker.tick(startOfTomorrow());
    // Assert
    expect(header(drawn).title).toBe("0 commits merged today");
  });
});


describe("drawSectionLabel", () => {
  it("draws the label's text in the section label span", () => {
    const label = drawSectionLabel(create(RosterLabelSchema, { text: "alpha" }), "p");
    expect([label.tagName, label.className, label.textContent]).toEqual(["SPAN", SECTION_LABEL_CLASS, "alpha"]);
  });

  it.each([
    ["open", ".repo-section > .repo-head"],
    ["recentlyMerged", ".merged-group-head"],
  ] as const)("is the one label a %s section's repository header draws", (shown, selector) => {
    // Arrange — a repository section, or a merged group, under the section shown.
    const drawn = drawWorkspaceRoster(
      roster({
        shown,
        repos: [repoSection({ id: "repo-1", label: "alpha" })],
        merged: mergedBand([mergedGroup({ id: "repo-1", label: "alpha", rows: [row({ id: "ws-m", finished: true })] })], false),
      }),
      sidebarContext(),
    );
    // Assert — the header holds exactly one label span, and nothing else draws its text.
    expect([...pane(drawn).querySelectorAll(selector)].map((h) => h.querySelectorAll(`:scope > .${SECTION_LABEL_CLASS}`).length)).toEqual([1]);
  });

});

describe("recently merged repository groups", () => {
  const merge = (id: string) => row({ id, finished: true, status: { case: "merged", value: {} } });
  const groupsIn = (drawn: HTMLElement): HTMLElement[] => [
    ...pane(drawn).querySelectorAll<HTMLElement>(".merged-section > .rows > .merged-group"),
  ];
  const twoGroups = () =>
    mergedBand(
      [
        mergedGroup({ id: "alpha", label: "alpha", rows: [merge("ws-a")] }),
        mergedGroup({ id: "beta", label: "beta", rows: [merge("ws-b")] }),
      ],
      false,
    );

  it("draws one group per wire group, in wire order, under its repository's label", () => {
    const drawn = drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: twoGroups() }), sidebarContext());
    expect(groupsIn(drawn).map((g) => [g.getAttribute("data-repository"), g.querySelector(".merged-group-head > .sb-label")?.textContent])).toEqual([
      ["alpha", "alpha"],
      ["beta", "beta"],
    ]);
  });

  it("names the section each group is drawn in", () => {
    const drawn = drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: twoGroups() }), sidebarContext());
    expect(groupsIn(drawn).map((g) => g.getAttribute(DEPLOYS_SECTION_ATTRIBUTE))).toEqual(["recently-merged", "recently-merged"]);
  });

  it("draws a group's rows inside the group, and nothing else", () => {
    const drawn = drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: twoGroups() }), sidebarContext());
    expect(groupsIn(drawn).map((g) => [...g.querySelectorAll(":scope > .rows > *")].map((el) => el.classList.contains("ws")))).toEqual([[true], [true]]);
  });

  it("draws no fold toggle on a group's header", () => {
    const drawn = drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: twoGroups() }), sidebarContext());
    expect(groupsIn(drawn).map((g) => g.querySelector("[data-section-fold]"))).toEqual([null, null]);
  });

  it("states each row's merged instant for the fit", () => {
    const drawn = drawWorkspaceRoster(
      roster({ shown: "recentlyMerged", merged: mergedBand([mergedGroup({ id: "alpha", rows: [row({ id: "ws-a", finished: true, when: { case: "merged", value: { atMs: 42n } } })] })], false) }),
      sidebarContext(),
    );
    expect(groupsIn(drawn)[0].querySelector(":scope > .rows > .ws")?.getAttribute("data-merged-at")).toBe("42");
  });

  it("opens every group until its header is clicked", () => {
    const drawn = drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: twoGroups() }), sidebarContext());
    expect(groupsIn(drawn).map((g) => g.classList.contains("folded"))).toEqual([false, false]);
  });

  it("folds a group on a click of its header, leaving the other open", () => {
    const drawn = drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: twoGroups() }), sidebarContext());
    document.body.replaceChildren(drawn);
    groupsIn(drawn)[0].querySelector<HTMLElement>(".merged-group-head")!.click();
    expect(groupsIn(drawn).map((g) => g.classList.contains("folded"))).toEqual([true, false]);
  });

  it("draws a folded group's rows as nothing", () => {
    const drawn = drawWorkspaceRoster(roster({ shown: "recentlyMerged", merged: twoGroups() }), sidebarContext());
    document.body.replaceChildren(drawn);
    groupsIn(drawn)[0].querySelector<HTMLElement>(".merged-group-head")!.click();
    expect(inRail(drawn, () => cascadedValue(groupsIn(drawn)[0].querySelector(":scope > .rows")!, "display"))).toBe("none");
  });

  /** A band of one group of N merges, every one loaded, its pages answered MORE. */
  const loadedBand = (n: number, more = false): HTMLElement => {
    const merges = Array.from({ length: n }, (_, i) => merge(`ws-${i}`));
    const group = mergedGroup({ id: "alpha", rows: merges });
    const pages: MergedPages = { ...allMergesLoaded(), loaded: () => ({ pages: pagesOfTen(mergedRowsOf(group)), more, rows: n }) };
    return drawWorkspaceRoster(
      roster({ shown: "recentlyMerged", merged: mergedBand([group], false) }),
      sidebarContext(undefined, undefined, undefined, undefined, undefined, pages),
    );
  };

  it.each([
    { name: "draws a group's first page in its body and each later page in its own box", rows: MERGED_PAGE_SIZE + 1, want: [MERGED_PAGE_SIZE, [1]] },
    { name: "draws a group of one page with no page box", rows: MERGED_PAGE_SIZE, want: [MERGED_PAGE_SIZE, []] },
  ])("$name", ({ rows, want }) => {
    const body = groupsIn(loadedBand(rows))[0].querySelector(":scope > .rows")!;
    const pages = [...body.querySelectorAll<HTMLElement>(`:scope > .${MERGED_PAGE_CLASS}`)];
    expect([body.querySelectorAll(":scope > .ws").length, pages.map((page) => page.children.length)]).toEqual(want);
  });

  it.each([
    { name: "draws the spinner at a group's end while more pages exist", more: true, want: true },
    { name: "draws no spinner at a group's end once its last page is loaded", more: false, want: false },
  ])("$name", ({ more, want }) => {
    const spinner = groupsIn(loadedBand(MERGED_PAGE_SIZE, more))[0].querySelector(`:scope > .rows > .${MERGED_MORE_CLASS}:last-child`);
    expect(spinner !== null).toBe(want);
  });

  it("draws no row for a group nothing is loaded for, under its header", () => {
    const drawn = drawWorkspaceRoster(
      roster({ shown: "recentlyMerged", merged: twoGroups() }),
      sidebarContext(undefined, undefined, undefined, undefined, undefined, noMergesLoaded()),
    );
    expect(groupsIn(drawn).map((g) => [g.querySelector(".merged-group-head") !== null, g.querySelectorAll(".ws").length])).toEqual([
      [true, 0],
      [true, 0],
    ]);
  });

  it("draws every loaded merged row whole, its when-column and menu included", () => {
    const drawn = loadedBand(MERGED_PAGE_SIZE * 3);
    const rows = [...drawn.querySelectorAll(".merged-section .ws")];
    expect([rows.length, rows.every((ws) => ws.querySelector(":scope > .row > .when") !== null && ws.querySelector(":scope > .sb-menu") !== null)]).toEqual([
      MERGED_PAGE_SIZE * 3,
      true,
    ]);
  });
});

describe("recently merged rows", () => {
  const drawnMerged = (): HTMLElement =>
    drawWorkspaceRoster(
      roster({ shown: "recentlyMerged", merged: mergedSection([row({ id: "ws-9", status: { case: "merged", value: {} } })]) }),
      sidebarContext(),
    );
  const mergedRow = (drawn: HTMLElement): HTMLElement =>
    pane(drawn).querySelector(".merged-section [data-roster-row='ws-9']") as HTMLElement;

  it("draws the status mark its row carries, as an open row does", () => {
    expect(mergedRow(drawnMerged()).querySelector(".st")).not.toBeNull();
  });

  it("draws the name in the standard ink, not the viewed grey", () => {
    expect(mergedRow(drawnMerged()).querySelector(".name")?.classList.contains("viewed")).toBe(false);
  });

  it.each(BAND_FOOT_FADES)("$name", ({ cls, region, attrs, want }) => {
    // Arrange
    const section = document.createElement("div");
    section.className = `repo ${cls}`;
    for (const attr of attrs) section.setAttribute(attr, "");
    const viewport = document.createElement("div");
    viewport.className = region;
    section.appendChild(viewport);
    // Act
    const mask = inRail(section, () => cascadedValue(viewport, "mask-image"));
    // Assert
    expect(mask.includes("var(--band-foot-fade)")).toBe(want);
  });

  it.each(BAND_FOOT_FADES)("pads the faded strip out of the selection's view where it $name", ({ cls, region, attrs, want }) => {
    // Arrange
    const section = document.createElement("div");
    section.className = `repo ${cls}`;
    for (const attr of attrs) section.setAttribute(attr, "");
    const viewport = document.createElement("div");
    viewport.className = region;
    section.appendChild(viewport);
    // Act
    const padding = inRail(section, () => cascadedValue(viewport, "scroll-padding-bottom"));
    // Assert
    expect(padding === "var(--band-foot-fade)").toBe(want);
  });

  it("keeps the merged arm on the row, the hook contract's", () => {
    expect(mergedRow(drawnMerged()).getAttribute("data-arm")).toBe("merged");
  });

  it("still draws a status dot on a row in the normal list", () => {
    const drawn = drawWorkspaceRoster(
      roster({ repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })] }),
      sidebarContext(),
    );
    expect(pane(drawn).querySelector(".repo-section [data-roster-row='ws-1'] .st")).not.toBeNull();
  });
});

describe("the repository label's divergence hover", () => {
  function labelTitle(divergence: Parameters<typeof repoSection>[0]["divergence"]): string {
    const drawn = drawWorkspaceRoster(roster({ repos: [repoSection({ id: "repo-1", divergence })] }), sidebarContext());
    const label = pane(drawn).querySelector<HTMLElement>(".repo-section .sb-label");
    if (label === null) throw new Error("no repository label drawn");
    return label.title;
  }

  it("says the daemon has not measured yet while the measure is pending", () => {
    expect(labelTitle({ state: { case: "pending", value: {} } })).toBe("ahead/behind not measured yet");
  });

  it("draws the counts against the upstream once counted", () => {
    expect(
      labelTitle({
        state: { case: "counted", value: { branch: "master", upstream: "origin/master", ahead: 2, behind: 7 } },
      }),
    ).toBe("master: 2 ahead, 7 behind origin/master");
  });

  it("says the branch tracks nothing when it has no upstream", () => {
    expect(labelTitle({ state: { case: "noUpstream", value: { branch: "main" } } })).toBe("main tracks no upstream");
  });

  it("draws the failure's reason when the measure failed", () => {
    expect(labelTitle({ state: { case: "failed", value: { reason: "fetching origin failed: offline" } } })).toBe(
      "ahead/behind unknown: fetching origin failed: offline",
    );
  });

  it("refuses a repository's space with no divergence as a malformed view", () => {
    const section = repoSection({ id: "repo-1" });
    if (section.space?.kind.case === "repository") section.space.kind.value.divergence = undefined;
    expect(() => drawWorkspaceRoster(roster({ repos: [section] }), sidebarContext())).toThrow(/kind\.repository\.divergence/);
  });
});

describe("drawFoldHeader", () => {
  const draw = (): { header: HTMLElement; section: HTMLElement; calls: HTMLElement[] } => {
    const section = document.createElement("div");
    const label = document.createElement("span");
    label.textContent = "alpha";
    const calls: HTMLElement[] = [];
    const header = drawFoldHeader(label, section, (_section, control) => calls.push(control));
    return { header, section, calls };
  };

  it("draws the label alone in a repo-head, with no fold triangle", () => {
    // Arrange, Act
    const { header } = draw();
    // Assert
    expect([header.className, ...[...header.children].map((c) => c.className || c.textContent)]).toEqual(["repo-head", "alpha"]);
  });

  it.each([
    { name: "the header", target: (header: HTMLElement) => header },
    { name: "the label", target: (header: HTMLElement) => header.firstElementChild as HTMLElement },
  ])("asks for the other fold once from a click on $name, the header the control", ({ target }) => {
    // Arrange
    const { header, calls } = draw();
    // Act
    target(header).click();
    // Assert
    expect(calls).toEqual([header]);
  });

});

describe("the open workspaces section", () => {
  const openIn = (drawn: HTMLElement): HTMLElement =>
    pane(drawn).querySelector<HTMLElement>(`:scope > .${OPEN_SECTION_CLASS}`)!;
  const openCount = (drawn: HTMLElement): HTMLElement =>
    openIn(drawn).querySelector<HTMLElement>(`:scope > .repo-head .${OPEN_COUNT_CLASS}`)!;
  const MANY = (): ReturnType<typeof roster> =>
    roster({
      repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" }), row({ id: "ws-2" })] })],
      openCount: 3,
    });

  it("is the pane's first box, holding the repository sections", () => {
    // Arrange, Act
    const drawn = drawWorkspaceRoster(MANY(), sidebarContext());
    // Assert
    const section = openIn(drawn);
    expect([pane(drawn).firstElementChild === section, section.lastElementChild?.className]).toEqual([true, "sb-sections"]);
  });

  it("draws the daemon's label in its header", () => {
    const drawn = drawWorkspaceRoster(MANY(), sidebarContext());
    expect(openIn(drawn).querySelector(`:scope > .repo-head .${SECTION_LABEL_CLASS}`)?.textContent).toBe("Open");
  });

  it("draws the daemon's count beside the label", () => {
    const drawn = drawWorkspaceRoster(MANY(), sidebarContext());
    expect(openCount(drawn).textContent).toBe("(3/3)");
  });

  it("draws the daemon's unfolded rows over every row", () => {
    const drawn = drawWorkspaceRoster(roster({ repos: [repoSection({ id: "repo-1" })], openCount: 3, openUnfolded: 1 }), sidebarContext());
    expect(openCount(drawn).textContent).toBe("(1/3)");
  });

  it("draws its count in the section counts' grey and size", () => {
    const drawn = drawWorkspaceRoster(roster(), sidebarContext());
    expect(inRail(drawn, () => [cascadedValue(openCount(drawn), "color"), cascadedValue(openCount(drawn), "font-size")])).toEqual([
      "var(--muted)",
      "0.85em",
    ]);
  });

  it("draws its header in the Hidden and Recently Merged headers' purple", () => {
    const drawn = drawWorkspaceRoster(roster(), sidebarContext());
    const header = openIn(drawn).querySelector<HTMLElement>(":scope > .repo-head")!;
    expect(inRail(drawn, () => cascadedValue(header, "color"))).toBe("var(--blocked)");
  });

  it("refuses a roster without it as a malformed view", () => {
    const bare = roster();
    bare.workspaces.open = undefined;
    expect(() => drawWorkspaceRoster(bare, sidebarContext())).toThrow(MalformedView);
  });

  it("refuses a repository view without its open count", () => {
    const bare = roster();
    bare.workspaces.repository!.openCount = undefined;
    expect(() => drawWorkspaceRoster(bare, sidebarContext())).toThrow(MalformedView);
  });

});

describe("the Open header and the Recently Merged section's layout", () => {
  const openHead = (drawn: HTMLElement): HTMLElement =>
    pane(drawn).querySelector<HTMLElement>(`:scope > .${OPEN_SECTION_CLASS} > .repo-head`)!;
  const mergedRegion = (drawn: HTMLElement): HTMLElement => pane(drawn).querySelector<HTMLElement>(".merged-section > .rows")!;
  const merged = (id: string) =>
    row({ id, finished: true, status: { case: "merged", value: {} }, when: { case: "merged", value: { atMs: BigInt(NOW) } } });
  const withMerged = (groups: ReturnType<typeof mergedGroup>[] = []) => roster({ shown: "recentlyMerged", merged: mergedBand(groups, false) });

  it("draws only the new-project plus beside the heading on the OPEN header line, no merge-queue control", () => {
    const drawn = drawWorkspaceRoster(roster(), sidebarContext());
    const title = openHead(drawn).querySelector("[data-section-title]") as HTMLElement;
    expect([
      [...openHead(drawn).children].map((el) => el.className),
      [...title.children].map((el) => el.className),
    ]).toEqual([
      ["sb-title-anchor sb-section-heading", ADD_CONTROL_CLASS],
      [SECTION_LABEL_CLASS, OPEN_COUNT_CLASS, "sb-title-caret"],
    ]);
  });

  it("sets the inside rules' gap 40% under the gap of the rules between the sections", () => {
    const drawn = drawWorkspaceRoster(withMerged(), sidebarContext());
    expect(inRail(drawn, (rail) => cascadedValue(rail, "--inside-rule-gap").replace(/\s+/g, ""))).toBe("calc(var(--rule-gap)*0.6)");
  });

  // A GROUP IS HEADED BY THE ORDINARY REPOSITORY HEADER (A17).
  it.each([
    { property: "font-size", folded: false, want: "calc(0.7rem * var(--sidebar-text-scale))" },
    { property: "color", folded: false, want: "var(--repo-head-expanded)" },
    { property: "color", folded: true, want: "var(--repo-head-collapsed)" },
    { property: "text-transform", folded: false, want: "uppercase" },
  ])("draws a group's header $property as a repository header's, folded $folded", ({ property, folded, want }) => {
    const drawn = drawWorkspaceRoster(withMerged([mergedGroup({ id: "repo-1", rows: [merged("m1")] })]), sidebarContext());
    const group = mergedRegion(drawn).querySelector<HTMLElement>(`.${MERGED_GROUP_CLASS}`)!;
    group.classList.toggle("folded", folded);
    expect(inRail(drawn, () => cascadedValue(group.querySelector(".merged-group-head")!, property))).toBe(want);
  });


  it.each([
    { name: "draws only the Recently Merged section for a merge alone", r: () => roster({ shown: "recentlyMerged", merged: mergedSection([merged("m1")], false) }), want: true },
    { name: "draws an empty Recently Merged section for none", r: () => roster({ shown: "recentlyMerged", merged: mergedSection([], false) }), want: true },
  ])("$name", ({ r, want }) => {
    const drawn = drawWorkspaceRoster(r(), sidebarContext());
    expect(pane(drawn).querySelector(".merged-section") !== null).toBe(want);
  });
});

describe("the roster drawer: a push redraws only what it changed", () => {
  /** A repository section whose one row counts a running turn, so it ticks. */
  const ticking = (id: string, label = id): ReturnType<typeof repoSection> =>
    repoSection({ id, label, rows: [row({ id: `ws-${id}`, when: { case: "turnRunning", value: { startedAtMs: BigInt(NOW) } } })] });

  /** The element of repository ID's section. */
  const repoElement = (drawn: HTMLElement, id: string): Element | null =>
    drawn.querySelector(`[data-roster-row='ws-${id}']`)?.closest(".sb-sections > *") ?? null;

  it("keeps a repository section the push leaves unchanged", () => {
    // Arrange
    const sc = sidebarContext();
    const drawer = createRosterDrawer(sc);
    const first = drawer.draw(roster({ repos: [ticking("a"), ticking("b")] }));
    const before = repoElement(first, "a");

    // Act
    const second = drawer.draw(roster({ repos: [ticking("a"), ticking("b", "b renamed")] }));

    // Assert
    expect(repoElement(second, "a")).toBe(before);
  });

  it("redraws only the two rows a switch moves the highlight between, keeping their section", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const at = (ids: string, current: string) =>
      roster({ repos: [repoSection({ id: "a", rows: ids.split("").map((id) => row({ id, current: id === current })) })] });
    const first = drawer.draw(at("xyz", "x"));
    const section = first.querySelector(".repo-section");
    const [x, y, z] = ["x", "y", "z"].map((id) => first.querySelector(`[data-roster-row='${id}']`));

    // Act
    const second = drawer.draw(at("xyz", "y"));

    // Assert
    const now = (id: string) => second.querySelector(`[data-roster-row='${id}']`);
    expect([second.querySelector(".repo-section") === section, now("x") === x, now("y") === y, now("z") === z]).toEqual([
      true,
      false,
      false,
      true,
    ]);
    expect(second.querySelector("[data-current]")?.getAttribute("data-roster-row")).toBe("y");
  });

  it("keeps both repositories' sections when a switch crosses between them", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const at = (current: string) =>
      roster({
        repos: [
          repoSection({ id: "a", rows: [row({ id: "x", current: current === "x" })] }),
          repoSection({ id: "b", rows: [row({ id: "y", current: current === "y" })] }),
        ],
      });
    const first = drawer.draw(at("x"));
    const sections = [...first.querySelectorAll(".repo-section")];

    // Act
    const second = drawer.draw(at("y"));

    // Assert
    expect([...second.querySelectorAll(".repo-section")]).toEqual(sections);
    expect(second.querySelector("[data-current]")?.getAttribute("data-roster-row")).toBe("y");
  });

  it("keeps both spaces and moves the header's highlight when a switch selects another repository's lead", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const at = (current: string) =>
      roster({
        repos: [
          repoSection({ id: "a", lead: { current: current === "a" }, rows: [row({ id: "x" })] }),
          repoSection({ id: "b", lead: { current: current === "b" }, rows: [row({ id: "y" })] }),
        ],
      });
    const first = drawer.draw(at("a"));
    const sections = [...first.querySelectorAll(".repo-section")];

    // Act
    const second = drawer.draw(at("b"));

    // Assert
    const now = [...second.querySelectorAll(".repo-section")];
    expect([now[0] === sections[0], now[1] === sections[1], now.map((el) => el.querySelector(":scope > .repo-head")?.classList.contains("current"))]).toEqual([
      true,
      true,
      [false, true],
    ]);
  });

  it("moves the highlight between subsections' headers on a switch, keeping the space", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const at = (current: string) =>
      roster({
        repos: [
          repoSection({
            id: "a",
            subsections: [
              { id: "s1", current: current === "s1", rows: [row({ id: "x" })] },
              { id: "s2", current: current === "s2", rows: [row({ id: "y" })] },
            ],
          }),
        ],
      });
    const section = drawer.draw(at("s1")).querySelector(".repo-section");

    // Act
    const second = drawer.draw(at("s2"));

    // Assert
    const marks = [...second.querySelectorAll(".sb-subsection-head")].map((el) => el.hasAttribute("data-current"));
    expect([second.querySelector(".repo-section") === section, marks]).toEqual([true, [false, true]]);
  });

  it("keeps the space, marking no header, when only a fold indicator changes", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const at = (hides: number | undefined) =>
      roster({ repos: [repoSection({ id: "a", subsections: [{ id: "s1", collapsed: true, foldHides: hides, rows: [row({ id: "x" })] }] })] });
    const section = drawer.draw(at(undefined)).querySelector(".repo-section");

    // Act
    const second = drawer.draw(at(1));

    // Assert
    expect([second.querySelector(".repo-section") === section, second.querySelector(".sb-subsection")?.hasAttribute(FOLD_HIDES_ATTRIBUTE)]).toEqual([true, false]);
  });

  it("draws a space anew when a subsection's fold changed", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const at = (collapsed: boolean) => roster({ repos: [repoSection({ id: "a", subsections: [{ id: "s1", collapsed, rows: [row({ id: "x" })] }] })] });
    const section = drawer.draw(at(false)).querySelector(".repo-section");

    // Act
    const second = drawer.draw(at(true));

    // Assert
    expect([second.querySelector(".repo-section") === section, second.querySelector(".sb-subsection")?.classList.contains("folded")]).toEqual([false, true]);
  });

  // A REORDER DRAWS NO ROW (keyed-rows.ts, 2026-11-23): the section is kept
  // and its entries moved into the wire's order.
  it("keeps a section whose subsection moved past a row, moving the entries", () => {
    // Arrange -- a, [foo: x], b, then [foo: x], a, b: every list holds the
    // same rows in the same order, only where foo stands changed.
    const drawer = createRosterDrawer(sidebarContext());
    const at = (before: string) =>
      roster({
        repos: [repoSection({ id: "s", rows: [row({ id: "a" }), row({ id: "b" })], subsections: [{ id: "foo", rows: [row({ id: "x" })], before }] })],
      });
    const section = drawer.draw(at("b")).querySelector(".repo-section");

    // Act
    const after = drawer.draw(at("a")).querySelector(".repo-section");

    // Assert
    const order = drawnEntries(after!.querySelector(":scope > .rows") as Element);
    expect([after === section, order]).toEqual([true, ["[foo]", "a", "b"]]);
  });

  it("patches a row in place beside a subsection standing between rows", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const at = (current: string) =>
      roster({
        repos: [
          repoSection({
            id: "s",
            rows: [row({ id: "a", current: current === "a" }), row({ id: "b", current: current === "b" })],
            subsections: [{ id: "foo", rows: [row({ id: "x" })], before: "b" }],
          }),
        ],
      });
    const section = drawer.draw(at("a")).querySelector(".repo-section");

    // Act
    const after = drawer.draw(at("b"));

    // Assert
    const order = drawnEntries(after.querySelector(".repo-section > .rows") as Element);
    expect([after.querySelector(".repo-section") === section, order, after.querySelector("[data-current]")?.getAttribute("data-roster-row")]).toEqual([
      true,
      ["a", "[foo]", "b"],
      "b",
    ]);
  });

  it("keeps a section whose rows changed order, moving its rows", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const at = (ids: string[]) => roster({ repos: [repoSection({ id: "a", rows: ids.map((id) => row({ id })) })] });
    const section = drawer.draw(at(["x", "y"])).querySelector(".repo-section");

    // Act
    const after = drawer.draw(at(["y", "x"])).querySelector(".repo-section");

    // Assert
    expect([after === section, [...after!.querySelectorAll("[data-roster-row]")].map((el) => el.getAttribute("data-roster-row"))]).toEqual([
      true,
      ["y", "x"],
    ]);
  });

  it("redraws a repository section the push changed", () => {
    // Arrange
    const sc = sidebarContext();
    const drawer = createRosterDrawer(sc);
    const before = repoElement(drawer.draw(roster({ repos: [ticking("a")] })), "a");

    // Act
    const after = repoElement(drawer.draw(roster({ repos: [ticking("a", "a renamed")] })), "a");

    // Assert
    expect([after === before, after?.textContent?.includes("a renamed")]).toEqual([false, true]);
  });

  it("tears down a changed section's clocks with its old drawing", () => {
    // Arrange
    const ticker = fakeTicker();
    const sc = sidebarContext(appContext(undefined, ticker));
    const drawer = createRosterDrawer(sc);
    drawer.draw(roster({ repos: [ticking("a")] }));
    const drawnOnce = ticker.subscribers();

    // Act
    drawer.draw(roster({ repos: [ticking("a", "a renamed")] }));

    // Assert
    expect(ticker.subscribers()).toBe(drawnOnce);
  });

  it("tears down a section the push no longer carries", () => {
    // Arrange
    const ticker = fakeTicker();
    const sc = sidebarContext(appContext(undefined, ticker));
    const drawer = createRosterDrawer(sc);
    drawer.draw(roster({ repos: [ticking("a")] }));
    const withA = ticker.subscribers();
    drawer.draw(roster({ repos: [ticking("a"), ticking("b")] }));

    // Act
    const drawn = drawer.draw(roster({ repos: [ticking("a")] }));

    // Assert
    expect([ticker.subscribers(), drawn.querySelector("[data-roster-row='ws-b']")]).toEqual([withA, null]);
  });

  it("places kept sections in the push's order", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    drawer.draw(roster({ repos: [ticking("a"), ticking("b")] }));

    // Act
    const drawn = drawer.draw(roster({ repos: [ticking("b"), ticking("a")] }));

    // Assert
    expect([...drawn.querySelectorAll("[data-roster-row]")].map((el) => el.getAttribute("data-roster-row"))).toEqual([
      "ws-b",
      "ws-a",
    ]);
  });

  it("keeps the repository sections when only the open section's heading changes", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const before = repoElement(drawer.draw(roster({ repos: [ticking("a")], openCount: 1 })), "a");

    // Act
    const drawn = drawer.draw(roster({ repos: [ticking("a")], openCount: 2 }));

    // Assert
    expect([repoElement(drawn, "a"), drawn.querySelector(`.${OPEN_COUNT_CLASS}`)?.textContent]).toEqual([before, "(2/2)"]);
  });

  it("repaints the open section's heading when only its unfolded count changes", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const before = drawer.draw(roster({ repos: [ticking("a")], openCount: 2, openUnfolded: 2 })).querySelector(`.${OPEN_SECTION_CLASS}`);

    // Act
    const drawn = drawer.draw(roster({ repos: [ticking("a")], openCount: 2, openUnfolded: 1 }));

    // Assert
    expect([drawn.querySelector(`.${OPEN_SECTION_CLASS}`) === before, drawn.querySelector(`.${OPEN_COUNT_CLASS}`)?.textContent]).toEqual([true, "(1/2)"]);
  });

  it("keeps the open section's own box, and so its scroll position, when only its count changes", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const before = drawer.draw(roster({ repos: [ticking("a")], openCount: 1 })).querySelector(`.${OPEN_SECTION_CLASS}`);

    // Act
    const after = drawer.draw(roster({ repos: [ticking("a")], openCount: 2 })).querySelector(`.${OPEN_SECTION_CLASS}`);

    // Assert
    expect(after).toBe(before);
  });

  it("keeps the open section's rows region across a count change", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const before = drawer.draw(roster({ repos: [ticking("a")], openCount: 1 })).querySelector(".sb-sections");

    // Act
    const after = drawer.draw(roster({ repos: [ticking("a")], openCount: 3 })).querySelector(".sb-sections");

    // Assert
    expect(after).toBe(before);
  });

  it("keeps the recently-merged band the push leaves unchanged", () => {
    // Arrange
    const band = mergedSection([row({ id: "ws-m", when: { case: "merged", value: { atMs: BigInt(NOW) } } })], false);
    const drawer = createRosterDrawer(sidebarContext());
    const before = drawer.draw(roster({ shown: "recentlyMerged", merged: band })).querySelector("[data-roster-row='ws-m']");

    // Act
    const after = drawer.draw(roster({ shown: "recentlyMerged", merged: band, repos: [ticking("a")] })).querySelector("[data-roster-row='ws-m']");

    // Assert
    expect(after).toBe(before);
  });

  it("keeps the backlog the push leaves unchanged", () => {
    // Arrange
    const band = backlogSection([row({ id: "ws-h" })]);
    const drawer = createRosterDrawer(sidebarContext());
    const before = drawer.draw(roster({ shown: "backlog", backlog: band })).querySelector("[data-roster-row='ws-h']");

    // Act
    const after = drawer.draw(roster({ shown: "backlog", backlog: band, repos: [ticking("a")] })).querySelector("[data-roster-row='ws-h']");

    // Assert
    expect(after).toBe(before);
  });

  /** Every stream drawn once: a repository, a backlogged row and a merged group. */
  const everyStream = () =>
    roster({
      repos: [ticking("a")],
      backlog: backlogSection([row({ id: "ws-h" })]),
      merged: mergedBand([mergedGroup({ id: "a", rows: [MERGED_ROW] })], false),
    });
  /** Each stream's section in DRAWN, by its class. */
  const sectionsOf = (drawn: HTMLElement) => [".open-section", ".backlog-section", ".merged-section"].map((cls) => drawn.querySelector(cls));

  it("keeps every section of a stream the push did not replace", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const first = everyStream();
    const [open, hidden, merged] = sectionsOf(drawer.draw(first));
    // Act: the push replaces the recently merged stream alone, which the section shown does not draw.
    const next = { ...first, revision: 2n, recentlyMerged: mergedBand([mergedGroup({ id: "a", rows: [row({ id: "ws-7", finished: true, status: { case: "merged", value: {} } }), MERGED_ROW] })], false) };
    const after = sectionsOf(drawer.draw(next));
    // Assert
    expect([after[0] === open, after[1] === hidden, after[2] === merged]).toEqual([true, true, true]);
  });

  it("redraws the section shown when the stream it draws is replaced", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const first = everyStream();
    first.workspaces.sectionMenu = sectionMenu("recentlyMerged");
    const [, , merged] = sectionsOf(drawer.draw(first));
    // Act: the push replaces the recently merged stream alone.
    const next = { ...first, revision: 2n, recentlyMerged: mergedBand([mergedGroup({ id: "a", rows: [row({ id: "ws-7", finished: true, status: { case: "merged", value: {} } }), MERGED_ROW] })], false) };
    const after = sectionsOf(drawer.draw(next));
    // Assert
    expect([merged !== null, after[2] === merged]).toEqual([true, false]);
  });

  it("keeps a stream's sections when a push replaces it with an equal snapshot", () => {
    // Arrange: a reconnect's first push restates every stream as it was.
    const drawer = createRosterDrawer(sidebarContext());
    const before = sectionsOf(drawer.draw(everyStream()));
    // Act
    const after = sectionsOf(drawer.draw(everyStream()));
    // Assert
    expect(after.map((section, i) => section === before[i])).toEqual([true, true, true]);
  });

  it("logs which streams the push replaced, at the push's revision", async () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const first = everyStream();
    drawer.draw(first);
    const capture = captureLogRecords("debug");
    // Act
    drawer.draw({ ...first, revision: 7n, finished: create(RosterFinishedRowsSchema, {}) });
    // Assert
    const record = await forwardedRecord(capture, "sidebar.roster");
    expect(record.context).toMatchObject({ revision: "7", changed_streams: ["finished"], redrawn_sections: 0 });
  });

  it("redraws the Recently Merged section when its loaded pages change, though its stream did not", () => {
    // Arrange
    let version = 0;
    const pages: MergedPages = { ...allMergesLoaded(), version: () => version };
    const drawer = createRosterDrawer(sidebarContext(undefined, undefined, undefined, undefined, undefined, pages));
    const streams = everyStream();
    streams.workspaces.sectionMenu = sectionMenu("recentlyMerged");
    const before = drawer.draw(streams).querySelector(".merged-section");
    // Act
    version = 1;
    const after = drawer.draw(streams).querySelector(".merged-section");
    // Assert
    expect(after === before).toBe(false);
  });

  it("redraws a workspaces section a drag rearranged, though its stream is the snapshot drawn", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const streams = everyStream();
    const before = drawer.draw(streams).querySelector(".repo-section") as HTMLElement;
    before.setAttribute(REARRANGED_ATTRIBUTE, "");
    // Act
    const after = drawer.draw(streams).querySelector(".repo-section");
    // Assert
    expect(after === before).toBe(false);
  });

  it("keeps a kept section's attention marker alive across the pass", () => {
    // Arrange
    const sc = sidebarContext();
    const attention = sc.attention;
    const drawer = createRosterDrawer(sc);
    const marked = repoSection({ id: "a", rows: [row({ id: "ws-a", attention: true })] });
    attention.beginPass();
    drawer.draw(roster({ repos: [marked] }));
    attention.endPass();

    // Act
    attention.beginPass();
    drawer.draw(roster({ repos: [marked, ticking("b")] }));
    attention.endPass();

    // Assert
    expect(attention.stateOf("ws-a")).not.toBeNull();
  });

  it("refuses a push naming one repository twice as a malformed view", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());

    // Act
    const draw = (): HTMLElement => drawer.draw(roster({ repos: [ticking("a"), ticking("a", "again")] }));

    // Assert
    expect(draw).toThrow(MalformedView);
  });

  it("tears down every section when the rail is disposed", () => {
    // Arrange
    const ticker = fakeTicker();
    const sc = sidebarContext(appContext(undefined, ticker));
    const drawer = createRosterDrawer(sc);
    drawer.draw(roster({ repos: [ticking("a"), ticking("b")] }));

    // Act
    drawer.dispose();

    // Assert
    expect(ticker.subscribers()).toBe(0);
  });

  it("gives each rail its own drawer, disposed with it", () => {
    // Arrange
    const ticker = fakeTicker();
    const sc = sidebarContext(appContext(undefined, ticker));
    const before = repoElement(drawWorkspaceRoster(roster({ repos: [ticking("a")] }), sc), "a");

    // Act
    disposeWorkspaceRoster(sc);
    const after = repoElement(drawWorkspaceRoster(roster({ repos: [ticking("a")] }), sc), "a");

    // Assert
    expect([after === before, ticker.subscribers()]).toEqual([false, 1]);
  });
});

describe("the recently merged rows' stylesheet", () => {
  /** A Recently Merged group drawing ROWS merges, shown. */
  const drawnGroup = (rows: number): HTMLElement => {
    const merges = Array.from({ length: rows }, (_, i) => row({ id: `ws-${i}`, finished: true, status: { case: "merged", value: {} } }));
    const drawn = drawWorkspaceRoster(
      roster({
        shown: "recentlyMerged",
        merged: mergedBand([mergedGroup({ id: "alpha", rows: merges })], false),
      }),
      sidebarContext(),
    );
    return drawn;
  };
  /** The open row's and the merged row's PART (the line, or its name), in that order. */
  const pair = (drawn: HTMLElement, part: string): [HTMLElement, HTMLElement] => {
    // THE OPEN ROW IS DRAWN WHILE OPEN IS SHOWN, the merged row while Recently
    // Merged is: the open section is set beside the merged one to compare them.
    const open = drawWorkspaceRoster(roster({ repos: [repoSection({ id: "alpha", rows: [row({ id: "open-1" })] })], tabs: [{ id: "open-1" }] }), sidebarContext());
    pane(drawn).prepend(pane(open).querySelector(".open-section") as HTMLElement);
    return [
      drawn.querySelector<HTMLElement>(`[data-roster-row='open-1'] ${part}`)!,
      drawn.querySelector<HTMLElement>(`.merged-section .merged-group [data-roster-row='ws-0'] ${part}`)!,
    ];
  };

  // A MERGED ROW IS THE STANDARD ROW (owner rulings A1 and A2, 2026-12-04):
  // its line and its name take an open row's rules, none of their own.
  it("starts a merged row's line where an open row's starts", () => {
    const drawn = drawnGroup(1);
    const [open, merged] = pair(drawn, "> .row");
    expect(inRail(drawn, () => cascadedValue(merged, "padding-left"))).toBe(inRail(drawn, () => cascadedValue(open, "padding-left")));
  });

  it("draws a merged row's name in an open row's name size and rest ink", () => {
    const drawn = drawnGroup(1);
    const [open, merged] = pair(drawn, "> .row > .name");
    const read = (name: HTMLElement): string[] => inRail(drawn, () => [cascadedValue(name, "font-size"), cascadedValue(name, "--name-rest")]);
    expect(read(merged)).toEqual(read(open));
  });
});

describe("the open rows' recency gutters", () => {
  /** The direction painted on workspace ID's gutter, or null when bare. */
  const gutterOf = (drawn: HTMLElement, id: string): string | null =>
    drawn.querySelector(`[data-roster-row='${id}'] > .row > .sb-gutter`)?.getAttribute("data-recency") ?? null;

  /** The roster U's open row for workspace "x", its one repository's first row. */
  const openX = (u: ReturnType<typeof roster>): RosterOpenRow => {
    const first = u.workspaces.repository?.spaces[0]?.children[0];
    if (first === undefined) throw new Error("the fixture has its open row");
    return first;
  };

  it("paints each reached row's gutter from the push", () => {
    // Arrange
    const u = roster({ repos: [repoSection({ id: "a", rows: [row({ id: "x" }), row({ id: "y" })] })], tabs: [{ id: "x" }, { id: "y" }] });
    openX(u).recencyGutter = create(RosterOpenRowRecencyGutterSchema, { reach: { case: "newer", value: { presses: 2 } } });

    // Act
    const drawn = createRosterDrawer(sidebarContext()).draw(u);

    // Assert
    expect([gutterOf(drawn, "x"), gutterOf(drawn, "y")]).toEqual(["newer", null]);
  });

  it("bares a gutter the next push no longer carries", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const reached = roster({ repos: [repoSection({ id: "a", rows: [row({ id: "x" })] })], tabs: [{ id: "x" }] });
    openX(reached).recencyGutter = create(RosterOpenRowRecencyGutterSchema, { reach: { case: "older", value: { presses: 1 } } });
    drawer.draw(reached);

    // Act
    const drawn = drawer.draw(roster({ repos: [repoSection({ id: "a", rows: [row({ id: "x" })] })], tabs: [{ id: "x" }] }));

    // Assert
    expect(gutterOf(drawn, "x")).toBeNull();
  });
});

describe("the open rows' tab numbers", () => {
  /** The number drawn on workspace ID's row, or null when its slot is empty. */
  const numberOf = (drawn: HTMLElement, id: string): string | null =>
    drawn.querySelector(`[data-roster-row='${id}'] > .row > .sb-num`)?.getAttribute("data-tab-number") ?? null;

  it("numbers each open row by its drawn tab, across repositories", () => {
    // Arrange
    const u = roster({
      repos: [repoSection({ id: "a", rows: [row({ id: "x" })] }), repoSection({ id: "b", rows: [row({ id: "y" })] })],
      tabs: [{ id: "y" }, { id: "x" }],
    });

    // Act
    const drawn = createRosterDrawer(sidebarContext()).draw(u);

    // Assert
    expect([numberOf(drawn, "x"), numberOf(drawn, "y")]).toEqual(["2", "1"]);
  });

  it("numbers a child row by its own tab", () => {
    // Arrange
    const u = roster({
      repos: [repoSection({ id: "a", rows: [row({ id: "p", children: [row({ id: "c" })] })] })],
      tabs: [{ id: "c" }, { id: "p" }],
    });

    // Act
    const drawn = createRosterDrawer(sidebarContext()).draw(u);

    // Assert
    expect([numberOf(drawn, "p"), numberOf(drawn, "c")]).toEqual(["2", "1"]);
  });

  it("renumbers a kept section's rows when a tab elsewhere shifts them", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const repos = [repoSection({ id: "a", rows: [row({ id: "x" })] }), repoSection({ id: "b", rows: [row({ id: "y" })] })];
    const first = drawer.draw(roster({ repos, tabs: [{ id: "y" }, { id: "x" }] }));
    const kept = first.querySelector("[data-roster-row='x']");

    // Act
    const second = drawer.draw(roster({ repos, tabs: [{ id: "y", drawn: "withheldCollapsed" }, { id: "x" }] }));

    // Assert
    expect([second.querySelector("[data-roster-row='x']") === kept, numberOf(second, "x")]).toEqual([true, "1"]);
  });

  it("leaves the slot of a row with no drawn tab empty", () => {
    // Arrange
    const u = roster({ repos: [repoSection({ id: "a", rows: [row({ id: "x" })] })], tabs: [] });

    // Act
    const drawn = createRosterDrawer(sidebarContext()).draw(u);

    // Assert
    expect([numberOf(drawn, "x"), drawn.querySelector("[data-roster-row='x'] .sb-num")?.textContent]).toEqual([null, ""]);
  });

  it("refuses an open row with no tab as a malformed view", () => {
    // Arrange
    const u = roster({ repos: [repoSection({ id: "a", rows: [row({ id: "x" })] })] });
    const open = u.workspaces.repository?.spaces[0]?.children[0];
    if (open === undefined) throw new Error("the fixture has its open row");
    open.tab = undefined;

    // Act
    const draw = (): unknown => createRosterDrawer(sidebarContext()).draw(u);

    // Assert
    expect(draw).toThrow(/spaces\[0\]\.children\[0\]\.tab/);
  });
});

describe("the tab number's stylesheet", () => {
  it.each([
    ["color", "var(--tab-number-color)"],
    ["font-size", "calc(0.62rem * var(--sidebar-text-scale))"],
    ["margin-left", "calc(-0.4rem - var(--row-indent))"],
    ["margin-right", "calc(0.1rem + var(--row-indent))"],
    ["text-align", "right"],
    ["width", "var(--tab-number-w)"],
  ])("draws the number with %s %s", (property, want) => {
    // Arrange
    const drawn = drawWorkspaceRoster(
      roster({ repos: [repoSection({ id: "a", rows: [row({ id: "x" })] })], tabs: [{ id: "x" }] }),
      sidebarContext(),
    );

    // Act
    const value = inRail(drawn, (rail) => cascadedValue(rail.querySelector(".sb-num")!, property));

    // Assert
    expect(value).toBe(want);
  });

  it("names the number's grey once, on the rail", () => {
    // Arrange
    const drawn = drawWorkspaceRoster(
      roster({ repos: [repoSection({ id: "a", rows: [row({ id: "x" })] })], tabs: [{ id: "x" }] }),
      sidebarContext(),
    );

    // Act
    const value = inRail(drawn, (rail) => cascadedValue(rail, "--tab-number-color"));

    // Assert
    expect(value.replace(/\s+/g, "")).toBe("color-mix(insrgb,var(--muted)85%,black)");
  });
});

describe("drawGroupedSection", () => {
  /** A section wire with a header and an expanded fold, and the shape it is drawn as. */
  const wire = () => {
    const u = mergedBand([], false);
    u.header = create(RosterSectionHeaderSchema, { label: { text: "x" } });
    return u;
  };
  const shape = { foldKey: "test-key", className: "test-section", target: { case: "recentlyMerged" as const, value: {} } };
  const groupEl = (id: string): HTMLElement => {
    const el = document.createElement("div");
    el.id = id;
    return el;
  };

  it("draws the GROUPS, in order, as the section's rows region under its header", () => {
    const section = drawGroupedSection(wire(), sidebarContext(), "p", shape, [groupEl("a"), groupEl("b")]);
    expect([section.classList.contains("test-section"), [...section.querySelector(":scope > .rows")!.children].map((el) => el.id)]).toEqual([
      true,
      ["a", "b"],
    ]);
  });

  it("leaves a section with no groups out of the rail", () => {
    const section = drawGroupedSection(wire(), sidebarContext(), "p", shape, []);
    expect([section.hidden, section.getAttribute(GROUPLESS_ATTRIBUTE)]).toEqual([true, "true"]);
  });

  it("refuses a header carrying a count as a malformed view", () => {
    const u = wire();
    u.header = create(RosterSectionHeaderSchema, { label: { text: "x" }, count: { workspaces: 1 } });
    expect(() => drawGroupedSection(u, sidebarContext(), "p", shape, [groupEl("a")])).toThrow(MalformedView);
  });

  it("appends what DECORATE_HEADER adds to the header", () => {
    const decorated = { ...shape, decorateHeader: (header: HTMLElement) => header.appendChild(groupEl("extra")) };
    const section = drawGroupedSection(wire(), sidebarContext(), "p", decorated, [groupEl("a")]);
    expect(section.querySelector(":scope > .repo-head > #extra")).not.toBeNull();
  });
});

describe("drawRepositoryGroup", () => {
  const key = create(RepositoryRefSchema, { id: "r1", dir: "/r/r1" });
  const parts = () => ({ head: document.createElement("div"), body: document.createElement("div") });

  it("names its section and repository, and holds the header above the body", () => {
    const { head, body } = parts();
    const group = drawRepositoryGroup("recently-merged", key, head, body, sidebarContext());
    expect([
      group.className,
      group.getAttribute(DEPLOYS_SECTION_ATTRIBUTE),
      group.getAttribute("data-repository"),
      [...group.children].indexOf(head),
      [...group.children].indexOf(body),
      body.classList.contains("rows"),
    ]).toEqual([MERGED_GROUP_CLASS, "recently-merged", "r1", 0, 1, true]);
  });

  it("folds the group on a click of its header", () => {
    const { head, body } = parts();
    const group = drawRepositoryGroup("recently-merged", key, head, body, sidebarContext());
    document.body.replaceChildren(group);
    head.click();
    expect(group.classList.contains("folded")).toBe(true);
  });
});

describe("a band section's height", () => {
  it.each([
    ["recentlyMerged", ".merged-section"],
    ["backlog", ".backlog-section"],
  ] as const)("sizes no %s section, which stands where the Open section stands", (shown, cls) => {
    const drawn = drawWorkspaceRoster(
      roster({ shown, merged: mergedSection([MERGED_ROW], false, 4), backlog: backlogSection([BACKLOG_ROW], 1, false, 4) }),
      sidebarContext(),
    );
    const section = pane(drawn).querySelector(cls) as HTMLElement;
    expect([section.hasAttribute(BAND_SIZED_ATTRIBUTE), section.querySelector(`:scope > .${RESIZE_HANDLE_CLASS}`)]).toEqual([false, null]);
  });
});

describe("the roster drawer: what each draw changed", () => {
  const at = (ids: string, current = "") =>
    roster({ repos: [repoSection({ id: "a", rows: ids.split("").map((id) => row({ id, current: id === current })) })] });
  const counts = (draw: ReturnType<ReturnType<typeof createRosterDrawer>["drawCounted"]>) => ({
    sections: draw.sectionsDrawn,
    drawn: draw.rowsDrawn,
    removed: draw.rowsRemoved,
    moved: draw.rowsMoved,
  });

  it("counts every row of the first draw, each section drawn", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());

    // Act
    const draw = drawer.drawCounted(at("xyz"));

    // Assert
    expect([draw.rowsDrawn, draw.sectionsDrawn > 0, rosterDrawChanged(draw)]).toEqual([3, true, true]);
  });

  it("draws nothing for a push that restates the roster drawn", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    drawer.drawCounted(at("xyz", "x"));

    // Act: every stream replaced by an equal snapshot.
    const draw = drawer.drawCounted(at("xyz", "x"));

    // Assert
    expect([counts(draw), draw.repainted, rosterDrawChanged(draw)]).toEqual([{ sections: 0, drawn: 0, removed: 0, moved: 0 }, 0, false]);
  });

  it("draws one row for a push that changed one row", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    drawer.drawCounted(at("xyz"));

    // Act
    const draw = drawer.drawCounted(at("xyz", "y"));

    // Assert
    expect(counts(draw)).toEqual({ sections: 0, drawn: 1, removed: 0, moved: 0 });
  });

  it("moves the rows a push reordered, keeping their section and drawing none", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const first = drawer.draw(at("xyz"));
    const section = first.querySelector(".repo-section");
    const before = ["x", "y", "z"].map((id) => first.querySelector(`[data-roster-row='${id}']`));

    // Act
    const draw = drawer.drawCounted(at("zxy"));

    // Assert
    const now = ["x", "y", "z"].map((id) => draw.element.querySelector(`[data-roster-row='${id}']`));
    expect([
      draw.element.querySelector(".repo-section") === section,
      now.every((el, i) => el === before[i]),
      [...draw.element.querySelectorAll(".repo-section [data-roster-row]")].map((el) => el.getAttribute("data-roster-row")),
      counts(draw),
    ]).toEqual([true, true, ["z", "x", "y"], { sections: 0, drawn: 0, removed: 0, moved: 3 }]);
  });

  it("draws only the row that joined a section", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const first = drawer.draw(at("xy"));
    const section = first.querySelector(".repo-section");

    // Act
    const draw = drawer.drawCounted(at("xwy"));

    // Assert
    expect([
      draw.element.querySelector(".repo-section") === section,
      counts(draw),
    ]).toEqual([true, { sections: 0, drawn: 1, removed: 0, moved: 1 }]);
  });

  it("draws only the hidden row a push changed, keeping the backlog", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const hiddenAt = (status: string) =>
      roster({ shown: "backlog", repos: [], backlog: backlogSection([row({ id: "h1" }), row({ id: "h2", status: { case: status, value: {} } as Parameters<typeof row>[0]["status"] })]) });
    const first = drawer.draw(hiddenAt("ready"));
    const section = first.querySelector(".backlog-section");
    const h1 = first.querySelector("[data-roster-row='h1']");

    // Act
    const draw = drawer.drawCounted(hiddenAt("dead"));

    // Assert
    expect([
      draw.element.querySelector(".backlog-section") === section,
      draw.element.querySelector("[data-roster-row='h1']") === h1,
      counts(draw),
    ]).toEqual([true, true, { sections: 0, drawn: 1, removed: 0, moved: 0 }]);
  });

});

describe("the Backlog grouped as the Open section is", () => {
  const draw = (section: ReturnType<typeof groupedBacklogSection>, sc = sidebarContext()): HTMLElement =>
    drawWorkspaceRoster(roster({ shown: "backlog", backlog: section }), sc);
  const backlogOf = (drawn: HTMLElement): HTMLElement => pane(drawn).querySelector(".backlog-section") as HTMLElement;
  /** The Backlog's drawing in order: "name:" a repository header, "[name n]" a subsection header, a row by id. */
  const shape = (drawn: HTMLElement): string[] =>
    [...backlogOf(drawn).querySelectorAll<HTMLElement>(".repo-head > .sb-label, .sb-subsection-head, [data-roster-row]")].map((el) => {
      if (el.hasAttribute("data-roster-row")) return el.getAttribute("data-roster-row") as string;
      if (el.classList.contains("sb-label")) return `${el.textContent}:`;
      return `[${el.querySelector(".sb-subsection-label")?.textContent} ${el.querySelector(`.${SPACE_COUNT_CLASS}`)?.textContent}]`;
    });
  const doom = (): ReturnType<typeof groupedBacklogSection> =>
    groupedBacklogSection([
      {
        id: "repo-1",
        name: "doom",
        rows: [row({ id: "a" }), row({ id: "b" })],
        subsections: [
          { name: "notes", rows: [row({ id: "c" })] },
          { name: "One-shots", oneShots: true, rows: [row({ id: "d" }), row({ id: "f" })] },
        ],
      },
      { id: "repo-2", name: "zettel", rows: [row({ id: "e" })] },
    ]);

  it("draws each repository's header over its loose rows, then its subsections' headers over theirs", () => {
    expect(shape(draw(doom()))).toEqual(["doom:", "a", "b", "[notes (1)]", "c", "[One-shots (2)]", "d", "f", "zettel:", "e"]);
  });

  it("draws its headers in the Open section's boxes, the one-shots ringed", () => {
    const drawn = backlogOf(draw(doom()));
    expect([
      drawn.querySelectorAll(".repo.repo-section > .repo-head").length,
      [...drawn.querySelectorAll(".sb-subsection")].map((sub) => [sub.getAttribute("data-space-kind"), sub.classList.contains("sb-space-ring")]),
    ]).toEqual([
      2,
      [
        ["subsection", false],
        ["one-shots", true],
      ],
    ]);
  });

  it("draws the flat list when the daemon sends no grouping", () => {
    const drawn = draw(backlogSection([row({ id: "a" }), row({ id: "b" })]));
    expect([shape(drawn), backlogOf(drawn).querySelector(".repo-section")]).toEqual([["a", "b"], null]);
  });

  it("keeps the section and its groups on a push that changes a row, redrawing that row alone", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const at = (current: string) =>
      roster({
        shown: "backlog",
        backlog: groupedBacklogSection([{ id: "repo-1", name: "doom", rows: [row({ id: "a", current: current === "a" }), row({ id: "b" })], subsections: [{ name: "notes", rows: [row({ id: "c", current: current === "c" })] }] }]),
      });
    const first = drawer.draw(at("a"));
    const [section, sub, b] = [first.querySelector(".backlog-section"), first.querySelector(".sb-subsection"), first.querySelector("[data-roster-row='b']")];

    // Act
    const second = drawer.draw(at("c"));

    // Assert
    expect([
      second.querySelector(".backlog-section") === section,
      second.querySelector(".sb-subsection") === sub,
      second.querySelector("[data-roster-row='b']") === b,
      shape(second),
    ]).toEqual([true, true, true, ["doom:", "a", "b", "[notes (1)]", "c"]]);
  });

  it("draws the grouping anew once a group's subsections change", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    const first = drawer.draw(roster({ shown: "backlog", backlog: groupedBacklogSection([{ id: "repo-1", name: "doom", rows: [row({ id: "a" })] }]) }));
    const section = first.querySelector(".backlog-section");

    // Act
    const second = drawer.draw(
      roster({ shown: "backlog", backlog: groupedBacklogSection([{ id: "repo-1", name: "doom", rows: [row({ id: "a" })], subsections: [{ name: "notes", rows: [row({ id: "c" })] }] }]) }),
    );

    // Assert
    expect([second.querySelector(".backlog-section") === section, shape(second)]).toEqual([false, ["doom:", "a", "[notes (1)]", "c"]]);
  });

  it.each([
    { name: "a subsection header with no kind", spoil: (u: RosterBacklogSection) => (u.spaces!.repositories[0].subsections[0].header!.kind = { case: undefined }) },
    { name: "a repository header naming nothing", spoil: (u: RosterBacklogSection) => (u.spaces!.repositories[0].header!.name!.text = "") },
    { name: "a subsection header with no count", spoil: (u: RosterBacklogSection) => (u.spaces!.repositories[0].subsections[0].header!.count = undefined) },
  ])("refuses $name as a malformed view", ({ spoil }) => {
    const section = doom();
    spoil(section);
    expect(() => draw(section)).toThrow(MalformedView);
  });
});

describe("backlogRegions", () => {
  it("answers the flat list's one box while the daemon sends no grouping", () => {
    expect(backlogRegions(backlogSection([row({ id: "a" })]), "B").map((r) => [r.path, r.rows.rows.length])).toEqual([["B.backlog_rows", 1]]);
  });

  it("answers each repository's loose rows, then each of its subsections', in drawn order", () => {
    const section = groupedBacklogSection([
      { id: "repo-1", name: "doom", rows: [row({ id: "a" })], subsections: [{ name: "notes", rows: [row({ id: "c" }), row({ id: "d" })] }] },
      { id: "repo-2", name: "zettel", rows: [row({ id: "e" })] },
    ]);
    expect(backlogRegions(section, "B").map((r) => [r.path, r.rows.rows.length])).toEqual([
      ["B.spaces.repositories[0]", 1],
      ["B.spaces.repositories[0].subsections[0]", 2],
      ["B.spaces.repositories[1]", 1],
    ]);
  });
});
