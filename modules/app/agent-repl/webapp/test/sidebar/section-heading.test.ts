// @vitest-environment jsdom
// The one section heading and its menu. See src/sidebar/section-heading.ts.
import { create } from "@bufbuild/protobuf";
import { afterEach, describe, expect, it } from "vitest";
import {
  UpdateSidebarViewResponseSchema,
  type UpdateSidebarViewRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_sidebar_view_pb";
import { RosterShownSectionSchema } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import { createRosterDrawer } from "../../src/sidebar/roster.js";
import {
  drawRosterShownSection,
  sectionMenuOptions,
  SECTION_MENU_ATTRIBUTE,
  SECTION_OPTION_ATTRIBUTE,
  SECTION_TITLE_ATTRIBUTE,
  showSection,
} from "../../src/sidebar/section-heading.js";
import { sectionMenu, type TestShownSection } from "../roster-families.js";
import {
  NOW,
  appContext,
  backlogSection,
  mergedSection,
  repoSection,
  roster,
  row,
  sidebarContext,
} from "./harness.js";

/** A sidebar whose daemon records every UpdateSidebarView; `first` settles with the first. */
function recording(): { asked: UpdateSidebarViewRequest[]; first: Promise<UpdateSidebarViewRequest>; sc: ReturnType<typeof sidebarContext> } {
  const asked: UpdateSidebarViewRequest[] = [];
  let heard: (request: UpdateSidebarViewRequest) => void = () => undefined;
  const first = new Promise<UpdateSidebarViewRequest>((resolve) => (heard = resolve));
  const sc = sidebarContext(
    appContext({
      updateSidebarView: (request) => {
        asked.push(request);
        heard(request);
        return create(UpdateSidebarViewResponseSchema, { result: { case: "success", value: {} } });
      },
    }),
  );
  return { asked, first, sc };
}

/** A roster with a repository, a merge and a backlogged workspace, showing SHOWN. */
function every(shown: TestShownSection) {
  const merged = row({ id: "ws-m", finished: true, status: { case: "merged", value: {} }, when: { case: "merged", value: { atMs: BigInt(NOW) } } });
  return roster({
    shown,
    repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-o" })] })],
    merged: mergedSection([merged], false),
    backlog: backlogSection([row({ id: "ws-b" })]),
  });
}

/** The sections the pane places, by class, top to bottom, the Merge Queue aside. */
const placed = (drawn: HTMLElement): string[] =>
  [...(drawn.querySelector(".sb-pane") as HTMLElement).children]
    .map((el) => ["open-section", "merged-section", "backlog-section"].find((c) => el.classList.contains(c)) ?? "other")
    .filter((c) => c !== "other");

afterEach(() => document.body.replaceChildren());

describe("drawRosterShownSection", () => {
  it.each(["open", "recentlyMerged", "backlog"] as const)("reads the %s arm", (arm) => {
    expect(drawRosterShownSection(create(RosterShownSectionSchema, { section: { case: arm, value: {} } }), "s")).toBe(arm);
  });

  it("refuses an unset arm as a malformed view", () => {
    expect(() => drawRosterShownSection(create(RosterShownSectionSchema, {}), "s")).toThrow(MalformedView);
  });

  it("refuses a missing section as a malformed view", () => {
    expect(() => drawRosterShownSection(undefined, "s")).toThrow(MalformedView);
  });
});

describe("sectionMenuOptions", () => {
  it("draws the three options in order, the shown one checked", () => {
    const options = sectionMenuOptions(sectionMenu("backlog"), "m", () => undefined);
    expect(options.map((o) => [o.label, o.shown, o.attribute[1]])).toEqual([
      ["Open", false, "open"],
      ["Recently Merged", false, "recentlyMerged"],
      ["Backlog", true, "backlog"],
    ]);
  });

  it("hands a pick its option's own section token", () => {
    const picked: string[] = [];
    sectionMenuOptions(sectionMenu("open"), "m", (section) => picked.push(String(section.section.case)))[1].pick();
    expect(picked).toEqual(["recentlyMerged"]);
  });
});

describe("only the section shown is drawn", () => {
  it.each([
    ["open", "open-section"],
    ["recentlyMerged", "merged-section"],
    ["backlog", "backlog-section"],
  ] as const)("places %s alone", (shown, cls) => {
    expect(placed(createRosterDrawer(sidebarContext()).draw(every(shown)))).toEqual([cls]);
  });

  it("places the section shown first, where the Open section stands", () => {
    const pane = createRosterDrawer(sidebarContext()).draw(every("backlog")).querySelector(".sb-pane") as HTMLElement;
    expect(pane.firstElementChild?.classList.contains("backlog-section")).toBe(true);
  });

  it("draws an empty Backlog when it is shown, its heading still the way back", () => {
    const drawn = createRosterDrawer(sidebarContext()).draw(roster({ shown: "backlog", backlog: backlogSection([]) }));
    expect([placed(drawn), drawn.querySelector(`.backlog-section [${SECTION_TITLE_ATTRIBUTE}]`) !== null]).toEqual([["backlog-section"], true]);
  });
});

describe("the heading", () => {
  /** The title of the section shown in DRAWN. */
  const titleOf = (drawn: HTMLElement): HTMLElement => drawn.querySelector(`.sb-pane > .repo [${SECTION_TITLE_ATTRIBUTE}]`) as HTMLElement;

  it.each([
    ["open", "Open(1/1)▾"],
    ["backlog", "Backlog(1)▾"],
  ] as const)("is the %s section's own header", (shown, text) => {
    expect(titleOf(createRosterDrawer(sidebarContext()).draw(every(shown))).textContent).toBe(text);
  });

  it("is the Recently Merged section's own header", () => {
    expect(titleOf(createRosterDrawer(sidebarContext()).draw(every("recentlyMerged"))).querySelector(".sb-label")?.textContent).toBe("Recently Merged");
  });

  it("drops the menu of the three, the shown one checked", () => {
    // Arrange
    const drawn = createRosterDrawer(sidebarContext()).draw(every("recentlyMerged"));
    document.body.appendChild(drawn);
    // Act
    titleOf(drawn).click();
    // Assert
    const menu = drawn.querySelector<HTMLElement>(`.sb-pane > .repo [${SECTION_MENU_ATTRIBUTE}]`) as HTMLElement;
    expect([
      menu.hidden,
      [...menu.querySelectorAll(`[${SECTION_OPTION_ATTRIBUTE}]`)].map((o) => [o.getAttribute(SECTION_OPTION_ATTRIBUTE), o.querySelector(".sb-app-check")?.textContent]),
    ]).toEqual([
      false,
      [
        ["open", ""],
        ["recentlyMerged", "✓"],
        ["backlog", ""],
      ],
    ]);
  });

  it("sends show_section with the picked option's token", async () => {
    // Arrange
    const { first, sc } = recording();
    const drawn = createRosterDrawer(sc).draw(every("open"));
    document.body.appendChild(drawn);
    titleOf(drawn).click();
    // Act
    (drawn.querySelector(`[${SECTION_OPTION_ATTRIBUTE}="backlog"]`) as HTMLElement).click();
    // Assert
    const change = (await first).change;
    expect(change.case === "showSection" ? change.value.section?.section.case : change.case).toBe("backlog");
  });

  it("closes the menu on a pick", () => {
    const drawn = createRosterDrawer(recording().sc).draw(every("open"));
    document.body.appendChild(drawn);
    titleOf(drawn).click();
    (drawn.querySelector(`[${SECTION_OPTION_ATTRIBUTE}="backlog"]`) as HTMLElement).click();
    expect((drawn.querySelector(`[${SECTION_MENU_ATTRIBUTE}]`) as HTMLElement).hidden).toBe(true);
  });

  it.each(["open", "recentlyMerged", "backlog"] as const)("never folds the %s section, asking nothing", (shown) => {
    // Arrange
    const { asked, sc } = recording();
    const drawn = createRosterDrawer(sc).draw(every(shown));
    document.body.appendChild(drawn);
    const section = drawn.querySelector(".sb-pane > .repo") as HTMLElement;
    // Act
    (section.querySelector(":scope > .repo-head") as HTMLElement).click();
    titleOf(drawn).click();
    // Assert
    expect([section.classList.contains("folded"), section.querySelector(":scope > .repo-head[data-section-fold]"), asked]).toEqual([false, null, []]);
  });
});

describe("showSection", () => {
  it.each(["open", "recentlyMerged", "backlog"] as const)("asks the daemon to show the %s section", async (shown) => {
    // Arrange
    const { first, sc } = recording();

    // Act
    showSection(sc.ctx, create(RosterShownSectionSchema, { section: { case: shown, value: {} } }), shown);

    // Assert
    const change = (await first).change;
    expect(change.case === "showSection" ? change.value.section?.section.case : change.case).toBe(shown);
  });

  it("is the only place the sidebar builds a show_section ask", () => {
    // Arrange
    const sources = import.meta.glob<string>(["../../src/**/*.ts", "../../src/**/*.tsx"], { query: "?raw", import: "default", eager: true });

    // Act
    const builders = Object.keys(sources).filter((file) => sources[file].includes('case: "showSection"'));

    // Assert
    expect(builders).toEqual(["../../src/sidebar/section-heading.ts"]);
  });
});
