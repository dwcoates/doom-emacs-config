// @vitest-environment jsdom
// The Open section while the daemon serving is of an earlier build, mid-deploy. See src/sidebar/mid-deploy.ts.
import { create } from "@bufbuild/protobuf";
import { afterEach, describe, expect, it, vi } from "vitest";
import { UpdateSidebarViewResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_sidebar_view_pb";
import type { WorkspaceRoster } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { sectionFold, trackDaemonFold } from "../../src/sidebar/fold.js";
import { createMidDeploy, incumbentRoster, MID_DEPLOY_CLASS, MID_DEPLOY_TEXT } from "../../src/sidebar/mid-deploy.js";
import { createRosterDrawer } from "../../src/sidebar/roster.js";
import { SECTION_TITLE_ATTRIBUTE } from "../../src/sidebar/section-heading.js";
import { spyLog } from "../log-spy.js";
import { appContext, repoSection, roster, row, sidebarContext } from "./harness.js";

/** A whole roster of this build, with one space holding WORKSPACE. */
function current(workspace = "ws-1", revision = 1n): ReturnType<typeof roster> {
  return roster({ revision, repos: [repoSection({ id: "repo-1", rows: [row({ id: workspace })] })] });
}

/** The same roster as an incumbent of an earlier build sends it: no section menu. */
function incumbent(revision = 1n): ReturnType<typeof roster> {
  const made = current("ws-1", revision);
  made.workspaces.sectionMenu = undefined;
  return made;
}

/** The workspaces stream of R. */
const workspaces = (r: ReturnType<typeof roster>): WorkspaceRoster => r.workspaces;

afterEach(() => {
  vi.restoreAllMocks();
  document.body.replaceChildren();
});

describe("incumbentRoster", () => {
  it("says a roster with no section menu comes from an incumbent mid-deploy", () => {
    expect(incumbentRoster(workspaces(incumbent()))).toBe(true);
  });

  it("says a roster with a section menu is this build's", () => {
    expect(incumbentRoster(workspaces(current()))).toBe(false);
  });

  it("says an empty roster with a section menu is this build's", () => {
    expect(incumbentRoster(workspaces(roster({ repos: [] })))).toBe(false);
  });
});

describe("createMidDeploy", () => {
  it("records its entry once, at info, with the spaces the incumbent sent", () => {
    // Arrange
    const state = createMidDeploy();
    const info = spyLog("info");
    // Act
    const active = [state.drawn(workspaces(incumbent())), state.drawn(workspaces(incumbent()))];
    // Assert
    expect([active, info.mock.calls.map(([, options]) => [options.operation, options.context])]).toEqual([
      [true, true],
      [["sidebar.mid-deploy.entered", { spaces: 1 }]],
    ]);
  });

  it("records its exit once, at info, when a roster carries the menu again", () => {
    // Arrange
    const state = createMidDeploy();
    state.drawn(workspaces(incumbent()));
    const info = spyLog("info");
    // Act
    const active = [state.drawn(workspaces(current())), state.drawn(workspaces(current()))];
    // Assert
    expect([active, state.active(), info.mock.calls.map(([, options]) => options.operation)]).toEqual([
      [false, false],
      false,
      ["sidebar.mid-deploy.left"],
    ]);
  });

  it("never enters for a roster of this build", () => {
    // Arrange
    const state = createMidDeploy();
    const info = spyLog("info");
    // Act
    const active = state.drawn(workspaces(roster({ repos: [] })));
    // Assert
    expect([active, info.mock.calls.length]).toEqual([false, 0]);
  });

  it.each(["warn", "error"] as const)("writes nothing at %s on entry or exit", (level) => {
    // Arrange
    const state = createMidDeploy();
    const spy = spyLog(level);
    // Act
    state.drawn(workspaces(incumbent()));
    state.drawn(workspaces(current()));
    // Assert
    expect(spy).not.toHaveBeenCalled();
  });
});

describe("the Open section mid-deploy", () => {
  /** The Open section's rows region of DRAWN. */
  const openBody = (drawn: HTMLElement): HTMLElement => drawn.querySelector(".open-section > .sb-sections") as HTMLElement;

  it("draws the one line in place of its rows", () => {
    const drawn = createRosterDrawer(sidebarContext()).draw(incumbent());
    expect([...openBody(drawn).children].map((el) => [el.className, el.textContent])).toEqual([[MID_DEPLOY_CLASS, MID_DEPLOY_TEXT]]);
  });

  it("draws none of the spaces the incumbent sent", () => {
    const drawn = createRosterDrawer(sidebarContext()).draw(incumbent());
    expect(drawn.querySelector("[data-roster-row]")).toBeNull();
  });

  it("draws its plain heading, labelled Open", () => {
    const drawn = createRosterDrawer(sidebarContext()).draw(incumbent());
    expect(drawn.querySelector(".open-section > .repo-head .sb-label")?.textContent).toBe("Open");
  });

  it("draws no section menu on its heading", () => {
    const drawn = createRosterDrawer(sidebarContext()).draw(incumbent());
    expect(drawn.querySelector(`[${SECTION_TITLE_ATTRIBUTE}]`)).toBeNull();
  });

  it("draws its spaces and its menu again once the new build takes over", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    drawer.draw(incumbent());
    // Act
    const drawn = drawer.draw(current("ws-1", 2n));
    // Assert
    expect([
      drawn.querySelector(`.${MID_DEPLOY_CLASS}`),
      drawn.querySelector("[data-roster-row='ws-1']") !== null,
      drawn.querySelector(`.open-section [${SECTION_TITLE_ATTRIBUTE}]`) !== null,
    ]).toEqual([null, true, true]);
  });

  it("enters the state from a drawn roster of this build", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    drawer.draw(current());
    // Act
    const drawn = drawer.draw(incumbent(2n));
    // Assert
    expect([drawn.querySelector(`.${MID_DEPLOY_CLASS}`) !== null, drawn.querySelector("[data-roster-row]")]).toEqual([true, null]);
  });

  it("draws no line for an empty roster of this build", () => {
    const drawn = createRosterDrawer(sidebarContext()).draw(roster({ repos: [] }));
    expect([openBody(drawn).children.length, drawn.querySelector(`.${MID_DEPLOY_CLASS}`)]).toEqual([0, null]);
  });
});

describe("a fold mid-deploy", () => {
  /** A sidebar whose daemon records every UpdateSidebarView, mid-deploy. */
  function midDeploy(): { asked: unknown[]; sc: ReturnType<typeof sidebarContext> } {
    const asked: unknown[] = [];
    const sc = sidebarContext(
      appContext({
        updateSidebarView: (request) => {
          asked.push(request);
          return create(UpdateSidebarViewResponseSchema, { result: { case: "success", value: {} } });
        },
      }),
    );
    sc.midDeploy.drawn(workspaces(incumbent()));
    return { asked, sc };
  }

  it.each([
    { name: "a space's", key: "space:lead-1", target: { case: "space", value: create(WorkspaceRefSchema, { id: "lead-1" }) } as const },
    { name: "the Merge Queue band's", key: "mergeQueue", target: { case: "mergeQueue", value: {} } as const },
  ])("asks nothing for $name fold, folds nothing, and says so at info", ({ key, target }) => {
    // Arrange
    const { asked, sc } = midDeploy();
    const box = document.createElement("div");
    document.body.appendChild(box);
    trackDaemonFold(box, key, false, sc);
    const info = spyLog("info");
    // Act
    sectionFold(sc, key, target)(box, box);
    // Assert
    expect([asked, box.classList.contains("folded"), info.mock.calls.map(([, options]) => options.operation)]).toEqual([
      [],
      false,
      ["sidebar.fold.mid-deploy"],
    ]);
  });
});
