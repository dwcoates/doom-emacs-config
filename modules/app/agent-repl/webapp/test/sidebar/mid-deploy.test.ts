// @vitest-environment jsdom
// The Open section while the daemon serving is the build before spaces. See src/sidebar/mid-deploy.ts.
import { create } from "@bufbuild/protobuf";
import { afterEach, describe, expect, it, vi } from "vitest";
import { UpdateSidebarViewResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_sidebar_view_pb";
import { RosterRepoSectionSchema, RosterRepositoryViewSchema, type RosterRepositoryView } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { sectionFold, trackDaemonFold } from "../../src/sidebar/fold.js";
import { createMidDeploy, incumbentSections, MID_DEPLOY_CLASS, MID_DEPLOY_TEXT } from "../../src/sidebar/mid-deploy.js";
import { createRosterDrawer } from "../../src/sidebar/roster.js";
import { spyLog } from "../log-spy.js";
import { appContext, repoSection, roster, row, sidebarContext } from "./harness.js";

/** A repository view with N repositories in the old shape and SPACES spaces. */
function view(sections: number, spaces: number): RosterRepositoryView {
  return create(RosterRepositoryViewSchema, {
    sections: Array.from({ length: sections }, () => create(RosterRepoSectionSchema, {})),
    spaces: Array.from({ length: spaces }, (_, index) => repoSection({ id: `repo-${index}` })),
  });
}

/** A whole roster from an incumbent of the build before spaces: N repositories in `sections`, no space. */
function incumbentRoster(sections = 2): ReturnType<typeof roster> {
  const made = roster({ repos: [] });
  made.workspaces.repository = view(sections, 0);
  made.workspaces.repository.openCount = { $typeName: "frontend.v1.RosterOpenCount", workspaces: 0, unfolded: 0 };
  return made;
}

afterEach(() => {
  vi.restoreAllMocks();
  document.body.replaceChildren();
});

describe("incumbentSections", () => {
  it("answers how many repositories an incumbent's sections list when it sends no space", () => {
    expect(incumbentSections(view(3, 0))).toBe(3);
  });

  it("answers nothing for a daemon that sends spaces beside sections", () => {
    expect(incumbentSections(view(2, 2))).toBeNull();
  });

  it("answers nothing for a legitimately empty roster, with neither", () => {
    expect(incumbentSections(view(0, 0))).toBeNull();
  });
});

describe("createMidDeploy", () => {
  it("records its entry once, at info, with the repository count", () => {
    // Arrange
    const state = createMidDeploy();
    const info = spyLog("info");
    // Act
    const active = [state.drawn(view(2, 0)), state.drawn(view(2, 0))];
    // Assert
    expect([active, info.mock.calls.map(([, options]) => [options.operation, options.context])]).toEqual([
      [true, true],
      [["sidebar.mid-deploy.entered", { repositories: 2 }]],
    ]);
  });

  it("records its exit once, at info, when spaces return", () => {
    // Arrange
    const state = createMidDeploy();
    state.drawn(view(2, 0));
    const info = spyLog("info");
    // Act
    const active = [state.drawn(view(2, 1)), state.drawn(view(2, 1))];
    // Assert
    expect([active, state.active(), info.mock.calls.map(([, options]) => options.operation)]).toEqual([
      [false, false],
      false,
      ["sidebar.mid-deploy.left"],
    ]);
  });

  it("never enters for a legitimately empty roster", () => {
    // Arrange
    const state = createMidDeploy();
    const info = spyLog("info");
    // Act
    const active = state.drawn(view(0, 0));
    // Assert
    expect([active, info.mock.calls.length]).toEqual([false, 0]);
  });

  it.each(["warn", "error"] as const)("writes nothing at %s on entry or exit", (level) => {
    // Arrange
    const state = createMidDeploy();
    const spy = spyLog(level);
    // Act
    state.drawn(view(1, 0));
    state.drawn(view(1, 1));
    // Assert
    expect(spy).not.toHaveBeenCalled();
  });
});

describe("the Open section mid-deploy", () => {
  /** The Open section's rows region of DRAWN. */
  const openBody = (drawn: HTMLElement): HTMLElement => drawn.querySelector(".open-section > .sb-sections") as HTMLElement;

  it("draws the one line in place of its rows, keeping its heading", () => {
    // Act
    const drawn = createRosterDrawer(sidebarContext()).draw(incumbentRoster());
    // Assert
    expect([
      [...openBody(drawn).children].map((el) => [el.className, el.textContent]),
      drawn.querySelector(".open-section > .repo-head .sb-label")?.textContent,
    ]).toEqual([[[MID_DEPLOY_CLASS, MID_DEPLOY_TEXT]], "Open"]);
  });

  it("draws its repositories again once the new build takes over", () => {
    // Arrange
    const drawer = createRosterDrawer(sidebarContext());
    drawer.draw(incumbentRoster());
    // Act
    const drawn = drawer.draw(roster({ revision: 2n, repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })] }));
    // Assert
    expect([drawn.querySelector(`.${MID_DEPLOY_CLASS}`), drawn.querySelector("[data-roster-row='ws-1']") !== null]).toEqual([null, true]);
  });

  it("draws no line for a legitimately empty roster", () => {
    const drawn = createRosterDrawer(sidebarContext()).draw(roster({ repos: [] }));
    expect([openBody(drawn).children.length, drawn.querySelector(`.${MID_DEPLOY_CLASS}`)]).toEqual([0, null]);
  });
});

describe("a space's fold mid-deploy", () => {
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
    sc.midDeploy.drawn(view(1, 0));
    return { asked, sc };
  }

  it("asks nothing, folds nothing, and says so at info", () => {
    // Arrange
    const { asked, sc } = midDeploy();
    const box = document.createElement("div");
    document.body.appendChild(box);
    trackDaemonFold(box, "space:lead-1", false, sc);
    const info = spyLog("info");
    // Act
    sectionFold(sc, "space:lead-1", { case: "space", value: create(WorkspaceRefSchema, { id: "lead-1" }) })(box, box);
    // Assert
    expect([asked, box.classList.contains("folded"), info.mock.calls.map(([, options]) => options.operation)]).toEqual([
      [],
      false,
      ["sidebar.fold.mid-deploy"],
    ]);
  });

  it("still folds a band section, which the incumbent folds alike", () => {
    // Arrange
    const { sc } = midDeploy();
    const box = document.createElement("div");
    document.body.appendChild(box);
    trackDaemonFold(box, "backlog", false, sc);
    // Act
    sectionFold(sc, "backlog", { case: "backlog", value: {} })(box, box);
    // Assert
    expect(box.classList.contains("folded")).toBe(true);
  });
});
