/**
 * SIDEBAR — the roster and every workspace verb.
 *
 * The roster is the ONE global stream. Every section's fold and every row's
 * open detail are the DAEMON'S view state, carried on the push so the sidebar looks
 * the same in every workspace's page (owner rulings, 2026-10-06): a gesture
 * paints its page at once and asks UpdateSidebarView, and the push reconciles.
 *
 * The blink cadence gets its own section because it is specified exactly once,
 * on `RosterRowAttention` — two blinks at 500 ms on/off, then steady — and
 * divergence from the Emacs tab bar is a defect. Fake timers make that
 * assertable rather than a matter of watching it.
 */
import type { FinishWorkspaceRequest } from "../../../proto/gen/ts/agentrepl/v1/endpoint_finish_workspace_pb";
import type { ListMergedWorkspacesRequest } from "../../../proto/gen/ts/agentrepl/v1/endpoint_list_merged_workspaces_pb";
import { afterEach, describe, expect, it, vi } from "vitest";

import { RosterRowSchema, RosterRowWhenSchema } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";

import { bootColdOnce, sharedMount, startHarness, type Harness } from "./harness";
import { PREFS_KEY } from "../../src/sidebar/sidebar";
import type { UpdateSidebarViewRequest } from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_sidebar_view_pb";
import {
  assertVocabCoversArms,
  isColoredMergeArm,
  RENDER_COLORS,
  mergeGlyph,
  rosterStatusColor,
} from "./vocab";
import {
  ROSTER_MERGE_ARMS,
  ROSTER_STATUS_ARMS,
  WORKSPACE_ID,
  assertCoversOneof,
  roster,
  rosterRow,
} from "./fixtures";

let harness: Harness;

bootColdOnce();

/**
 * THE FILE'S ONE MOUNTED APP. Each case pushes its whole roster onto it
 * (`withRoster`), as the daemon pushes every roster change.
 */
const shared = sharedMount({ endCase: emptyRoster });

/**
 * Push the roster empty at a case's end, as the daemon pushes a roster with
 * nothing open: the case's rows leave the rail, so the next case's rows are
 * drawn new (a row's blink starts at its first draw) rather than updated.
 */
async function emptyRoster(app: Harness): Promise<void> {
  app.fake.setRoster(roster({ rows: [] }));
  await app.settle();
}

afterEach(async () => {
  if (harness !== undefined && !shared.owns(harness)) await harness.stop();
});

/** Boot with one roster already scripted. */
/** Boot a FRESH app with one roster scripted: for a case about the boot itself. */
async function withFreshRoster(init: Parameters<typeof roster>[0]): Promise<Harness> {
  harness = await startHarness({ arrange: (fake) => fake.setRoster(roster(init)) });
  return harness;
}

async function withRoster(init: Parameters<typeof roster>[0]): Promise<Harness> {
  harness = await shared();
  harness.fake.setRoster(roster(init));
  await harness.settle();
  return harness;
}

describe("arm coverage", () => {
  it("covers every roster status arm", () => {
    assertCoversOneof(RosterRowSchema, "status", [...ROSTER_STATUS_ARMS]);
  });

  it("gives every status arm a color in the vocabulary", () => {
    assertVocabCoversArms(RENDER_COLORS.roster_status, [...ROSTER_STATUS_ARMS], "roster_status");
  });

  it("covers every when-column arm", () => {
    assertCoversOneof(RosterRowWhenSchema, "shown", [
      "merged",
      "backlogged",
      "syncMerging",
      "turnRunning",
      "noTurnRunning",
    ]);
  });

  it("gives every merge arm a glyph, and a color only where the vocabulary declares one", () => {
    // Assert: the merge pipeline spends no lifecycle color except on the arms
    // colored_merge_arms declares (owner ruling, 2026-09-28).
    for (const arm of ROSTER_MERGE_ARMS) {
      expect(mergeGlyph(arm)).not.toBe("");
      if (!isColoredMergeArm(arm)) expect(rosterStatusColor(arm)).toBe("none");
    }
  });

  it.each([
    // A failed merge is green, the workspace back with the user (owner
    // ruling, 2026-10-13); its glyph's red is an ink, not the arm's color.
    ["mergeFailed", "green"],
    ["merging", "purple"],
  ])("paints the colored merge arm %s %s", (arm, color) => {
    expect(rosterStatusColor(arm)).toBe(color);
  });
});

/** A repository's header, the fold control of its space. */
const REPOSITORY_FOLD = '.sb-pane .repo-section > .repo-head[data-section-fold]';

/** The fold the one recorded UpdateSidebarView asked for, and of which space or section. */
function askedFold(): { section: string | undefined; space: string | undefined; fold: string | undefined } {
  const [request] = harness.fake.calls<UpdateSidebarViewRequest>("updateSidebarView");
  if (request?.change.case !== "foldSection") return { section: undefined, space: undefined, fold: undefined };
  const section = request.change.value.section;
  return { section: section.case, space: section.case === "space" ? section.value.id : undefined, fold: request.change.value.fold.case };
}

/** The one repository's space, its lead the selection, collapsed when COLLAPSED. */
const SELECTED_REPOSITORY = (collapsed: boolean) => [
  { repositoryId: "repo-1", label: "doom", rows: [rosterRow()], collapsed, leadCurrent: true },
];

describe("repository folds", () => {
  it("only selects an expanded repository's lead, asking no fold, on a click while it is not the selection", async () => {
    // Arrange: a boot of its own, so the fold this click draws ahead of the daemon's push reaches no other case
    await withFreshRoster({});
    harness.fake.clearCalls();
    // Act
    await harness.click(REPOSITORY_FOLD);
    // Assert
    const selected = harness.fake.calls<{ workspace?: { id: string } }>("selectInEditor").map((request) => request.workspace?.id);
    expect([askedFold().fold, selected]).toEqual([undefined, ["lead-repo-1"]]);
  });

  it("asks the daemon to collapse an expanded repository, naming its lead, on a click while it is the selection", async () => {
    // Arrange
    await withRoster({ repositorySections: SELECTED_REPOSITORY(false) });
    harness.fake.clearCalls();
    // Act
    await harness.click(REPOSITORY_FOLD);
    // Assert
    expect(askedFold()).toEqual({ section: "space", space: "lead-repo-1", fold: "collapse" });
  });

  it("asks the daemon to expand a collapsed repository, naming its lead, on a click while it is the selection", async () => {
    // Arrange
    await withRoster({ repositorySections: SELECTED_REPOSITORY(true) });
    harness.fake.clearCalls();
    // Act
    await harness.click(REPOSITORY_FOLD);
    // Assert
    expect(askedFold()).toEqual({ section: "space", space: "lead-repo-1", fold: "expand" });
  });

  it("folds the space at once, ahead of the daemon's push", async () => {
    // Arrange
    await withRoster({ repositorySections: SELECTED_REPOSITORY(false) });
    // Act
    await harness.click(REPOSITORY_FOLD);
    // Assert
    expect(harness.$(REPOSITORY_FOLD)?.dataset.folded).toBe("true");
  });

  it("draws the fold the daemon pushes", async () => {
    // Arrange
    await withRoster({});
    // Act
    harness.fake.setRoster(roster({ repositorySections: SELECTED_REPOSITORY(true) }));
    await harness.settle();
    // Assert
    expect(harness.$(REPOSITORY_FOLD)?.dataset.folded).toBe("true");
  });

  it("draws the header selected while its lead is the selection", async () => {
    // Arrange / Act
    await withRoster({ repositorySections: SELECTED_REPOSITORY(false) });
    // Assert
    expect(harness.$(REPOSITORY_FOLD)?.dataset.current).toBe("true");
  });
});

/** The section heading's title: the shown section's own header, which drops the section menu. */
const SECTION_TITLE = ".sb-pane > .repo > .repo-head [data-section-title]";

describe("the section heading (owner ruling A6)", () => {
  it("names the Open section while the daemon shows it, and never folds", async () => {
    // Arrange / Act
    await withRoster({});
    // Assert
    expect([harness.$(SECTION_TITLE)?.querySelector(".sb-label")?.textContent, harness.$(".sb-pane .open-section > .repo-head[data-section-fold]")]).toEqual([
      "Open",
      null,
    ]);
  });

  it("asks the daemon to show the section picked from its menu", async () => {
    // Arrange
    await withRoster({});
    harness.fake.clearCalls();
    // Act
    await harness.click(SECTION_TITLE);
    await harness.click('.sb-pane [data-section-option="recentlyMerged"]');
    // Assert
    const [request] = harness.fake.calls<UpdateSidebarViewRequest>("updateSidebarView");
    expect(request?.change.case === "showSection" ? request.change.value.section?.section.case : request?.change.case).toBe("recentlyMerged");
  });

  it("draws the section the daemon pushes as shown, in place of the Open section", async () => {
    // Arrange
    await withRoster({});
    // Act
    harness.fake.setRoster(roster({ shown: "recentlyMerged" }));
    await harness.settle();
    // Assert
    expect([harness.$(".sb-pane > .open-section"), harness.$(SECTION_TITLE)?.querySelector(".sb-label")?.textContent]).toEqual([
      null,
      "Recently Merged",
    ]);
  });
});

describe.each(ROSTER_STATUS_ARMS)("a %s row", (status) => {
  it("carries its status arm", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ status })] });
    // Assert
    expect(harness.$(`[data-roster-row="${WORKSPACE_ID}"]`)?.dataset.arm).toBe(status);
  });

  it("paints the color the vocabulary assigns", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ status })] });
    // Assert
    const expected = rosterStatusColor(status);
    const drawn = harness.$(`[data-roster-row="${WORKSPACE_ID}"]`)?.className ?? "";
    expect(drawn).toContain(`tone-${expected}`);
  });
});

describe.each(ROSTER_MERGE_ARMS)("the %s merge arm", (status) => {
  it("draws the glyph the vocabulary names", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ status })] });
    // Assert
    expect(
      harness.$(`[data-roster-row="${WORKSPACE_ID}"] [data-glyph]`)?.dataset.glyph,
    ).toBe(mergeGlyph(status));
  });
});

describe("row decoration", () => {
  it("draws the served name verbatim", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ name: "the suite" })] });
    // Assert
    expect(harness.$(`[data-roster-row="${WORKSPACE_ID}"]`)?.textContent).toContain("the suite");
  });

  it("marks the current row", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ current: true })] });
    // Assert
    expect(harness.$(`[data-roster-row="${WORKSPACE_ID}"]`)?.dataset.current).toBe("true");
  });

  it("draws the priority icon before the name", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ priority: "p1" })] });
    // Assert
    const icon = harness.$(`[data-roster-row="${WORKSPACE_ID}"] .name-prefix [data-priority]`);
    expect(icon?.getAttribute("data-priority")).toBe("p1");
    expect(icon?.parentElement?.nextElementSibling?.classList.contains("name")).toBe(true);
  });

  it("draws no priority icon when none is served", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({})] });
    // Assert
    expect(harness.$(`[data-roster-row="${WORKSPACE_ID}"] [data-priority]`)).toBeNull();
  });

  it("draws the detail branch verbatim", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ detail: true })] });
    // Assert
    expect(harness.$(`[data-roster-row="${WORKSPACE_ID}"]`)?.textContent).toContain(
      "overhaul/webapp-integration-suite",
    );
  });

  it("omits the detail lines when the row carries none", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ detail: false })] });
    // Assert
    expect(harness.$(`[data-roster-row="${WORKSPACE_ID}"] [data-detail]`)).toBeNull();
  });

  it("does not mark an open row finished", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ finished: false })] });
    // Assert
    expect(harness.$(`[data-roster-row="${WORKSPACE_ID}"]`)?.dataset.finished).toBeUndefined();
  });

  it("marks a finished row finished", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ finished: true })] });
    // Assert
    expect(harness.$(`[data-roster-row="${WORKSPACE_ID}"]`)?.dataset.finished).toBe("true");
  });

  it("nests a child row inside its parent", async () => {
    // Arrange / Act
    await withRoster({
      rows: [rosterRow({ id: "ws-parent", children: [rosterRow({ id: "ws-child" })] })],
    });
    // Assert
    expect(
      harness.$('[data-roster-row="ws-parent"]')?.contains(harness.$('[data-roster-row="ws-child"]')),
    ).toBe(true);
  });

  it("draws the Recently Merged heading's today count on the heading alone", async () => {
    // Arrange / Act
    await withRoster({ shown: "recentlyMerged" });
    // Assert
    expect([
      harness.$(".sb-pane .merged-section > .repo-head .sb-today-count")?.textContent,
      harness.$(".sb-pane .merged-group-head .sb-today-count"),
    ]).toEqual([expect.stringMatching(/^\(\d+ today, last .+ ago\)$/), null]);
  });

  it("draws a merged row in the Recently Merged section shown, its page fetched for its repository", async () => {
    // Arrange / Act
    await withRoster({ shown: "recentlyMerged" });
    // Assert
    const [asked] = harness.fake.calls<ListMergedWorkspacesRequest>("listMergedWorkspaces");
    expect([harness.$('[data-roster-row="ws-merged"]') !== null, asked?.repository?.id, asked?.page]).toEqual([true, "repo-1", 0]);
  });

  it("fetches no merged row while Recently Merged is not the section shown", async () => {
    // Arrange / Act
    await withRoster({});
    // Assert
    expect([harness.$('[data-roster-row="ws-merged"]'), harness.fake.calls("listMergedWorkspaces").length]).toEqual([null, 0]);
  });

  it("draws a merged row inside its repository's group", async () => {
    // Arrange / Act
    await withRoster({ shown: "recentlyMerged" });
    // Assert
    const group = harness.$('.sb-pane .merged-group [data-roster-row="ws-merged"]')?.closest(".merged-group");
    expect(group?.querySelector(".merged-group-head > .sb-label")?.textContent).toBe("doom");
  });

  it("draws a repository's group open in the Recently Merged band", async () => {
    // Arrange / Act
    await withRoster({ shown: "recentlyMerged" });
    // Assert
    const band = harness.$(".sb-pane .merged-section");
    expect([band?.hidden, band?.querySelector<HTMLElement>(".merged-group")?.classList.contains("folded")]).toEqual([false, false]);
  });
});

describe("the when column", () => {
  const whenOf = (): HTMLElement | null => harness.$(`[data-roster-row="${WORKSPACE_ID}"] [data-when]`);

  it("draws 0s from the no_turn_running arm", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ when: "noTurnRunning" })] });
    // Assert
    expect([whenOf()?.dataset.when, whenOf()?.textContent]).toEqual(["noTurnRunning", "0s"]);
  });

  it("draws the running turn's elapsed time from the turn_running arm", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ when: "turnRunning", whenAtMs: 0n })] });
    // Assert
    expect(whenOf()?.dataset.when).toBe("turnRunning");
  });

  it("draws a relative age from the merged arm", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ when: "merged", whenAtMs: 0n })] });
    // Assert
    expect(whenOf()?.dataset.when).toBe("merged");
  });

  it("counts a running turn up as time passes", async () => {
    // Arrange
    await withRoster({ rows: [rosterRow({ when: "turnRunning", whenAtMs: 0n })] });
    const before = whenOf()?.textContent;
    // Act
    await harness.tick(120_000);
    // Assert
    expect(whenOf()?.textContent).not.toBe(before);
  });
});

describe("the attention blink cadence", () => {
  /** Whether the marker currently reads as lit. */
  const lit = (): boolean =>
    harness.$(`[data-roster-row="${WORKSPACE_ID}"] [data-attention]`)?.dataset.blink === "on";

  it("draws the attention marker when the marker is present", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ attention: true })] });
    // Assert
    expect(harness.$(`[data-roster-row="${WORKSPACE_ID}"] [data-attention]`)).not.toBeNull();
  });

  it("draws no attention marker when it is absent", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ attention: false })] });
    // Assert
    expect(harness.$(`[data-roster-row="${WORKSPACE_ID}"] [data-attention]`)).toBeNull();
  });

  it("starts lit", async () => {
    // Arrange / Act
    await withRoster({ rows: [rosterRow({ attention: true })] });
    // Assert
    expect(lit()).toBe(true);
  });

  it("goes dark after the first 500 ms", async () => {
    // Arrange
    await withRoster({ rows: [rosterRow({ attention: true })] });
    // Act
    await harness.tick(500);
    // Assert
    expect(lit()).toBe(false);
  });

  it("lights again for the second blink", async () => {
    // Arrange
    await withRoster({ rows: [rosterRow({ attention: true })] });
    // Act
    await harness.tick(1_000);
    // Assert
    expect(lit()).toBe(true);
  });

  it("goes dark again ending the second blink", async () => {
    // Arrange
    await withRoster({ rows: [rosterRow({ attention: true })] });
    // Act
    await harness.tick(1_500);
    // Assert
    expect(lit()).toBe(false);
  });

  it("settles steady after exactly two blinks", async () => {
    // Arrange
    await withRoster({ rows: [rosterRow({ attention: true })] });
    // Act
    await harness.tick(2_000);
    // Assert
    expect(lit()).toBe(true);
  });

  it("stays steady rather than blinking a third time", async () => {
    // Arrange
    await withRoster({ rows: [rosterRow({ attention: true })] });
    await harness.tick(2_000);
    // Act
    await harness.tick(500);
    // Assert
    expect(lit()).toBe(true);
  });
});

describe("selecting a workspace", () => {
  it("calls SelectInEditor on a row click", async () => {
    // Arrange
    await withRoster({ rows: [rosterRow({ id: "ws-other" })] });
    // Act
    await harness.click('[data-roster-row="ws-other"] [data-select]');
    // Assert
    expect(harness.fake.calls("selectInEditor")).toHaveLength(1);
  });

  it("echoes the row's own WorkspaceRef", async () => {
    // Arrange
    await withRoster({ rows: [rosterRow({ id: "ws-other" })] });
    // Act
    await harness.click('[data-roster-row="ws-other"] [data-select]');
    // Assert
    const [request] = harness.fake.calls<{ workspace?: { id: string } }>("selectInEditor");
    expect(request.workspace?.id).toBe("ws-other");
  });

  it("makes no other call for a cross-workspace click", async () => {
    // Arrange: R8 — SelectInEditor and nothing else.
    await withRoster({ rows: [rosterRow({ id: "ws-other" })] });
    harness.fake.clearCalls();
    // Act
    await harness.click('[data-roster-row="ws-other"] [data-select]');
    // Assert
    expect(harness.fake.log().map((c) => c.rpc)).toEqual(["selectInEditor"]);
  });
});

/** Each workspace verb, the control that sends it, and the rpc it must call. */
const WORKSPACE_VERBS = [
  { verb: "open", control: '[data-verb="open"]', rpc: "openWorkspace" as const },
  { verb: "finish delivered", control: '[data-verb="finish"][data-outcome="delivered"]', rpc: "finishWorkspace" as const },
  { verb: "finish abandoned", control: '[data-verb="finish"][data-outcome="abandoned"]', rpc: "finishWorkspace" as const },
  { verb: "kill", control: '[data-verb="kill"]', rpc: "killWorkspace" as const },
  { verb: "land", control: '[data-verb="land"]', rpc: "finishWorkspace" as const },
  { verb: "restart", control: '[data-verb="restart"]', rpc: "restartWorkspace" as const },
  { verb: "priority", control: '[data-verb="priority"]', rpc: "setWorkspacePriority" as const },
];

describe.each(WORKSPACE_VERBS)("the $verb verb", ({ control, rpc }) => {
  it("calls its own rpc", async () => {
    // Arrange
    await withRoster({ rows: [rosterRow({ id: "ws-target" })] });
    // Act
    await harness.click(`[data-roster-row="ws-target"] ${control}`);
    // Assert
    expect(harness.fake.calls(rpc)).toHaveLength(1);
  });

  it("echoes the row's own WorkspaceRef", async () => {
    // Arrange
    await withRoster({ rows: [rosterRow({ id: "ws-target" })] });
    // Act
    await harness.click(`[data-roster-row="ws-target"] ${control}`);
    // Assert
    const [request] = harness.fake.calls<{ workspace?: { id: string } }>(rpc);
    expect(request.workspace?.id).toBe("ws-target");
  });
});

describe("the land verb's ask", () => {
  it("asks as the user at the back of the queue", async () => {
    // Arrange
    await withRoster({ rows: [rosterRow({ id: "ws-target" })] });
    // Act
    await harness.click('[data-roster-row="ws-target"] [data-verb="land"]');
    // Assert
    const [request] = harness.fake.calls<FinishWorkspaceRequest>("finishWorkspace");
    expect(request.requester?.asker.case).toBe("user");
    expect(request.outcome.case === "land" ? request.outcome.value.placement?.place.case : request.outcome.case).toBe("back");
  });
});

describe("the finish verb's ask", () => {
  it.each(["delivered", "abandoned"] as const)("sends the %s outcome without standing", async (outcome) => {
    // Arrange
    await withRoster({ rows: [rosterRow({ id: "ws-target" })] });
    // Act
    await harness.click(`[data-roster-row="ws-target"] [data-verb="finish"][data-outcome="${outcome}"]`);
    // Assert
    const [request] = harness.fake.calls<FinishWorkspaceRequest>("finishWorkspace");
    expect([request.requester?.asker.case, request.outcome.case, request.outcome.value]).toMatchObject(["user", outcome, { stand: false }]);
  });
});

describe("row omission", () => {
  it("drops a row the next push omits rather than waiting for a deletion event", async () => {
    // Arrange
    await withRoster({ rows: [rosterRow({ id: "ws-a" }), rosterRow({ id: "ws-b" })] });
    // Act
    harness.fake.setRoster(roster({ rows: [rosterRow({ id: "ws-a" })] }));
    await harness.settle();
    // Assert
    expect(harness.$('[data-roster-row="ws-b"]')).toBeNull();
  });
});

// ---------------------------------------------------------------------------
// THE RESTART IS ONE IMMEDIATE MODE
//
// `RestartWorkspace` — one rpc, one mode, one menu item.
// ---------------------------------------------------------------------------

describe("the restart", () => {
  it("calls RestartWorkspace", async () => {
    // Arrange
    await withRoster({ rows: [rosterRow({ id: "ws-target" })] });
    // Act
    await harness.click('[data-roster-row="ws-target"] [data-verb="restart"]');
    // Assert
    expect(harness.fake.calls("restartWorkspace")).toHaveLength(1);
  });

  it("echoes the row's own WorkspaceRef", async () => {
    // Arrange
    await withRoster({ rows: [rosterRow({ id: "ws-target" })] });
    // Act
    await harness.click('[data-roster-row="ws-target"] [data-verb="restart"]');
    // Assert
    const [request] = harness.fake.calls<{ workspace?: { id: string } }>("restartWorkspace");
    expect(request.workspace?.id).toBe("ws-target");
  });
});

// ---------------------------------------------------------------------------
// THE PREFERENCES A PAGE ONCE STORED ARE RETIRED
//
// The view is the daemon's now (owner rulings, 2026-10-06). A page that still
// carries what it once stored in `localStorage` draws the daemon's view and
// drops what it stored; nothing is migrated.
// ---------------------------------------------------------------------------

describe("the preferences a page once stored", () => {
  // A FRESH MOUNT PER CASE: the subject is what the page's own boot reads
  // from storage, which a mount booted before the case has already read.
  afterEach(() => {
    vi.restoreAllMocks();
    window.localStorage.removeItem(PREFS_KEY);
  });

  it("are dropped from storage", async () => {
    // Arrange
    window.localStorage.setItem(PREFS_KEY, JSON.stringify({ grouping: "task", folded: { "task:task-1": true } }));
    // Act
    await withFreshRoster({});
    // Assert
    expect(window.localStorage.getItem(PREFS_KEY)).toBeNull();
  });

  it("still let the rail draw when reading storage throws", async () => {
    // Arrange
    vi.spyOn(window.localStorage, "getItem").mockImplementation(() => {
      throw new Error("site data is disabled");
    });
    // Act
    await withFreshRoster({});
    // Assert
    expect(harness.$(`[data-roster-row="${WORKSPACE_ID}"]`)).not.toBeNull();
  });
});

/**
 * THE WIRE'S ORDER IS THE ORDER. The daemon resolved the roster's ordering —
 * priority, recency, whatever it weighed — so the client sorts nothing. A
 * client that re-sorted alphabetically would look tidy and be wrong.
 */
describe("roster ordering", () => {
  it("draws the rows in the order the wire carried them", async () => {
    // Arrange / Act: deliberately neither alphabetical nor priority order.
    await withRoster({
      rows: [
        rosterRow({ id: "ws-zeta", name: "zeta" }),
        rosterRow({ id: "ws-alpha", name: "alpha", priority: "p1" }),
        rosterRow({ id: "ws-mid", name: "mid" }),
      ],
    });
    // Assert
    expect(
      harness
        .$$('.sb-pane [data-roster-row]')
        .map((el) => el.dataset.rosterRow),
    ).toEqual(["ws-zeta", "ws-alpha", "ws-mid"]);
  });

  it("draws the sections in the order the wire carried them", async () => {
    // Arrange / Act
    await withRoster({
      repositorySections: [
        { repositoryId: "repo-z", label: "zulu", rows: [rosterRow({ id: "ws-z" })] },
        { repositoryId: "repo-a", label: "alpha", rows: [rosterRow({ id: "ws-a" })] },
      ],
    });
    // Assert
    // The open workspaces section, the one shown, heads the pane alone (an
    // empty Merge Queue is left out).
    expect(harness.texts('.sb-pane .repo-head .sb-label')).toEqual(["Open", "zulu", "alpha"]);
  });

  it("keeps a later section's rows after an earlier section's", async () => {
    // Arrange / Act
    await withRoster({
      repositorySections: [
        { repositoryId: "repo-z", label: "zulu", rows: [rosterRow({ id: "ws-z" })] },
        { repositoryId: "repo-a", label: "alpha", rows: [rosterRow({ id: "ws-a" })] },
      ],
    });
    // Assert
    expect(
      harness
        .$$('.sb-pane [data-roster-row]')
        .map((el) => el.dataset.rosterRow),
    ).toEqual(["ws-z", "ws-a"]);
  });
});

/**
 * `WorkspaceRoster.current` IS NOT A JOIN KEY. The highlight is drawn from the
 * ROW's own `RosterRowCurrent.current`, so an unset roster-level pointer is a
 * legitimate state (nothing is current) rather than a malformed view or a
 * reason to compare ids client-side.
 */
describe("a roster with no current workspace", () => {
  it("highlights no row", async () => {
    // Arrange / Act
    await withRoster({ currentUnset: true, rows: [rosterRow({ id: "ws-1", current: false })] });
    // Assert
    expect(harness.$$('[data-roster-row][data-current="true"]')).toEqual([]);
  });

  it("draws the roster rather than refusing it", async () => {
    // Arrange / Act
    await withRoster({ currentUnset: true, rows: [rosterRow({ id: "ws-1", current: false })] });
    // Assert
    expect(harness.$('[data-roster-row="ws-1"]')).not.toBeNull();
  });

  it("reports no malformed view", async () => {
    // Arrange / Act
    await withRoster({ currentUnset: true, rows: [rosterRow({ id: "ws-1", current: false })] });
    // Assert
    expect(harness.failureArms()).toEqual([]);
  });

  it("still highlights the row whose own flag says it is current", async () => {
    // Arrange / Act: the row's flag is the fact, with no pointer above it.
    await withRoster({ currentUnset: true, rows: [rosterRow({ id: "ws-1", current: true })] });
    // Assert
    expect(harness.$('[data-roster-row="ws-1"]')?.dataset.current).toBe("true");
  });
});
