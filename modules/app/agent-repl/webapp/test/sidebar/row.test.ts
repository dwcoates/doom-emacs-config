// @vitest-environment jsdom
import { FOLDED_CLASS } from "../../src/sidebar/folded-class.js";
import { createDeploysFold, DEPLOYS_GROUP_CLASS, DEPLOYS_REPOSITORY_ATTRIBUTE, DEPLOYS_SECTION_ATTRIBUTE } from "../../src/sidebar/deploys-fold.js";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { captureLogRecords, forwardedRecord, type LogCapture } from "../log-capture.js";
import { create, type MessageInitShape } from "@bufbuild/protobuf";
import { OpenWorkspaceResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_open_workspace_pb";
import { SelectInEditorResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_select_in_editor_pb";
import { SetWorkspaceBackloggedResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_set_workspace_backlogged_pb";
import { UpdateSidebarViewResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_sidebar_view_pb";
import {
  RosterBacklogRowSchema,
  RosterMergedRowSchema,
  RosterOpenRowChildrenCollapsedSchema,
  RosterOpenRowRepositoryBlockSchema,
  RosterOpenRowRepositoryDividerSchema,
  RosterRowSchema,
  type RosterOpenRow,
  type RosterRowWhenSchema,
} from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { spaceRow, withCover, withRepositoryBlocks } from "../roster-families.js";
import { liveElapsedClock, liveElapsedReading } from "../../src/elapsed-clock.js";
import { MalformedView } from "../../src/rpc/malformed.js";
import { drawNamePrefix } from "../../src/name-prefix.js";
import { rosterStatusColor, toneClass } from "../../src/vocab.js";
import { HOVER_CLOSE_GRACE_MS, HOVER_OPEN_DELAY_MS } from "../../src/sidebar/row-hover.js";
import {
  REOPEN_RETURN,
  REVERT_RETURN,
  SHOW_RETURN,
  drawReturnChoices,
  drawRosterRow,
  returnToOpen,
  rowReturns,
  type RowReturn,
  appendRowKids,
  KIDS_CLASS,
  kidsBoxOf,
  drawRosterRowOneShot,
  drawRosterRowMergePaused,
  drawRosterRowMergeTurn,
  mergedToday,
  drawRosterRowWhen,
  placeOpenRowDetails,
  placeRowDetail,
  paintRowDetail,
  toggleRowMenu,
  drawRosterFamily,
  DIVIDER_MAIN_WORKSPACE_ATTRIBUTE,
  REPOSITORY_BLOCK_ATTRIBUTE,
  REPOSITORY_BLOCK_CLASS,
  COVERED_ROW_CLASS,
  DRAWN_IF_COVERED_ATTRIBUTE,
  SURFACED_ROW_CLASS,
  REPOSITORY_DIVIDER_CLASS,
  drawRosterOpenRowRepositoryBlock,
  drawRosterOpenRowRepositoryDivider,
  CURRENT_ATTRIBUTE,
  CURRENT_CLASS,
  drawnHighlight,
  paintCurrent,
  selectOrFold,
  swallowMarkClick,
} from "../../src/sidebar/row.js";
import { noteSelectRoute } from "../../src/sidebar/select-workspace.js";
import { REVEAL_MARGIN_PX } from "../../src/topbar/clamp.js";
import { drawStatusMark } from "../../src/status-mark.js";
import { contextFigureColor } from "../../src/topbar/context-chip.js";
import { GLYPH_IMAGES, NO_MARKERS, type RosterStatusCase } from "../../src/sidebar/tones.js";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { GetWorkspaceMemoryResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_get_workspace_memory_pb";
import {
  NOW,
  appContext,
  fakeTicker,
  fakeTimers,
  row,
  sidebarContext,
  startOfToday,
  startOfTomorrow,
  openRow,
} from "./harness.js";
import { createSidebarView } from "../../src/sidebar/view.js";
import { SELECTION_NUMBER_RISE, SELECTION_NUMBER_RISE_MS, createSelectionFade } from "../../src/sidebar/selection-fade.js";
import { cascadedValue, inRail } from "../stylesheet.js";
import { lineOf, moreOf } from "./row-parts.js";
import { boxRect } from "../dom-rect.js";
import { createLogger } from "../../src/log.js";

/** The click a backlogged row states (frontend.v1.RosterRowClick.show). */
const SHOW_CLICK = { click: { case: "show", value: {} } } as const;
/** The click a finished row that never merged states: reopen, with nothing to revert. */
const REOPEN_CLICK = { click: { case: "reopen", value: {} } } as const;
/** The click a merged row states: reopen, offering to revert the merge. */
const REVERT_CLICK = { click: { case: "reopen", value: { revert: {} } } } as const;

const log = createLogger("webapp.test.sidebar.row");

/** The markup the DOM holds once glyph NAME's shared picture is drawn into a mark. */
function drawnPicture(name: string): string {
  const host = document.createElement("span");
  host.innerHTML = GLYPH_IMAGES[name] ?? "";
  return host.innerHTML;
}

const SELECT_OK = create(SelectInEditorResponseSchema, {
  result: { case: "success", value: { route: { case: "relayed", value: {} } } },
});

/** This row's own detail panel. */
const panelOf = (drawn: HTMLElement): HTMLElement =>
  drawn.querySelector(":scope > .detail") as HTMLElement;

/** The row's name. */
const nameOf = (drawn: HTMLElement): HTMLElement => lineOf(drawn).querySelector(".name") as HTMLElement;

/** The status dot. */
const dotOf = (drawn: HTMLElement): HTMLElement =>
  lineOf(drawn).querySelector(".st") as HTMLElement;

/** Rest the pointer on the row's line, every row's trigger for the panel (owner request, 2026-10-31), for the open delay. */
function hoverIn(drawn: HTMLElement): void {
  lineOf(drawn).dispatchEvent(new MouseEvent("mouseenter"));
  vi.advanceTimersByTime(HOVER_OPEN_DELAY_MS);
}

/** The row's duration field, which opens the panel at once (owner request, 2026-10-31). */
const durationOf = (drawn: HTMLElement): HTMLElement =>
  lineOf(drawn).querySelector(":scope > [data-when]") as HTMLElement;

/** Bring the pointer onto the row's duration, by way of its line. */
function hoverDuration(drawn: HTMLElement): void {
  lineOf(drawn).dispatchEvent(new MouseEvent("mouseenter"));
  durationOf(drawn).dispatchEvent(new MouseEvent("mouseenter"));
}

/** Bring the pointer onto the row's "⋯", by way of its line. */
function hoverMore(drawn: HTMLElement): void {
  lineOf(drawn).dispatchEvent(new MouseEvent("mouseenter"));
  moreOf(drawn).dispatchEvent(new MouseEvent("mouseenter"));
}

function hoverOut(drawn: HTMLElement): void {
  lineOf(drawn).dispatchEvent(new MouseEvent("mouseleave"));
}

async function click(control: Element): Promise<void> {
  (control as HTMLElement).dispatchEvent(new MouseEvent("click", { bubbles: true }));
  await new Promise((resolve) => globalThis.setTimeout(resolve, 0));
}

/** A divider's main-workspace selection a test never clicks. */
const selectsNothing = (): void => undefined;

describe("the row's identity and hooks", () => {
  it("is addressed by the workspace id the daemon minted", () => {
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    expect(drawn.getAttribute("data-roster-row")).toBe("ws-1");
  });

  it("states its status arm", () => {
    const drawn = drawRosterRow(
      row({ id: "ws-1", status: { case: "thinking", value: {} } }),
      sidebarContext(),
      "R",
    );
    expect(drawn.getAttribute("data-arm")).toBe("thinking");
  });

  it("draws the display name", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", name: "the rail" }), sidebarContext(), "R");
    expect(drawn.querySelector(".name")?.textContent).toBe("the rail");
  });

  it("draws the emoji-ack glyph in the name's prefix, the name's text the slug alone", () => {
    // Act
    const u = row({ id: "ws-1", name: "acked", glyph: "👍" });
    const drawn = drawRosterRow(u, sidebarContext(), "R");

    // Assert
    const prefix = drawn.querySelector(":scope > .row > .name-prefix");
    expect([prefix?.outerHTML, prefix?.nextElementSibling?.classList.contains("name"), drawn.querySelector(".name")?.textContent]).toEqual([
      drawNamePrefix(u.name?.prefix, "R.name.prefix")?.outerHTML,
      true,
      "acked",
    ]);
  });

  it("draws the priority icon, then the emoji-ack glyph, when the name wears both", () => {
    // Act
    const drawn = drawRosterRow(row({ id: "ws-1", name: "acked", priority: "p1", glyph: "👍" }), sidebarContext(), "R");

    // Assert
    const marks = [...(drawn.querySelector(".name-prefix")?.children ?? [])].map((mark) => mark.className);
    expect(marks).toEqual(["name-priority", "name-emoji-ack"]);
  });

  it("draws no glyph for a name that wears none", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", name: "plain" }), sidebarContext(), "R");
    expect(drawn.querySelector(".name-emoji-ack")).toBeNull();
  });

  it("offers exactly one SelectInEditor click target", () => {
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    expect(drawn.querySelectorAll(":scope > [data-select]").length).toBe(1);
  });
});


describe("the breathing name", () => {
  const drawArm = (arm: RosterStatusCase, click?: MessageInitShape<typeof RosterRowSchema>["click"]): HTMLElement =>
    drawRosterRow(
      row({ id: "ws-1", status: { case: arm, value: {} } as MessageInitShape<typeof RosterRowSchema>["status"], click }),
      sidebarContext(),
      "R",
    );

  it("breathes the name while a turn is in flight", () => {
    expect(nameOf(drawArm("thinking")).classList.contains("breathes")).toBe(true);
  });

  it("breathes the name while the merge queue is on this run", () => {
    expect(nameOf(drawArm("merging")).classList.contains("breathes")).toBe(true);
  });

  it.each(["permission", "question", "waiting", "mergeQueued", "coldGate"] as const)("holds a %s name still", (arm) => {
    expect(nameOf(drawArm(arm)).classList.contains("breathes")).toBe(false);
  });

  it("breathes the name of a working one-shot", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "thinking", value: {} }, oneShot: true }), sidebarContext(), "R");
    expect(nameOf(drawn).classList.contains("breathes")).toBe(true);
  });

  it.each([
    { name: "a backlogged row", click: SHOW_CLICK },
    { name: "a merged row", click: REVERT_CLICK },
  ])("breathes the name of $name as any other", ({ click }) => {
    expect(nameOf(drawArm("thinking", click)).classList.contains("breathes")).toBe(true);
  });

  it("never breathes the mark of a breathing row", () => {
    expect(dotOf(drawArm("thinking")).classList.contains("breathes")).toBe(false);
  });

  // THE LOOPS RUN ON THE COMPOSITOR (2026-11-16): the breath crossfades
  // copies of the name in its ink box (name-ink.ts).
  it("draws a breathing name's ink box with the name's text, hidden from the accessibility tree", () => {
    // Arrange / Act
    const ink = nameOf(drawArm("thinking")).querySelector(":scope > .name-ink");

    // Assert
    expect([ink?.getAttribute("data-name"), ink?.getAttribute("aria-hidden")]).toEqual(["ws-1", "true"]);
  });

  it("keeps a breathing name's text the name alone", () => {
    // Arrange / Act
    const name = nameOf(drawArm("thinking"));

    // Assert
    expect(name.textContent).toBe("ws-1");
  });

  it("draws no ink box on a still name", () => {
    // Arrange / Act
    const name = nameOf(drawArm("waiting"));

    // Assert
    expect(name.querySelector(".name-ink")).toBeNull();
  });
});

describe("the highlight and the receded styling", () => {
  it("highlights the row the RESOLVER called current", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", current: true }), sidebarContext(), "R");
    expect(drawn.getAttribute("data-current")).toBe("true");
  });

  it("does not highlight a row the resolver left uncurrent", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", current: false }), sidebarContext(), "R");
    expect(drawn.hasAttribute("data-current")).toBe(false);
  });

  it.each([
    { name: "highlights the shown row the resolver has not named current yet", id: "ws-2", current: false, want: true },
    { name: "does not highlight the resolver's current row while another is shown", id: "ws-1", current: true, want: false },
  ])("$name", ({ id, current, want }) => {
    // Arrange
    const sc = { ...sidebarContext(), shownAhead: () => "ws-2" };

    // Act
    const drawn = drawRosterRow(row({ id, current }), sc, "R");

    // Assert
    expect([drawn.hasAttribute("data-current"), drawn.classList.contains("current")]).toEqual([want, want]);
  });

  it("paints the current row's tint through the cascade", () => {
    // Arrange
    const ws = drawRosterRow(row({ id: "ws-1", current: true }), sidebarContext(), "R");
    // Act
    const background = inRail(ws, () => cascadedValue(ws.querySelector(".row")!, "background-color"));
    // Assert
    expect(background).toBe("var(--row-highlight-tint)");
  });

  it("recedes a finished workspace", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", finished: true }), sidebarContext(), "R");
    expect(drawn.getAttribute("data-finished")).toBe("true");
  });

  it("leaves an open workspace unreceded", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", finished: false }), sidebarContext(), "R");
    expect(drawn.hasAttribute("data-finished")).toBe(false);
  });
});

describe("the attention marker", () => {
  it("marks the row when the daemon set it", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", attention: true }), sidebarContext(), "R");
    expect(drawn.hasAttribute("data-attention")).toBe(true);
  });

  it("draws no marker when it is absent", () => {
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    expect(drawn.querySelector(".sb-attn")).toBeNull();
  });

  it("starts the blink lit, on the cadence the message specifies", () => {
    const sc = sidebarContext();
    const drawn = drawRosterRow(row({ id: "ws-1", attention: true }), sc, "R");
    // The MARKER blinks, not the row: `data-blink` is painted on the element
    // the hook contract points at, `[data-roster-row] [data-attention]`.
    expect(drawn.querySelector(".sb-attn")?.getAttribute("data-blink")).toBe("on");
  });
});

describe("the name's prefix", () => {
  it("draws the priority icon immediately before the name", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", priority: "p05" }), sidebarContext(), "R");
    const prefix = drawn.querySelector(".row > .name-prefix");
    expect(prefix?.querySelector("img[data-priority='p05']")).not.toBeNull();
    expect(prefix?.nextElementSibling?.classList.contains("name")).toBe(true);
  });

  it("draws the prefix through the one shared drawer", () => {
    const u = row({ id: "ws-1", priority: "p1" });
    const drawn = drawRosterRow(u, sidebarContext(), "R");
    const shared = drawNamePrefix(u.name?.prefix, "R.name.prefix");
    expect(drawn.querySelector(".name-prefix")?.outerHTML).toBe(shared?.outerHTML);
  });

  it("keeps the icon out of the name's own text", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", name: "topic", priority: "p2" }), sidebarContext(), "R");
    expect(drawn.querySelector(".name")?.textContent).toBe("topic");
  });

  it("draws no prefix for an unprioritized workspace", () => {
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    expect(drawn.querySelector(".name-prefix")).toBeNull();
  });
});

describe("the when-column", () => {
  it("reads 0s with no turn running", () => {
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    expect([drawn.querySelector(".when")?.getAttribute("data-when"), drawn.querySelector(".when")?.textContent]).toEqual([
      "noTurnRunning",
      "0s",
    ]);
  });

  it("counts from the durable last turn end with no turn running", () => {
    // Arrange: the turn ended three days before the page loaded.
    const ticker = fakeTicker();
    const sc = sidebarContext(appContext({}, ticker));
    const endedMs = NOW - 3 * 24 * 3_600_000;
    const drawn = drawRosterRow(
      row({ id: "ws-1", when: { case: "noTurnRunning", value: { lastTurnEndedAtMs: BigInt(endedMs) } } }),
      sc,
      "R",
    );
    const text = () => drawn.querySelector(".when")?.textContent;
    const before = text();
    // Act
    ticker.tick(NOW + 60_000);
    // Assert
    expect([drawn.querySelector(".when")?.getAttribute("data-when"), before, text()]).toEqual([
      "noTurnRunning",
      liveElapsedReading(endedMs, NOW),
      liveElapsedReading(endedMs, NOW + 60_000),
    ]);
  });

  it("never ticks with no turn running", () => {
    // Arrange
    const ticker = fakeTicker();
    const sc = sidebarContext(appContext({}, ticker));
    const drawn = drawRosterRow(row({ id: "ws-1" }), sc, "R");
    // Act
    ticker.tick(NOW + 120_000);
    // Assert
    expect([drawn.querySelector(".when")?.textContent, sc.disposers.length]).toEqual(["0s", 0]);
  });

  describe.each(["turnRunning", "syncMerging"] as const)("the counting arm %s", (arm) => {
    const counting = (startedMs: number): MessageInitShape<typeof RosterRowWhenSchema>["shown"] => ({
      case: arm,
      value: { startedAtMs: BigInt(startedMs) },
    });

    it("counts its elapsed time", () => {
      const drawn = drawRosterRow(row({ id: "ws-1", when: counting(NOW - 65_000) }), sidebarContext(), "R");
      expect([drawn.querySelector(".when")?.getAttribute("data-when"), drawn.querySelector(".when")?.textContent]).toEqual([
        arm,
        "1m 5s",
      ]);
    });

    it("ticks off the SHARED clock", () => {
      // Arrange
      const ticker = fakeTicker();
      const sc = sidebarContext(appContext({}, ticker));
      const drawn = drawRosterRow(row({ id: "ws-1", when: counting(NOW - 60_000) }), sc, "R");
      // Act
      ticker.tick(NOW + 120_000);
      // Assert
      expect(drawn.querySelector(".when")?.textContent).toBe("3m");
    });

    it("registers its tick as a teardown the next push runs", () => {
      const sc = sidebarContext(appContext({}, fakeTicker()));
      drawRosterRow(row({ id: "ws-1", when: counting(NOW) }), sc, "R");
      expect(sc.disposers.length).toBe(1);
    });

    it.each([0, 4_920, 65_432, 3_725_000])("reads exactly what the footer's turn clock reads %sms in", (elapsed) => {
      // Arrange: the strip's clock is a live elapsed clock from the same start.
      const ticker = fakeTicker();
      const started = NOW - elapsed;
      const strip = liveElapsedClock(ticker, "info-time", started);
      // Act
      const drawn = drawRosterRow(row({ id: "ws-1", when: counting(started) }), sidebarContext(appContext({}, ticker)), "R");
      ticker.tick(NOW + 7_300);
      // Assert
      expect(drawn.querySelector(".when")?.textContent).toBe(strip.textContent);
    });

    it("refuses a start no JS instant holds as a malformed view", () => {
      const bad = row({ id: "ws-1", when: counting(0) });
      (bad.when!.shown.value as { startedAtMs: bigint }).startedAtMs = BigInt(Number.MAX_SAFE_INTEGER) + 1n;
      expect(() => drawRosterRow(bad, sidebarContext(), "R")).toThrow(MalformedView);
    });
  });

  it("refuses an unset when-column as a malformed view", () => {
    const bad = row({ id: "ws-1" });
    bad.when!.shown = { case: undefined };
    expect(() => drawRosterRow(bad, sidebarContext(), "R")).toThrow(MalformedView);
  });

  // A MERGED ROW IS THE STANDARD ROW (A17): the bare duration.
  it.each([
    { name: "an hour ago as 1h", ageMs: 3_600_000, want: "1h" },
    { name: "34 seconds ago as 34s", ageMs: 34_000, want: "34s" },
  ])("draws a settled merge from $name", ({ ageMs, want }) => {
    const drawn = drawRosterRow(
      row({ id: "ws-1", when: { case: "merged", value: { atMs: BigInt(NOW - ageMs) } } }),
      sidebarContext(),
      "R",
    );
    expect(drawn.querySelector(".when")?.textContent).toBe(want);
  });

  it("draws a backlogged workspace's age from its hide", () => {
    const drawn = drawRosterRow(
      row({ id: "ws-1", when: { case: "backlogged", value: { atMs: BigInt(NOW - 120_000) } } }),
      sidebarContext(),
      "R",
    );
    expect([drawn.querySelector(".when")?.getAttribute("data-when"), drawn.querySelector(".when")?.textContent]).toEqual([
      "backlogged",
      "2m",
    ]);
  });

  // A BACKLOGGED ROW IS THE STANDARD ROW (A17): an incumbent daemon's cache
  // lapse is drawn nowhere, the column reading the hide's bare age.
  it.each([
    { name: "still to come", lapseMs: 754_000 },
    { name: "already come", lapseMs: -60_000 },
  ])("draws a backlogged workspace whose cache lapse is $name as its hide's age alone", ({ lapseMs }) => {
    const drawn = drawRosterRow(
      row({
        id: "ws-1",
        when: { case: "backlogged", value: { atMs: BigInt(NOW - 120_000), cache: { lapsesAtMs: BigInt(NOW + lapseMs) } } },
      }),
      sidebarContext(),
      "R",
    );
    const when = drawn.querySelector(".when") as HTMLElement;
    expect([when.textContent, when.style.color, when.hasAttribute("data-cache")]).toEqual(["2m", "", false]);
  });

  it.each([
    { name: "a row", finished: false },
    { name: "a receded row", finished: true },
  ])("takes $name's ⋯ off the line, in the duration's place", ({ finished }) => {
    // Arrange
    const drawn = drawRosterRow(row({ id: "ws-1", finished }), sidebarContext(), "R");
    // Act
    const position = inRail(drawn, () => cascadedValue(moreOf(drawn), "position"));
    // Assert
    expect(position).toBe("absolute");
  });

  it.each([
    { name: "a row", finished: false },
    { name: "a receded row", finished: true },
  ])("draws $name's ⋯ unseen at rest", ({ finished }) => {
    // Arrange
    const drawn = drawRosterRow(row({ id: "ws-1", finished }), sidebarContext(), "R");
    // Act
    const opacity = inRail(drawn, () => cascadedValue(moreOf(drawn), "opacity"));
    // Assert
    expect(opacity).toBe("0");
  });

  it("recedes a receded row's parts but its ⋯", () => {
    // Arrange
    const drawn = drawRosterRow(row({ id: "ws-1", finished: true }), sidebarContext(), "R");
    // Act
    const opacities = inRail(drawn, () => [
      cascadedValue(drawn.querySelector(":scope > .row > .name") as HTMLElement, "opacity"),
      cascadedValue(drawn.querySelector(":scope > .row > .when") as HTMLElement, "opacity"),
    ]);
    // Assert
    expect(opacities).toEqual(["var(--receded-opacity)", "var(--receded-opacity)"]);
  });
});

describe("the detail panel", () => {
  it("inks the workspace's short summary as the topbar's title is inked", () => {
    // Arrange
    const drawn = drawRosterRow(row({ id: "ws-1", detail: { summary: { text: "Fix the rail." } } }), sidebarContext(), "R");
    // Act
    const color = inRail(drawn, () => cascadedValue(drawn.querySelector(".detail .summary") as HTMLElement, "color"));
    // Assert
    expect(color).toBe("var(--tool-title)");
  });

  it("draws no details entry when no line it states is a detail", () => {
    const drawn = drawRosterRow(
      row({ id: "ws-1", detail: { branch: { name: "feat/rail" }, parentBranch: { name: "master" }, commits: { count: 2 } } }),
      sidebarContext(),
      "R",
    );
    expect(drawn.querySelector(".detail .detail-more")).toBeNull();
  });

  it("states the branch, from and commits lines in the panel itself", () => {
    const drawn = drawRosterRow(
      row({ id: "ws-1", detail: { branch: { name: "feat/rail" }, parentBranch: { name: "master" }, commits: { count: 2 } } }),
      sidebarContext(),
      "R",
    );
    const terms = [...drawn.querySelectorAll(".detail > dl > dt")].map((dt) => dt.textContent);
    expect(terms).toEqual(["branch", "from", "commits"]);
  });

  it("draws the branch when the line is present", () => {
    const drawn = drawRosterRow(
      row({ id: "ws-1", detail: { branch: { name: "feat/rail" } } }),
      sidebarContext(),
      "R",
    );
    expect(drawn.querySelector(".detail")?.textContent).toContain("feat/rail");
  });

  it("draws the parent branch when the line is present", () => {
    const drawn = drawRosterRow(
      row({ id: "ws-1", detail: { parentBranch: { name: "master" } } }),
      sidebarContext(),
      "R",
    );
    expect(drawn.querySelector(".detail")?.textContent).toContain("master");
  });

  it("draws the summary when the line is present", () => {
    const drawn = drawRosterRow(
      row({ id: "ws-1", detail: { summary: { text: "porting the rail" } } }),
      sidebarContext(),
      "R",
    );
    expect(drawn.querySelector(".detail .summary")?.textContent).toBe("porting the rail");
  });

  it.each([
    { name: "a count", count: 4, want: "4" },
    { name: "a zero count", count: 0, want: "0" },
  ])("draws the commit count when the line is present: $name", ({ count, want }) => {
    const drawn = drawRosterRow(row({ id: "ws-1", detail: { commits: { count } } }), sidebarContext(), "R");
    const terms = [...drawn.querySelectorAll(".detail dt")].map((dt) => dt.textContent);
    const values = [...drawn.querySelectorAll(".detail dd")].map((dd) => dd.textContent);
    expect([terms, values]).toEqual([["commits"], [want]]);
  });

  it("draws the commit count after the branch lines", () => {
    const drawn = drawRosterRow(
      row({ id: "ws-1", detail: { branch: { name: "feat/rail" }, parentBranch: { name: "master" }, commits: { count: 2 } } }),
      sidebarContext(),
      "R",
    );
    expect([...drawn.querySelectorAll(".detail dt")].map((dt) => dt.textContent)).toEqual(["branch", "from", "commits"]);
  });

  it("omits the commit count when the line is absent", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", detail: { branch: { name: "feat/rail" } } }), sidebarContext(), "R");
    expect([...drawn.querySelectorAll(".detail dt")].map((dt) => dt.textContent)).not.toContain("commits");
  });

  it("omits an absent line rather than drawing it blank", () => {
    const drawn = drawRosterRow(
      row({ id: "ws-1", detail: { branch: { name: "feat/rail" } } }),
      sidebarContext(),
      "R",
    );
    expect(drawn.querySelector(".detail .summary")).toBeNull();
  });

  it("draws no list at all when every line is absent", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", detail: {} }), sidebarContext(), "R");
    expect(drawn.querySelector(".detail dl")).toBeNull();
  });

  it("draws no children block when the workspace has no children", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", detail: { branch: { name: "feat/rail" } } }), sidebarContext(), "R");
    expect(drawn.querySelector(".detail .children")).toBeNull();
  });

  it("lists every child by name, in the wire's order", () => {
    const drawn = drawRosterRow(
      row({
        id: "ws-1",
        detail: {
          children: [
            { workspace: { id: "ws-a", dir: "/d/a" }, name: "alpha" },
            { workspace: { id: "ws-b", dir: "/d/b" }, name: "beta" },
          ],
        },
      }),
      sidebarContext(),
      "R",
    );
    const items = [...drawn.querySelectorAll(".detail .children li")];
    expect([
      drawn.querySelector(".detail .children-head")?.textContent,
      items.map((li) => [li.getAttribute("data-child"), li.textContent]),
    ]).toEqual(["children", [["ws-a", "alpha"], ["ws-b", "beta"]]]);
  });

  it.each([
    { name: "a receded child recedes", receded: true },
    { name: "a live child does not recede", receded: false },
  ])("draws a child's receded marker: $name", ({ receded }) => {
    const drawn = drawRosterRow(
      row({
        id: "ws-1",
        detail: { children: [{ workspace: { id: "ws-a", dir: "/d/a" }, name: "alpha", ...(receded ? { receded: {} } : {}) }] },
      }),
      sidebarContext(),
      "R",
    );
    expect(drawn.querySelector(".detail .children li")?.classList.contains("receded")).toBe(receded);
  });

  it.each([
    { name: "a line's value", selector: ".detail dd" },
    { name: "a line's code", selector: ".detail dd code" },
    { name: "a child's name", selector: ".detail .children li" },
  ])("paints $name in the value grey, not the foreground", ({ selector }) => {
    const drawn = drawRosterRow(
      row({
        id: "ws-1",
        detail: { branch: { name: "feat/rail" }, children: [{ workspace: { id: "ws-a", dir: "/d/a" }, name: "alpha" }] },
      }),
      sidebarContext(),
      "R",
    );
    expect(inRail(drawn, (rail) => cascadedValue(rail.querySelector(selector) as Element, "color"))).toBe(
      "var(--detail-value)",
    );
  });

  it("gives a line's code no highlight", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", detail: { branch: { name: "feat/rail" } } }), sidebarContext(), "R");
    expect(
      inRail(drawn, (rail) => cascadedValue(rail.querySelector(".detail dd code") as Element, "background-color")),
    ).toBe("rgba(0, 0, 0, 0)");
  });

  it("draws the children block after the summary", () => {
    const drawn = drawRosterRow(
      row({
        id: "ws-1",
        detail: { summary: { text: "porting the rail" }, children: [{ workspace: { id: "ws-a", dir: "/d/a" }, name: "alpha" }] },
      }),
      sidebarContext(),
      "R",
    );
    expect([...panelOf(drawn).children].map((el) => el.className)).toEqual(["summary", "children"]);
  });

  it("asks an open row's workspace memory when its panel opens", async () => {
    const asked: string[] = [];
    const sc = sidebarContext(
      appContext({
        getWorkspaceMemory: (request) => {
          asked.push(request.workspace?.id ?? "");
          return create(GetWorkspaceMemoryResponseSchema, {
            result: {
              case: "success",
              value: { memory: { agent: { state: { case: "notRunning", value: {} } }, page: { state: { case: "notLoaded", value: {} } } } },
            },
          });
        },
      }),
    );
    const drawn = drawRosterRow(row({ id: "ws-1" }), sc, "R");

    paintRowDetail(drawn, true);
    await new Promise((resolve) => globalThis.setTimeout(resolve, 0));

    expect([asked, panelOf(drawn).querySelector(".memory dd")?.textContent]).toEqual([["ws-1"], "not running"]);
    paintRowDetail(drawn, false);
  });

  it("asks a merged row's memory as any other row's", async () => {
    const asked: string[] = [];
    const sc = sidebarContext(
      appContext({
        getWorkspaceMemory: (request) => {
          asked.push(request.workspace?.id ?? "");
          return create(GetWorkspaceMemoryResponseSchema, {});
        },
      }),
    );
    const drawn = drawRosterRow(row({ id: "ws-1", finished: true, click: REVERT_CLICK }), sc, "R");

    paintRowDetail(drawn, true);
    await new Promise((resolve) => globalThis.setTimeout(resolve, 0));

    expect(asked).toEqual(["ws-1"]);
    paintRowDetail(drawn, false);
  });

  it("is closed until the row is expanded", () => {
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    expect(drawn.classList.contains("open")).toBe(false);
  });

  it("opens on hover", () => {
    // ARRANGE
    vi.useFakeTimers();
    try {
      const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
      // ACT
      hoverIn(drawn);
      // ASSERT
      expect(drawn.classList.contains("open")).toBe(true);
    } finally {
      vi.useRealTimers();
    }
  });

  it("remembers the expansion on this page, keyed by the workspace id", () => {
    // ARRANGE
    vi.useFakeTimers();
    try {
      const sc = sidebarContext();
      const drawn = drawRosterRow(row({ id: "ws-1" }), sc, "R");
      // ACT
      hoverIn(drawn);
      // ASSERT
      expect([...sc.openDetails]).toEqual(["ws-1"]);
    } finally {
      vi.useRealTimers();
    }
  });

  it("draws an expansion this page remembers open on the next push", () => {
    const sc = sidebarContext(appContext(), fakeTimers(), createSidebarView(), new Set(["ws-1"]));
    const drawn = drawRosterRow(row({ id: "ws-1" }), sc, "R");
    expect(drawn.classList.contains("open")).toBe(true);
  });

  it("never asks the daemon about a detail, which is this page's own", () => {
    // ARRANGE
    vi.useFakeTimers();
    const asked: string[] = [];
    try {
      const sc = sidebarContext(
        appContext({
          updateSidebarView: (request) => {
            asked.push(request.change.case ?? "unset");
            return create(UpdateSidebarViewResponseSchema, { result: { case: "success", value: {} } });
          },
        }),
      );
      const drawn = drawRosterRow(row({ id: "ws-1" }), sc, "R");
      // ACT
      hoverIn(drawn);
      // ASSERT
      expect(asked).toEqual([]);
    } finally {
      vi.useRealTimers();
    }
  });

  it("carries no chevron at all", () => {
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    expect(drawn.querySelector(".chev")).toBeNull();
  });
});

describe("the family", () => {
  it("nests a child under its parent", () => {
    const drawn = drawRosterFamily(openRow(row({ id: "ws-1", children: [row({ id: "ws-2" })] })), sidebarContext(), "R");
    expect(drawn.querySelector(".kids [data-roster-row='ws-2']")).not.toBeNull();
  });

  it("nests a grandchild one generation further", () => {
    const drawn = drawRosterFamily(
      openRow(row({ id: "ws-1", children: [row({ id: "ws-2", children: [row({ id: "ws-3" })] })] })),
      sidebarContext(),
      "R",
    );
    expect(drawn.querySelector(".kids .kids [data-roster-row='ws-3']")).not.toBeNull();
  });

  it("draws no family box for a childless row", () => {
    const drawn = drawRosterFamily(openRow(row({ id: "ws-1" })), sidebarContext(), "R");
    expect(drawn.querySelector(".kids")).toBeNull();
  });

  it("draws every child the wire nests, a receded one included", () => {
    // The daemon lists each state on its own, so a row it nests is drawn.
    const drawn = drawRosterFamily(openRow(row({ id: "ws-1", children: [row({ id: "ws-2", finished: true })] })), sidebarContext(), "R");
    expect(drawn.querySelector(".kids [data-roster-row='ws-2']")).not.toBeNull();
  });

  it("marks a surfaced row covered and surfaced so the stylesheet draws it inside its fold", () => {
    // Arrange
    const surfaced = withCover(openRow(row({ id: "ws-1" })), "surfaced");

    // Act
    const drawn = drawRosterFamily(surfaced, sidebarContext(), "R");

    // Assert
    expect([drawn.classList.contains(COVERED_ROW_CLASS), drawn.classList.contains(SURFACED_ROW_CLASS)]).toEqual([true, true]);
  });

  it("marks a hidden row covered and not surfaced so the stylesheet hides it", () => {
    // Arrange
    const hidden = withCover(openRow(row({ id: "ws-1" })), "hidden");

    // Act
    const drawn = drawRosterFamily(hidden, sidebarContext(), "R");

    // Assert
    expect([drawn.classList.contains(COVERED_ROW_CLASS), drawn.classList.contains(SURFACED_ROW_CLASS)]).toEqual([true, false]);
  });

  it("marks an uncovered row neither covered nor surfaced", () => {
    // Act
    const drawn = drawRosterFamily(openRow(row({ id: "ws-1", children: [row({ id: "ws-2" })] })), sidebarContext(), "R");

    // Assert
    expect(drawn.classList.contains(COVERED_ROW_CLASS)).toBe(false);
    expect(drawn.querySelector(`.${COVERED_ROW_CLASS}, .${SURFACED_ROW_CLASS}`)).toBeNull();
  });

  it("marks a surfaced child and none of its siblings", () => {
    // Arrange
    const family = openRow(row({ id: "ws-1", children: [row({ id: "ws-2" }), row({ id: "ws-3" })] }));
    withCover(family.children[0], "hidden");
    withCover(family.children[1], "surfaced");

    // Act
    const drawn = drawRosterFamily(family, sidebarContext(), "R");

    // Assert
    expect(drawn.querySelector("[data-roster-row='ws-3']")!.classList.contains(SURFACED_ROW_CLASS)).toBe(true);
    expect(drawn.querySelector("[data-roster-row='ws-2']")!.classList.contains(SURFACED_ROW_CLASS)).toBe(false);
  });

  it("hands every drawn row of a family to the fold fade with its surfaced mark", () => {
    // Arrange
    const applied: Array<[string, boolean]> = [];
    const sc = { ...sidebarContext(), foldFade: { apply: (id: string, _row: HTMLElement, surfaced: boolean) => applied.push([id, surfaced]) } };
    const family = openRow(row({ id: "ws-1", children: [row({ id: "ws-2" })] }));
    withCover(family.children[0], "surfaced");

    // Act
    drawRosterFamily(family, sc, "R");

    // Assert
    expect(applied.sort()).toEqual([["ws-1", false], ["ws-2", true]]);
  });

  it.each([
    { name: "a row a fold covering it would draw", drawnIfCovered: true, want: true },
    { name: "a row a fold covering it would hide", drawnIfCovered: false, want: false },
  ])("marks $name as the daemon says", ({ drawnIfCovered, want }) => {
    // Arrange
    const family = openRow(row({ id: "ws-1" }));
    family.foldCover!.drawnIfCovered = drawnIfCovered;

    // Act
    const drawn = drawRosterFamily(family, sidebarContext(), "R");

    // Assert
    expect(drawn.hasAttribute(DRAWN_IF_COVERED_ATTRIBUTE)).toBe(want);
  });

  it("draws a row that carries no fold cover uncovered", () => {
    // Arrange
    const uncovered = openRow(row({ id: "ws-1" }));
    uncovered.foldCover = undefined;

    // Act
    const drawn = drawRosterFamily(uncovered, sidebarContext(), "R");

    // Assert
    expect(drawn.classList.contains(COVERED_ROW_CLASS)).toBe(false);
  });

  it("refuses a list row naming no row as a malformed view", () => {
    const bad = openRow(row({ id: "ws-1" }));
    bad.row = undefined;
    expect(() => drawRosterFamily(bad, sidebarContext(), "R")).toThrow(/R\.row/);
  });
});

describe("a repository block", () => {
  /**
   * Parent ws-1 with own-repository child ws-2, then a beta block of ws-3 and
   * ws-4 and a gamma block of ws-5; ws-2 and ws-3 each have one child.
   */
  function blockFamily(): HTMLElement {
    const family = withRepositoryBlocks(openRow(row({ id: "ws-1", children: [row({ id: "ws-2", children: [row({ id: "ws-2a" })] })] })), [
      { repo: "repo-beta", name: "beta", rows: [row({ id: "ws-3", children: [row({ id: "ws-3a" })] }), row({ id: "ws-4" })] },
      { repo: "repo-gamma", name: "gamma", rows: [row({ id: "ws-5" })] },
    ]);
    return drawRosterFamily(family, sidebarContext(), "R");
  }

  it("draws the own-repository children first, then each block in order", () => {
    const kids = blockFamily().querySelector(":scope > .kids")!;
    expect(
      [...kids.children].map((el) =>
        el.classList.contains(REPOSITORY_BLOCK_CLASS) ? `block:${el.getAttribute(REPOSITORY_BLOCK_ATTRIBUTE)}` : el.getAttribute("data-roster-row"),
      ),
    ).toEqual(["ws-2", "block:repo-beta", "block:repo-gamma"]);
  });

  it("heads each block with one divider naming its repository, above its rows", () => {
    const blocks = [...blockFamily().querySelectorAll(`:scope > .kids > .${REPOSITORY_BLOCK_CLASS}`)];
    expect(
      blocks.map((block) => [...block.children].map((el) => (el.classList.contains(REPOSITORY_DIVIDER_CLASS) ? `divider:${el.textContent}` : el.getAttribute("data-roster-row")))),
    ).toEqual([
      ["divider:beta", "ws-3", "ws-4"],
      ["divider:gamma", "ws-5"],
    ]);
  });

  it("draws one divider per block, never one per row", () => {
    expect([...blockFamily().querySelectorAll(`.${REPOSITORY_DIVIDER_CLASS}`)].map((d) => d.textContent)).toEqual(["beta", "gamma"]);
  });

  it("draws a block row's own family under it", () => {
    expect(blockFamily().querySelector(`.${REPOSITORY_BLOCK_CLASS} > [data-roster-row='ws-3'] > .kids > [data-roster-row='ws-3a']`)).not.toBeNull();
  });

  it("indents a block row exactly as an own-repository sibling, at both depths", () => {
    inRail(blockFamily(), (rail) => {
      const indent = (id: string): string => cascadedValue(rail.querySelector(`[data-roster-row='${id}']`)!, "--row-indent");
      const generationStep = "calc(var(--row-indent-parent) + var(--row-indent-step))";
      expect([indent("ws-2"), indent("ws-3"), indent("ws-5"), indent("ws-2a"), indent("ws-3a")]).toEqual(Array(5).fill(generationStep));
    });
  });

  it("gives a block no indent of its own, so its rows read their parent's generation", () => {
    inRail(blockFamily(), (rail) => {
      const block = rail.querySelector(`.${REPOSITORY_BLOCK_CLASS}`)!;
      const kids = block.parentElement!;
      expect([
        cascadedValue(block, "--row-indent-parent"),
        cascadedValue(block, "--row-indent"),
      ]).toEqual([cascadedValue(kids, "--row-indent-parent"), cascadedValue(kids, "--row-indent")]);
    });
  });

  it("refuses a block naming no repository", () => {
    const bad = create(RosterOpenRowRepositoryBlockSchema, { divider: { name: "beta" }, rows: [openRow(row({ id: "ws-3" }))] });
    expect(() => drawRosterOpenRowRepositoryBlock(bad, "R.b", () => document.createElement("div"), selectsNothing)).toThrow(/R\.b\.repository/);
  });

  it("refuses a block holding no row", () => {
    const bad = create(RosterOpenRowRepositoryBlockSchema, { repository: { id: "repo-beta" }, divider: { name: "beta" } });
    expect(() => drawRosterOpenRowRepositoryBlock(bad, "R.b", () => document.createElement("div"), selectsNothing)).toThrow(/R\.b\.rows/);
  });

  /** Parent ws-1 with a beta block of ws-3, its divider naming MAIN as the repository's main workspace. */
  function blockWithMain(main: string | undefined): RosterOpenRow {
    const family = withRepositoryBlocks(openRow(row({ id: "ws-1" })), [{ repo: "repo-beta", name: "beta", rows: [row({ id: "ws-3" })] }]);
    if (main !== undefined) family.repositoryBlocks[0].divider!.mainWorkspace = create(WorkspaceRefSchema, { id: main, dir: `/w/${main}` });
    return family;
  }

  it("selects the repository's main workspace when its name is clicked", async () => {
    // Arrange
    const selected: string[] = [];
    const sc = sidebarContext(
      appContext({
        selectInEditor: (request) => {
          selected.push(request.workspace?.id ?? "");
          return SELECT_OK;
        },
      }),
    );
    const drawn = drawRosterFamily(blockWithMain("ws-beta-main"), sc, "R");

    // Act
    await click(drawn.querySelector(`.${REPOSITORY_DIVIDER_CLASS} > .sb-label`) as Element);

    // Assert
    expect(selected).toEqual(["ws-beta-main"]);
  });

  it("selects nothing else when the name is clicked, the parent row included", async () => {
    // Arrange
    const selected: string[] = [];
    const sc = sidebarContext(appContext({ selectInEditor: (request) => (selected.push(request.workspace?.id ?? ""), SELECT_OK) }));
    const drawn = drawRosterFamily(blockWithMain("ws-beta-main"), sc, "R");

    // Act
    await click(drawn.querySelector(`.${REPOSITORY_DIVIDER_CLASS} > .sb-label`) as Element);

    // Assert
    expect(selected).not.toContain("ws-1");
  });

  it("draws the name as plain text when the daemon names no main workspace", () => {
    const label = drawRosterFamily(blockWithMain(undefined), sidebarContext(), "R").querySelector(`.${REPOSITORY_DIVIDER_CLASS} > .sb-label`)!;
    expect([label.hasAttribute("data-select"), label.hasAttribute(DIVIDER_MAIN_WORKSPACE_ATTRIBUTE)]).toEqual([false, false]);
  });

  it("refuses a main workspace naming no workspace", () => {
    const divider = create(RosterOpenRowRepositoryDividerSchema, { name: "beta", mainWorkspace: { id: "" } });
    expect(() => drawRosterOpenRowRepositoryDivider(divider, "R.d", () => {})).toThrow(/R\.d\.main_workspace/);
  });

  it("refuses a divider naming no repository", () => {
    expect(() => drawRosterOpenRowRepositoryDivider(create(RosterOpenRowRepositoryDividerSchema, { name: "" }), "R.d", selectsNothing)).toThrow(/R\.d\.name/);
  });
});

describe("kidsBoxOf", () => {
  it("answers the box of nested rows a row holds", () => {
    // Arrange
    const ws = document.createElement("div");
    const kids = document.createElement("div");
    kids.className = KIDS_CLASS;
    ws.appendChild(kids);

    // Act / Assert
    expect([kidsBoxOf(ws), ws.children.length]).toEqual([kids, 1]);
  });

  it("appends an empty box to a row that holds none", () => {
    // Arrange
    const ws = document.createElement("div");
    ws.appendChild(document.createElement("span"));

    // Act
    const kids = kidsBoxOf(ws);

    // Assert
    expect([kids.className, kids.children.length, ws.lastElementChild === kids]).toEqual([KIDS_CLASS, 0, true]);
  });

  it("refuses a row holding two boxes", () => {
    // Arrange
    const ws = document.createElement("div");
    for (let i = 0; i < 2; i++) {
      const kids = document.createElement("div");
      kids.className = KIDS_CLASS;
      ws.appendChild(kids);
    }

    // Act / Assert
    expect(() => kidsBoxOf(ws)).toThrow(/invariant/);
  });
});

describe("the row click's lockout", () => {
  // OWNER RULING: the select is idempotent, so the row line never goes busy;
  // a row the roster keeps unchanged stays clickable.
  it("leaves the row line clickable after it selects", async () => {
    // Arrange
    const selected: string[] = [];
    const sc = sidebarContext(
      appContext({
        selectInEditor: (request) => {
          selected.push(request.workspace?.id ?? "");
          return SELECT_OK;
        },
      }),
    );
    const line = drawRosterRow(row({ id: "ws-1" }), sc, "R").querySelector("[data-select]") as HTMLElement;

    // Act
    await click(line);
    await click(line);

    // Assert
    expect([line.classList.contains("is-busy"), selected]).toEqual([false, ["ws-1", "ws-1"]]);
  });

  it("never greys the row line while its select is in flight", async () => {
    const sc = sidebarContext(appContext({ selectInEditor: () => SELECT_OK }));
    const line = drawRosterRow(row({ id: "ws-1" }), sc, "R").querySelector("[data-select]") as HTMLElement;
    const settled = click(line);
    const busy = line.classList.contains("is-busy");
    await settled;
    expect(busy).toBe(false);
  });
});

describe("the show click", () => {
  // OWNER REQUEST, 2026-10-13: the click shows the workspace and then
  // selects it, so the user lands on what they clicked.
  it("shows the workspace again, then selects it", async () => {
    const calls: string[] = [];
    const sc = sidebarContext(
      appContext({
        setWorkspaceBacklogged: (request) => {
          calls.push(`hidden:${request.workspace?.id ?? ""}:${request.visibility.case ?? ""}`);
          return create(SetWorkspaceBackloggedResponseSchema, { result: { case: "success", value: {} } });
        },
        selectInEditor: (request) => {
          calls.push(`select:${request.workspace?.id ?? ""}`);
          return SELECT_OK;
        },
      }),
    );
    const drawn = drawRosterRow(row({ id: "ws-1", click: SHOW_CLICK }), sc, "R");
    await click(drawn.querySelector("[data-select]") as Element);
    expect(calls).toEqual(["hidden:ws-1:show", "select:ws-1"]);
  });

  it("selects nothing when the show is refused", async () => {
    const selected: string[] = [];
    const sc = sidebarContext(
      appContext({
        setWorkspaceBacklogged: () =>
          create(SetWorkspaceBackloggedResponseSchema, {
            result: { case: "error", value: { cause: { case: "unknownWorkspace", value: {} } } },
          }),
        selectInEditor: (request) => {
          selected.push(request.workspace?.id ?? "");
          return SELECT_OK;
        },
      }),
    );
    const drawn = drawRosterRow(row({ id: "ws-1", click: SHOW_CLICK }), sc, "R");
    await click(drawn.querySelector("[data-select]") as Element);
    expect(selected).toEqual([]);
  });

  it("says a refusal at the row itself", async () => {
    const sc = sidebarContext(
      appContext({
        setWorkspaceBacklogged: () =>
          create(SetWorkspaceBackloggedResponseSchema, {
            result: { case: "error", value: { cause: { case: "unknownWorkspace", value: {} } } },
          }),
      }),
    );
    const capture = captureLogRecords();
    const drawn = drawRosterRow(row({ id: "ws-1", click: SHOW_CLICK }), sc, "R");
    await click(drawn.querySelector("[data-select]") as Element);
    const record = await forwardedRecord(capture, "sidebar.verbs.refused");
    expect([drawn.querySelector(":scope > .sb-refusal")?.textContent, record.level.case]).toEqual([
      "the daemon does not know this workspace",
      "warn",
    ]);
  });
});

describe("returnToOpen", () => {
  const ws = create(WorkspaceRefSchema, { id: "ws-1" });
  function back(answer: boolean, calls: string[], resetsDeploysFolds = false): RowReturn {
    return {
      label: "Test",
      operation: "sidebar.row.test-return",
      message: log.message("returning a workspace from a test row"),
      bringBack: (_line, _sc, workspace) => {
        calls.push(`back:${workspace.id}`);
        return Promise.resolve(answer);
      },
      resetsDeploysFolds,
    };
  }

  it.each([
    { name: "opens every group folded by hand once a reopen from one succeeds", resets: true, answer: true, want: false },
    { name: "keeps the hand's fold when the reopen was refused", resets: true, answer: false, want: true },
    { name: "keeps the hand's fold after a return that reopens nothing", resets: false, answer: true, want: true },
  ])("$name", async ({ resets, answer, want }) => {
    // Arrange: a Recently Merged group the hand folded.
    const group = document.createElement("div");
    group.className = DEPLOYS_GROUP_CLASS;
    group.setAttribute(DEPLOYS_SECTION_ATTRIBUTE, "recently-merged");
    group.setAttribute(DEPLOYS_REPOSITORY_ATTRIBUTE, "r1");
    const folds = createDeploysFold(document, () => undefined);
    folds.toggle(group);
    const sc = sidebarContext(appContext({ selectInEditor: () => SELECT_OK }), undefined, undefined, undefined, folds);
    // Act
    await returnToOpen(back(answer, [], resets), document.createElement("div"), sc, ws);
    // Assert
    expect(folds.folded(group)).toBe(want);
  });

  it("resets the repository groups' folds on each reopen, never on a show", () => {
    expect([REOPEN_RETURN, REVERT_RETURN, SHOW_RETURN].map((r) => r.resetsDeploysFolds)).toEqual([true, true, false]);
  });

  it("brings the workspace back before it selects it", async () => {
    const calls: string[] = [];
    const sc = sidebarContext(
      appContext({
        selectInEditor: (request) => {
          calls.push(`select:${request.workspace?.id ?? ""}`);
          return SELECT_OK;
        },
      }),
    );
    await returnToOpen(back(true, calls), document.createElement("div"), sc, ws);
    expect(calls).toEqual(["back:ws-1", "select:ws-1"]);
  });

  it("selects nothing when the workspace was not brought back", async () => {
    const calls: string[] = [];
    const sc = sidebarContext(
      appContext({
        selectInEditor: () => {
          calls.push("select");
          return SELECT_OK;
        },
      }),
    );
    await returnToOpen(back(false, calls), document.createElement("div"), sc, ws);
    expect(calls).toEqual(["back:ws-1"]);
  });

  it("records the click at info under the return's operation", async () => {
    const capture = captureLogRecords();
    await returnToOpen(back(false, []), document.createElement("div"), sidebarContext(), ws);
    const record = await forwardedRecord(capture, "sidebar.row.test-return");
    expect(record.level.case).toBe("info");
  });

});

// WHAT A CLICK DOES IS THE ROW'S OWN (frontend.v1.RosterRowClick): the drawer
// reads it here, never from the list the row is drawn in.
describe("rowReturns", () => {
  it.each([
    { name: "offers no return for a click that selects", click: { click: { case: "select", value: {} } } as const, want: [] },
    { name: "shows a backlogged workspace again", click: SHOW_CLICK, want: [SHOW_RETURN] },
    { name: "reopens a finished workspace with nothing to revert", click: REOPEN_CLICK, want: [REOPEN_RETURN] },
    { name: "offers the reopen, then the revert, for a merged workspace", click: REVERT_CLICK, want: [REOPEN_RETURN, REVERT_RETURN] },
  ])("$name", ({ click, want }) => {
    expect(rowReturns(row({ id: "ws-1", click }).click, "R.click")).toEqual(want);
  });

  it("refuses a row that states no click", () => {
    expect(() => rowReturns(undefined, "R.click")).toThrow(MalformedView);
  });

  it("refuses a click on no arm", () => {
    expect(() => rowReturns(row({ id: "ws-1", click: {} }).click, "R.click")).toThrow(MalformedView);
  });
});

describe("the reopen click offering the revert", () => {
  // OWNER REQUESTS, 2026-10-14 and 2026-10-15: the click offers reopening the
  // merged workspace, to ask it about what it landed, or reopening it and
  // reverting its merge; either one reopens it and then selects it.
  const OPEN_OK = create(OpenWorkspaceResponseSchema, { result: { case: "success", value: {} } });
  const OPEN_REFUSED = create(OpenWorkspaceResponseSchema, {
    result: { case: "error", value: { cause: { case: "unknownWorkspace", value: {} } } },
  });
  const REOPEN = '[data-row-return="sidebar.row.reopen"]';
  const REVERT = '[data-row-return="sidebar.row.revert-merge"]';

  /** A merged row drawn against SC, and its choice list. */
  function mergedRow(sc: ReturnType<typeof sidebarContext>): { drawn: HTMLElement; choices: HTMLElement } {
    const drawn = drawRosterRow(row({ id: "ws-1", finished: true, click: REVERT_CLICK }), sc, "R");
    return { drawn, choices: drawn.querySelector(":scope > .sb-return-choices") as HTMLElement };
  }

  /** An app context recording each open (and whether it asked the revert) and each select. */
  function recording(calls: string[], open = OPEN_OK) {
    return sidebarContext(
      appContext({
        openWorkspace: (request) => {
          calls.push(`${request.revertMerge === undefined ? "open" : "revert"}:${request.workspace?.id ?? ""}`);
          return open;
        },
        selectInEditor: (request) => {
          calls.push(`select:${request.workspace?.id ?? ""}`);
          return SELECT_OK;
        },
      }),
    );
  }

  it("draws its choices hidden", () => {
    const { choices } = mergedRow(recording([]));
    expect(choices.hidden).toBe(true);
  });

  it("offers reopening and reopening to revert the merge, in that order", () => {
    const { choices } = mergedRow(recording([]));
    expect([...choices.querySelectorAll(".sb-menu-item")].map((e) => e.textContent)).toEqual([
      "Reopen",
      "Reopen and revert the merge",
    ]);
  });

  it("reveals its choices on the click and opens nothing", async () => {
    const calls: string[] = [];
    const { drawn, choices } = mergedRow(recording(calls));
    await click(drawn.querySelector("[data-select]") as Element);
    expect([choices.hidden, calls]).toEqual([false, []]);
  });

  it("hides its choices on a second click", async () => {
    const { drawn, choices } = mergedRow(recording([]));
    await click(drawn.querySelector("[data-select]") as Element);
    await click(drawn.querySelector("[data-select]") as Element);
    expect(choices.hidden).toBe(true);
  });

  it("reopens the workspace, then selects it, on Reopen", async () => {
    const calls: string[] = [];
    const { drawn } = mergedRow(recording(calls));
    await click(drawn.querySelector("[data-select]") as Element);
    await click(drawn.querySelector(REOPEN) as Element);
    expect(calls).toEqual(["open:ws-1", "select:ws-1"]);
  });

  it("reopens the workspace asking the revert, then selects it, on the revert", async () => {
    const calls: string[] = [];
    const { drawn } = mergedRow(recording(calls));
    await click(drawn.querySelector("[data-select]") as Element);
    await click(drawn.querySelector(REVERT) as Element);
    expect(calls).toEqual(["revert:ws-1", "select:ws-1"]);
  });

  it("hides its choices once one is picked", async () => {
    const { drawn, choices } = mergedRow(recording([]));
    await click(drawn.querySelector("[data-select]") as Element);
    await click(drawn.querySelector(REVERT) as Element);
    expect(choices.hidden).toBe(true);
  });

  it("selects nothing when the open is refused", async () => {
    const calls: string[] = [];
    const { drawn } = mergedRow(recording(calls, OPEN_REFUSED));
    await click(drawn.querySelector(REVERT) as Element);
    expect(calls).toEqual(["revert:ws-1"]);
  });

  it("says a refused open at the row itself", async () => {
    const capture = captureLogRecords();
    const { drawn } = mergedRow(recording([], OPEN_REFUSED));
    await click(drawn.querySelector(REOPEN) as Element);
    const record = await forwardedRecord(capture, "sidebar.verbs.refused");
    expect([drawn.querySelector(":scope > .sb-refusal")?.textContent, record.level.case]).toEqual([
      "the daemon does not know this workspace",
      "warn",
    ]);
  });

  it.each([
    ["the reopen", REOPEN, "sidebar.row.reopen"],
    ["the revert", REVERT, "sidebar.row.revert-merge"],
  ])("records %s at info", async (_name, choice, operation) => {
    const capture = captureLogRecords();
    const { drawn } = mergedRow(recording([]));
    await click(drawn.querySelector(choice) as Element);
    const record = await forwardedRecord(capture, operation);
    expect(record.level.case).toBe("info");
  });
});

describe("the reopen click with nothing to revert", () => {
  it("reopens the workspace at once, then selects it", async () => {
    const calls: string[] = [];
    const sc = sidebarContext(
      appContext({
        openWorkspace: (request) => {
          calls.push(`open:${request.workspace?.id ?? ""}`);
          return create(OpenWorkspaceResponseSchema, { result: { case: "success", value: {} } });
        },
        selectInEditor: (request) => {
          calls.push(`select:${request.workspace?.id ?? ""}`);
          return SELECT_OK;
        },
      }),
    );
    const drawn = drawRosterRow(row({ id: "ws-1", finished: true, click: REOPEN_CLICK }), sc, "R");
    await click(drawn.querySelector("[data-select]") as Element);
    expect(calls).toEqual(["open:ws-1", "select:ws-1"]);
  });
});

describe("the return choice list", () => {
  it.each([
    { name: "a row that selects", click: undefined, want: false },
    { name: "a row that shows", click: SHOW_CLICK, want: false },
    { name: "a row that reopens with nothing to revert", click: REOPEN_CLICK, want: false },
    { name: "a row that reopens offering the revert", click: REVERT_CLICK, want: true },
  ])("is drawn for $name only when it offers several returns", ({ click, want }) => {
    const drawn = drawRosterRow(row({ id: "ws-1", click }), sidebarContext(appContext({})), "R");
    expect(drawn.querySelector(":scope > .sb-return-choices") !== null).toBe(want);
  });

  // EVERY CHOICE IS A RETURN: the list draws one entry per return the row
  // offers, so an entry spelled some other way fails here.
  it("draws one entry per return, each tagged with its return's operation", () => {
    const sc = sidebarContext(appContext({}));
    const returns = [REOPEN_RETURN, REVERT_RETURN];
    const choices = drawReturnChoices(returns, document.createElement("div"), sc, create(WorkspaceRefSchema, { id: "ws-1" }));
    expect([...choices.querySelectorAll("[data-row-return]")].map((e) => e.getAttribute("data-row-return"))).toEqual(
      returns.map((r) => r.operation),
    );
  });
});

describe("noteSelectRoute", () => {
  const ws = create(WorkspaceRefSchema, { id: "ws-1" });
  const answer = (route: MessageInitShape<typeof SelectInEditorResponseSchema>) =>
    create(SelectInEditorResponseSchema, route);

  it.each([
    ["relayed", "the rail's click was relayed to the editor"],
    ["selected", "the rail's click was selected by the daemon"],
  ] as const)("records the %s route at DEBUG", async (route, message) => {
    // Arrange
    const capture = captureLogRecords("debug");
    // Act
    noteSelectRoute(answer({ result: { case: "success", value: { route: { case: route, value: {} } } } }), ws);
    // Assert
    const record = await forwardedRecord(capture, "sidebar.row.select-route");
    expect([record.level.case, record.message, record.context]).toMatchObject([
      "debug",
      message,
      { workspace: "ws-1", route },
    ]);
  });

  it("refuses a success that names no route", () => {
    // Arrange
    const malformed = answer({ result: { case: "success", value: {} } });
    // Act / Assert
    expect(() => noteSelectRoute(malformed, ws)).toThrow(MalformedView);
  });

  it("records nothing for an answer that is not a success", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    // Act
    noteSelectRoute(
      answer({ result: { case: "error", value: { cause: { case: "standingDown", value: {} } } } }),
      ws,
    );
    // Assert
    await expect(forwardedRecord(capture, "sidebar.row.select-route")).rejects.toThrow();
  });
});

describe("the row click", () => {
  it("records which party made the switch", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const sc = sidebarContext(appContext({ selectInEditor: () => SELECT_OK }));
    const drawn = drawRosterRow(row({ id: "ws-1" }), sc, "R");
    // Act
    await click(drawn.querySelector("[data-select]") as Element);
    // Assert
    const record = await forwardedRecord(capture, "sidebar.row.select-route");
    expect(record.context).toMatchObject({ workspace: "ws-1", route: "relayed" });
  });

  it("calls SelectInEditor and nothing else", async () => {
    const calls: string[] = [];
    const sc = sidebarContext(
      appContext({
        selectInEditor: (request) => {
          calls.push(request.workspace?.id ?? "");
          return SELECT_OK;
        },
      }),
    );
    const drawn = drawRosterRow(row({ id: "ws-1" }), sc, "R");
    await click(drawn.querySelector("[data-select]") as Element);
    expect(calls).toEqual(["ws-1"]);
  });

  it("selects a workspace that is still opening", async () => {
    // Arrange
    const calls: string[] = [];
    const sc = sidebarContext(
      appContext({
        selectInEditor: (request) => {
          calls.push(request.workspace?.id ?? "");
          return SELECT_OK;
        },
      }),
    );
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "inactive", value: {} }, opening: true }), sc, "R");

    // Act
    await click(drawn.querySelector(".row") as Element);

    // Assert: owner request, 2026-12-14.
    expect(calls).toEqual(["ws-1"]);
  });

  it("offers a select target while the workspace is still opening", () => {
    // Arrange
    const sc = sidebarContext(appContext({}));

    // Act
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "inactive", value: {} }, opening: true }), sc, "R");

    // Assert
    const line = drawn.querySelector(".row");
    expect([line?.hasAttribute("data-select"), line?.hasAttribute("aria-disabled")]).toEqual([true, false]);
  });

  it("selects an inactive workspace no open is in flight for", async () => {
    // Arrange
    const calls: string[] = [];
    const sc = sidebarContext(
      appContext({
        selectInEditor: (request) => {
          calls.push(request.workspace?.id ?? "");
          return SELECT_OK;
        },
      }),
    );
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "inactive", value: {} } }), sc, "R");

    // Act
    await click(drawn.querySelector(".row") as Element);

    // Assert
    expect(calls).toEqual(["ws-1"]);
  });

  it("echoes the served ref rather than rebuilding one", async () => {
    let dir = "";
    const sc = sidebarContext(
      appContext({
        selectInEditor: (request) => {
          dir = request.workspace?.dir ?? "";
          return SELECT_OK;
        },
      }),
    );
    const drawn = drawRosterRow(row({ id: "ws-1", dir: "/w/one" }), sc, "R");
    await click(drawn.querySelector("[data-select]") as Element);
    expect(dir).toBe("/w/one");
  });

  it("says a refusal at the row itself", async () => {
    const sc = sidebarContext(
      appContext({
        selectInEditor: () =>
          create(SelectInEditorResponseSchema, {
            result: {
              case: "error",
              value: { cause: { case: "unknownWorkspace", value: {} } },
            },
          }),
      }),
    );
    const drawn = drawRosterRow(row({ id: "ws-1" }), sc, "R");
    await click(drawn.querySelector("[data-select]") as Element);
    expect(drawn.querySelector(":scope > .sb-refusal")?.textContent).toBe(
      "the daemon does not know this workspace",
    );
  });

  it("labels the row's refusal with the cause's own arm", async () => {
    const sc = sidebarContext(
      appContext({
        selectInEditor: () =>
          create(SelectInEditorResponseSchema, {
            result: {
              case: "error",
              value: { cause: { case: "unknownWorkspace", value: {} } },
            },
          }),
      }),
    );
    const drawn = drawRosterRow(row({ id: "ws-1" }), sc, "R");
    await click(drawn.querySelector("[data-select]") as Element);
    expect(drawn.querySelector(":scope > .sb-refusal")?.getAttribute("data-arm")).toBe(
      "unknownWorkspace",
    );
  });
});

/**
 * A sidebar whose daemon records every select and fold it is asked for, in
 * order; `first` settles with the first of either.
 */
function clickRecording(): { calls: string[]; first: Promise<string>; sc: ReturnType<typeof sidebarContext> } {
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
        return SELECT_OK;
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

/** A parent ws-1, the selection when CURRENT, with one child ws-2, its children folded when COLLAPSED. */
function parent(current: boolean, collapsed = false): RosterOpenRow {
  const open = openRow(row({ id: "ws-1", current, children: [row({ id: "ws-2" })] }));
  if (collapsed && open.childrenFold !== undefined) open.childrenFold.fold = { case: "collapsed", value: create(RosterOpenRowChildrenCollapsedSchema, {}) };
  return open;
}

describe("the row's click rule", () => {
  afterEach(() => document.body.replaceChildren());

  it("selects a parent row that is not the selection", async () => {
    // Arrange
    const { first, sc } = clickRecording();
    const drawn = drawRosterFamily(parent(false), sc, "R");
    document.body.appendChild(drawn);
    // Act
    lineOf(drawn).click();
    // Assert
    expect(await first).toBe("select ws-1");
  });

  it("collapses the children of an expanded parent row that is the selection", async () => {
    // Arrange
    const { first, sc } = clickRecording();
    const drawn = drawRosterFamily(parent(true), sc, "R");
    document.body.appendChild(drawn);
    // Act
    lineOf(drawn).click();
    // Assert
    expect(await first).toBe("collapse ws-1");
  });

  it("expands the children of a collapsed parent row that is the selection", async () => {
    // Arrange
    const { first, sc } = clickRecording();
    const drawn = drawRosterFamily(parent(true, true), sc, "R");
    document.body.appendChild(drawn);
    // Act
    lineOf(drawn).click();
    // Assert
    expect(await first).toBe("expand ws-1");
  });

  it("paints the collapse of the selected parent at once", () => {
    // Arrange
    const { sc } = clickRecording();
    const drawn = drawRosterFamily(parent(true), sc, "R");
    document.body.appendChild(drawn);
    // Act
    lineOf(drawn).click();
    // Assert
    expect(drawn.classList.contains("folded")).toBe(true);
  });

  it("selects again a row with no children that is the selection", async () => {
    // Arrange
    const { first, sc } = clickRecording();
    const drawn = drawRosterFamily(openRow(row({ id: "ws-1", current: true })), sc, "R");
    document.body.appendChild(drawn);
    // Act
    lineOf(drawn).click();
    // Assert
    expect(await first).toBe("select ws-1");
  });

  it("folds the row the page shows ahead of the roster, as drawn", async () => {
    // Arrange
    const { first, sc } = clickRecording();
    sc.shownAhead = () => "ws-1";
    const drawn = drawRosterFamily(parent(false), sc, "R");
    document.body.appendChild(drawn);
    // Act
    lineOf(drawn).click();
    // Assert
    expect(await first).toBe("collapse ws-1");
  });

  it("folds the collapsed children's row from the wire", () => {
    expect(drawRosterFamily(parent(false, true), sidebarContext(), "R").classList.contains("folded")).toBe(true);
  });
});

describe("the status mark", () => {
  afterEach(() => document.body.replaceChildren());

  it.each([
    { name: "a selected parent", open: () => parent(true) },
    { name: "a parent not selected", open: () => parent(false) },
    { name: "a childless row", open: () => openRow(row({ id: "ws-1" })) },
  ])("neither folds nor selects on a click of $name's mark", ({ open }) => {
    // Arrange
    const { calls, sc } = clickRecording();
    const drawn = drawRosterFamily(open(), sc, "R");
    document.body.appendChild(drawn);
    // Act
    dotOf(drawn).click();
    // Assert
    expect([calls, drawn.classList.contains("folded")]).toEqual([[], false]);
  });

  it("is never a fold control", () => {
    expect(dotOf(drawRosterFamily(parent(true), sidebarContext(), "R")).hasAttribute("data-section-fold")).toBe(false);
  });
});

describe("swallowMarkClick", () => {
  it("keeps a click on the mark from reaching the row", () => {
    // Arrange
    const line = document.createElement("div");
    const mark = document.createElement("span");
    line.appendChild(mark);
    let reached = 0;
    line.addEventListener("click", () => (reached += 1));
    swallowMarkClick(mark);
    // Act
    mark.click();
    // Assert
    expect(reached).toBe(0);
  });
});

describe("paintCurrent", () => {
  it.each([true, false])("paints the class and the attribute together (%s)", (highlighted) => {
    // Arrange
    const el = document.createElement("div");
    paintCurrent(el, !highlighted);
    // Act
    paintCurrent(el, highlighted);
    // Assert
    expect([el.classList.contains(CURRENT_CLASS), el.hasAttribute(CURRENT_ATTRIBUTE)]).toEqual([highlighted, highlighted]);
  });
});

describe("drawnHighlight", () => {
  const ws1 = create(WorkspaceRefSchema, { id: "ws-1", dir: "/w/ws-1" });

  it.each([true, false])("follows the wire's current (%s) while no page is shown ahead", (current) => {
    expect(drawnHighlight(sidebarContext(), ws1, current)).toBe(current);
  });

  it("follows the page shown ahead over the wire", () => {
    // Arrange
    const sc = sidebarContext();
    sc.shownAhead = () => "ws-2";
    // Act / Assert
    expect([drawnHighlight(sc, ws1, true), drawnHighlight(sc, create(WorkspaceRefSchema, { id: "ws-2" }), false)]).toEqual([false, true]);
  });
});

describe("selectOrFold", () => {
  afterEach(() => document.body.replaceChildren());

  /** A drawn element, current when CURRENT, and a fold gesture that records its calls. */
  function arrange(current: boolean, withFold: boolean) {
    const { calls, first, sc } = clickRecording();
    const drawn = document.createElement("div");
    paintCurrent(drawn, current);
    document.body.appendChild(drawn);
    const folds: HTMLElement[] = [];
    const fold = withFold ? { foldKey: "space:ws-1", gesture: (box: HTMLElement) => void folds.push(box) } : undefined;
    return { calls, first, sc, drawn, folds, fold };
  }

  it("selects a row not drawn as the selection leading an expanded space, folding nothing", async () => {
    const { first, sc, drawn, folds, fold } = arrange(false, true);
    selectOrFold({ drawn, box: drawn, control: drawn, sc, workspace: create(WorkspaceRefSchema, { id: "ws-1" }), fold, kind: "row", narrow: false });
    expect([await first, folds]).toEqual(["select ws-1", []]);
  });

  it("selects an unselected parent row leaving its collapsed children collapsed", async () => {
    const { first, sc, drawn, folds, fold } = arrange(false, true);
    drawn.classList.add(FOLDED_CLASS);
    selectOrFold({ drawn, box: drawn, control: drawn, sc, workspace: create(WorkspaceRefSchema, { id: "ws-1" }), fold, kind: "row", narrow: false });
    expect([await first, folds]).toEqual(["select ws-1", []]);
  });

  it("selects a header leading a space when its lead is not the selection, folding nothing", async () => {
    const { first, sc, drawn, folds, fold } = arrange(false, true);
    selectOrFold({ drawn, box: drawn, control: drawn, sc, workspace: create(WorkspaceRefSchema, { id: "ws-1" }), fold, kind: "header", narrow: false });
    expect([await first, folds]).toEqual(["select ws-1", []]);
  });

  it("folds a header leading a space when its lead is the selection, selecting nothing", () => {
    const { calls, sc, drawn, folds, fold } = arrange(true, true);
    selectOrFold({ drawn, box: drawn, control: drawn, sc, workspace: create(WorkspaceRefSchema, { id: "ws-1" }), fold, kind: "header", narrow: false });
    expect([folds, calls]).toEqual([[drawn], []]);
  });

  it("a shift-click on a header selects, folding nothing", async () => {
    const { first, sc, drawn, folds, fold } = arrange(false, true);
    selectOrFold({ drawn, box: drawn, control: drawn, sc, workspace: create(WorkspaceRefSchema, { id: "ws-1" }), fold, kind: "header", narrow: true });
    expect([await first, folds]).toEqual(["select ws-1 narrowed", []]);
  });

  it("folds the box of the selection leading a space, selecting nothing", () => {
    const { calls, sc, drawn, folds, fold } = arrange(true, true);
    const box = document.createElement("section");
    selectOrFold({ drawn, box, control: drawn, sc, workspace: create(WorkspaceRefSchema, { id: "ws-1" }), fold, kind: "row", narrow: false });
    expect([folds, calls]).toEqual([[box], []]);
  });

  it("selects again the selection leading no space", async () => {
    const { first, sc, drawn, fold } = arrange(true, false);
    selectOrFold({ drawn, box: drawn, control: drawn, sc, workspace: create(WorkspaceRefSchema, { id: "ws-1" }), fold, kind: "row", narrow: false });
    expect(await first).toBe("select ws-1");
  });
});

describe("drawRosterFamily on a space's header", () => {
  it("refuses a row leading a space as a malformed view", () => {
    // Arrange
    const open = spaceRow(row({ id: "lead" }), { name: "s", kind: { case: "mergeQueue", value: {} } }, []);
    // Act / Assert
    expect(() => drawRosterFamily(open, sidebarContext(), "R")).toThrow(/R\.space/);
  });
});

describe("the selection fade", () => {
  /** A rail context whose selection fade reads CLOCK, with every drawn row under the document. */
  const fadeContext = (clock: () => number) => {
    const sc = sidebarContext(appContext({ selectInEditor: () => SELECT_OK }));
    return { ...sc, selectionFade: createSelectionFade(document, clock) };
  };
  const rising = (drawn: HTMLElement): boolean => drawn.classList.contains(SELECTION_NUMBER_RISE.className);

  afterEach(() => {
    document.body.replaceChildren();
  });

  it("rises the number of a row drawn current after another row was", () => {
    // Arrange
    const sc = fadeContext(() => NOW);
    drawRosterRow(row({ id: "ws-1", current: true }), sc, "R");

    // Act
    const drawn = drawRosterRow(row({ id: "ws-2", current: true }), sc, "R");

    // Assert
    expect(rising(drawn)).toBe(true);
  });

  it("does not fade a number on a click alone: the highlight has not moved", async () => {
    // Arrange
    const sc = fadeContext(() => NOW);
    document.body.appendChild(drawRosterRow(row({ id: "ws-1", current: true }), sc, "R"));
    const drawn = drawRosterRow(row({ id: "ws-2" }), sc, "R");
    document.body.appendChild(drawn);

    // Act
    await click(drawn.querySelector("[data-select]") as Element);

    // Assert
    expect(rising(drawn)).toBe(false);
  });

  it("draws a row redrawn mid-rise into the rise", () => {
    // Arrange
    let clock = NOW;
    const sc = fadeContext(() => clock);
    drawRosterRow(row({ id: "ws-1", current: true }), sc, "R");
    drawRosterRow(row({ id: "ws-2", current: true }), sc, "R");
    const elapsed = SELECTION_NUMBER_RISE_MS / 2;
    clock += elapsed;

    // Act
    const after = drawRosterRow(row({ id: "ws-2", current: true }), sc, "R");

    // Assert
    expect([rising(after), after.style.getPropertyValue(SELECTION_NUMBER_RISE.delayProperty)]).toEqual([
      true,
      `-${elapsed}ms`,
    ]);
  });
});

describe("the verb menu", () => {
  it("is drawn with the row, hidden until it is asked for", () => {
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    expect((drawn.querySelector(".sb-menu") as HTMLElement).hidden).toBe(true);
  });

  it("opens on the row's own control", async () => {
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    await click(drawn.querySelector(".sb-more") as Element);
    expect((drawn.querySelector(".sb-menu") as HTMLElement).hidden).toBe(false);
  });

  it("opens beside the row line, where the row's panel opens", async () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    document.body.append(drawn);
    const line = drawn.querySelector<HTMLElement>(":scope > .row")!;
    line.getBoundingClientRect = () => DOMRect.fromRect({ x: 0, y: 40, width: 220, height: 22 });
    // ACT
    await click(drawn.querySelector(".sb-more") as Element);
    // ASSERT
    const menu = drawn.querySelector<HTMLElement>(":scope > .sb-menu")!;
    expect([menu.style.left, menu.style.top]).toEqual(["220px", "40px"]);
  });

  it("cancels the panel a pointer resting on the line was about to open", async () => {
    // ARRANGE
    const sc = sidebarContext();
    const drawn = drawRosterRow(row({ id: "ws-1" }), sc, "R");
    const cancelled: string[] = [];
    sc.rowHover.cancelOpening = (id) => void cancelled.push(id);
    // ACT
    await click(drawn.querySelector(".sb-more") as Element);
    // ASSERT
    expect(cancelled).toEqual(["ws-1"]);
  });

  it("closes on a second click rather than stacking a second menu", async () => {
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    await click(drawn.querySelector(".sb-more") as Element);
    await click(drawn.querySelector(".sb-more") as Element);
    expect((drawn.querySelector(".sb-menu") as HTMLElement).hidden).toBe(true);
    expect(drawn.querySelectorAll(".sb-menu")).toHaveLength(1);
  });

  it("opens on a right-click of the row", () => {
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    drawn
      .querySelector(".row")
      ?.dispatchEvent(new MouseEvent("contextmenu", { bubbles: true }));
    expect((drawn.querySelector(".sb-menu") as HTMLElement).hidden).toBe(false);
  });

  it("does not select the workspace when the control is clicked", async () => {
    let calls = 0;
    const sc = sidebarContext(
      appContext({
        selectInEditor: () => {
          calls += 1;
          return SELECT_OK;
        },
      }),
    );
    const drawn = drawRosterRow(row({ id: "ws-1" }), sc, "R");
    await click(drawn.querySelector(".sb-more") as Element);
    expect(calls).toBe(0);
  });
});

describe("a malformed row", () => {
  it("refuses a row with no lifecycle at all", () => {
    const malformed = create(RosterRowSchema, {
      workspace: { workspace: { id: "ws-1", dir: "/w" } },
      name: { text: "one" },
      current: { current: false },
      finished: { finished: false },
      when: {},
      detail: {},
    });
    expect(() => drawRosterRow(malformed, sidebarContext(), "R")).toThrow(MalformedView);
  });

  it("refuses a row with no workspace", () => {
    const malformed = create(RosterRowSchema, {
      name: { text: "one" },
      status: { case: "ready", value: {} },
      current: { current: false },
      finished: { finished: false },
      when: {},
      detail: {},
    });
    expect(() => drawRosterRow(malformed, sidebarContext(), "R")).toThrow(MalformedView);
  });

  it("refuses a row with no name", () => {
    const malformed = create(RosterRowSchema, {
      workspace: { workspace: { id: "ws-1", dir: "/w" } },
      status: { case: "ready", value: {} },
      current: { current: false },
      finished: { finished: false },
      when: {},
      detail: {},
    });
    expect(() => drawRosterRow(malformed, sidebarContext(), "R")).toThrow(MalformedView);
  });

  it("refuses a row that does not state its highlight", () => {
    const malformed = create(RosterRowSchema, {
      workspace: { workspace: { id: "ws-1", dir: "/w" } },
      name: { text: "one" },
      status: { case: "ready", value: {} },
      finished: { finished: false },
      when: {},
      detail: {},
    });
    expect(() => drawRosterRow(malformed, sidebarContext(), "R")).toThrow(MalformedView);
  });

  it("refuses a row that does not state its receded styling", () => {
    const malformed = create(RosterRowSchema, {
      workspace: { workspace: { id: "ws-1", dir: "/w" } },
      name: { text: "one" },
      status: { case: "ready", value: {} },
      current: { current: false },
      when: {},
      detail: {},
    });
    expect(() => drawRosterRow(malformed, sidebarContext(), "R")).toThrow(MalformedView);
  });

  it("refuses a row with no when-column box", () => {
    const malformed = create(RosterRowSchema, {
      workspace: { workspace: { id: "ws-1", dir: "/w" } },
      name: { text: "one" },
      status: { case: "ready", value: {} },
      current: { current: false },
      finished: { finished: false },
      detail: {},
    });
    expect(() => drawRosterRow(malformed, sidebarContext(), "R")).toThrow(MalformedView);
  });

  it("refuses a row with no detail box", () => {
    const malformed = create(RosterRowSchema, {
      workspace: { workspace: { id: "ws-1", dir: "/w" } },
      name: { text: "one" },
      status: { case: "ready", value: {} },
      current: { current: false },
      finished: { finished: false },
      when: {},
    });
    expect(() => drawRosterRow(malformed, sidebarContext(), "R")).toThrow(MalformedView);
  });

  it("refuses a detail panel child with no workspace", () => {
    const malformed = row({ id: "ws-1", detail: { children: [{ name: "alpha" }] } });
    expect(() => drawRosterRow(malformed, sidebarContext(), "R")).toThrow(MalformedView);
  });

  it("refuses a child that is itself malformed", () => {
    const malformed = create(RosterRowSchema, {
      workspace: { workspace: { id: "ws-2", dir: "/w" } },
      name: { text: "two" },
      current: { current: false },
      finished: { finished: false },
      when: {},
      detail: {},
    });
    const parent = row({ id: "ws-1", children: [malformed] });
    expect(() => drawRosterFamily(openRow(parent), sidebarContext(), "R")).toThrow(MalformedView);
  });
});

describe("a when-column arm this build has never heard of", () => {
  it("is a malformed view, never a blank column", () => {
    expect(() =>
      drawRosterRowWhen(
        { shown: { case: "aFutureArm", value: {} } } as never,
        sidebarContext(),
        "R.when",
      ),
    ).toThrow(new MalformedView("R.when.shown", "arm 'aFutureArm' is not one this build can draw"));
  });
});

describe("the row menu toggle", () => {
  const TARGET = {
    sc: sidebarContext(),
    workspace: create(WorkspaceRefSchema, { id: "ws-1", dir: "/w/one" }),
    name: "one",
    kind: "workspace" as const,
  };

  it("reveals the menu the row owns", () => {
    // The menu stands beside the row's own line (row-menu.ts), so the row draws one.
    const ws = document.createElement("div");
    const line = document.createElement("div");
    line.className = "row";
    const menu = document.createElement("div");
    menu.className = "sb-menu";
    menu.hidden = true;
    ws.append(line, menu);
    toggleRowMenu(ws, TARGET);
    expect(menu.hidden).toBe(false);
  });

  it("leaves a nested row's menu alone, because the menu must be this row's own", () => {
    const ws = document.createElement("div");
    const child = document.createElement("div");
    const menu = document.createElement("div");
    menu.className = "sb-menu";
    menu.hidden = true;
    child.appendChild(menu);
    ws.appendChild(child);
    toggleRowMenu(ws, TARGET);
    expect(menu.hidden).toBe(true);
  });
});

describe("the detail panel opens on hover", () => {
  /**
   * Owner ruling, 2026-09-14: there is no chevron; hovering the row does what
   * opening the chevron did. NO REAL TIMERS — the two delays are advanced.
   */
  beforeEach(() => {
    vi.useFakeTimers();
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  it("opens nothing on a resting row", () => {
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    expect(drawn.classList.contains("open")).toBe(false);
  });

  it("does not open before the pointer has rested on the line for the open delay", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    // ACT
    lineOf(drawn).dispatchEvent(new MouseEvent("mouseenter"));
    vi.advanceTimersByTime(HOVER_OPEN_DELAY_MS - 1);
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(false);
  });

  it("opens once the pointer has rested on the line for the open delay", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    // ACT
    hoverIn(drawn);
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(true);
  });

  it("opens at once when the pointer reaches the duration", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    // ACT
    hoverDuration(drawn);
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(true);
  });

  it("stays open while the pointer moves from the duration to the rest of the line", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    hoverDuration(drawn);
    // ACT
    durationOf(drawn).dispatchEvent(new MouseEvent("mouseleave"));
    vi.runAllTimers();
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(true);
  });

  it("opens at once when the pointer reaches the ⋯", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    // ACT
    hoverMore(drawn);
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(true);
  });

  it("stays open while the pointer moves from the ⋯ to the rest of the line", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    hoverMore(drawn);
    // ACT
    moreOf(drawn).dispatchEvent(new MouseEvent("mouseleave"));
    vi.runAllTimers();
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(true);
  });

  it("opens a running turn's row like any other", () => {
    // ARRANGE
    const drawn = drawRosterRow(
      row({ id: "ws-1", when: { case: "turnRunning", value: { startedAtMs: BigInt(NOW) } } }),
      sidebarContext(),
      "R",
    );
    // ACT
    hoverIn(drawn);
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(true);
  });

  it("opens nothing for a pointer that crosses the line within the open delay", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    // ACT: the pointer crosses the row on its way somewhere else.
    lineOf(drawn).dispatchEvent(new MouseEvent("mouseenter"));
    vi.advanceTimersByTime(HOVER_OPEN_DELAY_MS - 1);
    hoverOut(drawn);
    vi.runAllTimers();
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(false);
  });

  it("opens nothing when the pointer rests on the panel alone", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    // ACT
    panelOf(drawn).dispatchEvent(new MouseEvent("mouseenter"));
    vi.runAllTimers();
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(false);
  });

  it("closes once the pointer has left the row and the grace has run out", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    hoverIn(drawn);
    // ACT
    hoverOut(drawn);
    vi.advanceTimersByTime(HOVER_CLOSE_GRACE_MS);
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(false);
  });

  it("is still open inside the grace, so the pointer can travel to the panel", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    hoverIn(drawn);
    // ACT
    hoverOut(drawn);
    vi.advanceTimersByTime(HOVER_CLOSE_GRACE_MS - 1);
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(true);
  });

  it("stays open while the pointer is inside the panel", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    hoverIn(drawn);
    hoverOut(drawn);
    // ACT: the pointer arrives in the panel before the grace runs out.
    panelOf(drawn).dispatchEvent(new MouseEvent("mouseenter"));
    vi.advanceTimersByTime(HOVER_CLOSE_GRACE_MS * 10);
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(true);
  });

  it("closes when the pointer leaves the panel too", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    hoverIn(drawn);
    hoverOut(drawn);
    panelOf(drawn).dispatchEvent(new MouseEvent("mouseenter"));
    // ACT
    panelOf(drawn).dispatchEvent(new MouseEvent("mouseleave"));
    vi.advanceTimersByTime(HOVER_CLOSE_GRACE_MS);
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(false);
  });

  it("opens only the child's panel for a pointer resting on a child row's line", () => {
    // ARRANGE
    const drawn = drawRosterFamily(openRow(row({ id: "ws-1", children: [row({ id: "ws-2" })] })), sidebarContext(), "R");
    const child = drawn.querySelector("[data-roster-row='ws-2']") as HTMLElement;
    // ACT
    hoverIn(child);
    // ASSERT
    expect([drawn.classList.contains("open"), child.classList.contains("open")]).toEqual([false, true]);
  });

  it("carries no native tooltip on the name, the status dot or the attention marker", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1", attention: true }), sidebarContext(), "R");
    // ACT
    const titled = [nameOf(drawn), dotOf(drawn), lineOf(drawn).querySelector(".sb-attn") as HTMLElement].map((el) =>
      el.hasAttribute("title"),
    );
    // ASSERT
    expect(titled).toEqual([false, false, false]);
  });

  describe.each([
    {
      name: "merged",
      make: () =>
        row({
          id: "ws-1",
          finished: true,
          status: { case: "merged", value: {} },
          when: { case: "merged", value: { atMs: BigInt(NOW) } },
          click: REVERT_CLICK,
        }),
    },
    { name: "backlogged", make: () => row({ id: "ws-1", when: { case: "backlogged", value: { atMs: BigInt(NOW) } }, click: SHOW_CLICK }) },
  ])("on a $name row, whose line is the trigger as everywhere", ({ make }) => {
    const listRow = (): HTMLElement => drawRosterRow(make(), sidebarContext(), "R");

    it("opens once the pointer has rested on the line for the open delay", () => {
      // ARRANGE
      const drawn = listRow();
      // ACT
      hoverIn(drawn);
      // ASSERT
      expect(drawn.classList.contains("open")).toBe(true);
    });

    it("opens at once when the pointer reaches the duration", () => {
      // ARRANGE
      const drawn = listRow();
      // ACT
      hoverDuration(drawn);
      // ASSERT
      expect(drawn.classList.contains("open")).toBe(true);
    });

    it("closes once the pointer has left the line and the grace has run out", () => {
      // ARRANGE
      const drawn = listRow();
      hoverIn(drawn);
      // ACT
      hoverOut(drawn);
      vi.advanceTimersByTime(HOVER_CLOSE_GRACE_MS);
      // ASSERT
      expect(drawn.classList.contains("open")).toBe(false);
    });
  });

  it("opens at once when the keyboard focus reaches the row", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    // ACT
    lineOf(drawn).dispatchEvent(new FocusEvent("focusin", { bubbles: true }));
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(true);
  });

  it("closes again when the focus leaves the row entirely", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    lineOf(drawn).dispatchEvent(new FocusEvent("focusin", { bubbles: true }));
    // ACT
    lineOf(drawn).dispatchEvent(
      new FocusEvent("focusout", { bubbles: true, relatedTarget: document.body }),
    );
    vi.advanceTimersByTime(HOVER_CLOSE_GRACE_MS);
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(false);
  });

  it("keeps the panel open while the focus moves BETWEEN the row's own controls", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    const line = lineOf(drawn);
    line.dispatchEvent(new FocusEvent("focusin", { bubbles: true }));
    // ACT
    line.dispatchEvent(
      new FocusEvent("focusout", { bubbles: true, relatedTarget: line.querySelector(".sb-more") }),
    );
    vi.advanceTimersByTime(HOVER_CLOSE_GRACE_MS);
    // ASSERT
    expect(drawn.classList.contains("open")).toBe(true);
  });

  it("still selects the workspace when the row itself is clicked", async () => {
    // ARRANGE
    vi.useRealTimers();
    let calls = 0;
    const sc = sidebarContext(
      appContext({
        selectInEditor: () => {
          calls += 1;
          return SELECT_OK;
        },
      }),
    );
    const drawn = drawRosterRow(row({ id: "ws-1" }), sc, "R");
    // ACT
    await click(lineOf(drawn));
    // ASSERT
    expect(calls).toBe(1);
  });
});

describe("the detail panel leaves the rail and stays inside the window", () => {
  // jsdom reports every rect as zero, so the rects this placement reads are
  // staged on the prototype and the window's size is stubbed — the same
  // arrangement the topbar reveal suite uses for the same reason.
  const rects = new Map<Element, DOMRect>();
  let original: typeof Element.prototype.getBoundingClientRect;

  const rect = boxRect;

  beforeEach(() => {
    rects.clear();
    // Captured to be ASSIGNED back in afterEach, never called off the reference.
    // eslint-disable-next-line @typescript-eslint/unbound-method -- see above
    original = Element.prototype.getBoundingClientRect;
    Element.prototype.getBoundingClientRect = function staged(this: Element): DOMRect {
      return rects.get(this) ?? rect({ left: 0, top: 0, width: 0, height: 0 });
    };
    vi.stubGlobal("innerWidth", 1000);
    vi.stubGlobal("innerHeight", 800);
  });

  afterEach(() => {
    Element.prototype.getBoundingClientRect = original;
    vi.unstubAllGlobals();
  });

  /** An expanded row whose line and panel have the staged rects given. */
  function expandedRow(line: DOMRect, panel: DOMRect): HTMLElement {
    const drawn = drawRosterRow(
      row({ id: "ws-1", detail: { branch: { name: "feat/rail" } } }),
      sidebarContext(appContext(), fakeTimers(), createSidebarView(), new Set(["ws-1"])),
      "R",
    );
    rects.set(drawn.querySelector(":scope > .row") as Element, line);
    rects.set(drawn.querySelector(":scope > .detail") as Element, panel);
    return drawn;
  }

  it("grows the panel out of the right edge of the row's own line", () => {
    // ARRANGE: a rail-width row at the window's left edge.
    const drawn = expandedRow(
      rect({ left: 8, top: 100, width: 190, height: 24 }),
      rect({ left: 0, top: 0, width: 320, height: 90 }),
    );
    // ACT
    placeRowDetail(drawn);
    // ASSERT: the line's own right, and its top.
    expect([panelOf(drawn).style.left, panelOf(drawn).style.top]).toEqual(["198px", "100px"]);
  });

  it("slides a panel that would run off the right edge back inside the window", () => {
    // ARRANGE: a row near the right edge, with a panel wider than what is left.
    const drawn = expandedRow(
      rect({ left: 880, top: 100, width: 110, height: 24 }),
      rect({ left: 0, top: 0, width: 320, height: 90 }),
    );
    // ACT
    placeRowDetail(drawn);
    // ASSERT: held one margin clear of the right edge, never cut off by it.
    expect(panelOf(drawn).style.left).toBe(`${1000 - REVEAL_MARGIN_PX - 320}px`);
  });

  it("slides a panel near the bottom edge up until it fits the window", () => {
    // ARRANGE: a row low in the window, with a tall panel.
    const drawn = expandedRow(
      rect({ left: 8, top: 700, width: 190, height: 24 }),
      rect({ left: 0, top: 0, width: 320, height: 400 }),
    );
    // ACT
    placeRowDetail(drawn);
    // ASSERT: held one margin clear of the bottom edge.
    expect(panelOf(drawn).style.top).toBe(`${800 - REVEAL_MARGIN_PX - 400}px`);
  });

  it("caps a panel taller than the window at the height the window leaves it", () => {
    // ARRANGE
    const drawn = expandedRow(
      rect({ left: 8, top: 300, width: 190, height: 24 }),
      rect({ left: 0, top: 0, width: 320, height: 2000 }),
    );
    // ACT
    placeRowDetail(drawn);
    // ASSERT: it scrolls inside itself rather than running past the bottom.
    expect(panelOf(drawn).style.maxHeight).toBe(`${800 - 2 * REVEAL_MARGIN_PX}px`);
  });

  it("measures the panel free of the cap the last placement applied", () => {
    // ARRANGE: a panel whose last placement capped it, measured as tall as
    // its natural height only once that cap is lifted.
    const drawn = expandedRow(
      rect({ left: 8, top: 700, width: 190, height: 24 }),
      rect({ left: 0, top: 0, width: 320, height: 90 }),
    );
    const panel = panelOf(drawn);
    panel.style.maxHeight = "50px";
    panel.getBoundingClientRect = (): DOMRect =>
      rect({ left: 0, top: 0, width: 320, height: panel.style.maxHeight === "" ? 400 : 90 });
    // ACT
    placeRowDetail(drawn);
    // ASSERT: placed by its natural 400px, not the capped 90px.
    expect(panel.style.top).toBe(`${800 - REVEAL_MARGIN_PX - 400}px`);
  });

  it("places a row that was drawn already expanded, once it is on the page", () => {
    // ARRANGE
    const drawn = expandedRow(
      rect({ left: 8, top: 40, width: 190, height: 24 }),
      rect({ left: 0, top: 0, width: 320, height: 90 }),
    );
    const host = document.createElement("div");
    host.appendChild(drawn);
    // ACT
    placeOpenRowDetails(host);
    // ASSERT
    expect(panelOf(drawn).style.top).toBe("40px");
  });

  it("leaves a finished row's panel unplaced", () => {
    // ARRANGE
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    const host = document.createElement("div");
    host.appendChild(drawn);
    // ACT
    placeOpenRowDetails(host);
    // ASSERT
    expect(panelOf(drawn).style.top).toBe("");
  });

  it("places the panel the moment the hover opens it", () => {
    // ARRANGE: a resting row, expanded by the hover rather than by the draw.
    vi.useFakeTimers();
    try {
      const drawn = drawRosterRow(
        row({ id: "ws-1", detail: { branch: { name: "feat/rail" } } }),
        sidebarContext(),
        "R",
      );
      rects.set(
        drawn.querySelector(":scope > .row") as Element,
        rect({ left: 8, top: 200, width: 190, height: 24 }),
      );
      rects.set(
        drawn.querySelector(":scope > .detail") as Element,
        rect({ left: 0, top: 0, width: 320, height: 90 }),
      );
      // ACT
      hoverIn(drawn);
      // ASSERT
      expect(panelOf(drawn).style.top).toBe("200px");
    } finally {
      vi.useRealTimers();
    }
  });
});

describe("the unread turn end under an idle_async row", () => {
  const nameOf = (drawn: HTMLElement): HTMLElement => drawn.querySelector(":scope > .row > .name") as HTMLElement;
  const paintOf = (drawn: HTMLElement, selector: string): string =>
    inRail(drawn, () => cascadedValue(drawn.querySelector(selector) as HTMLElement, "color"));
  const idle = { case: "idleAsync", value: {} } as const;

  // An unviewed idle_async row's name wears the tone of the turn end beneath
  // the background, never the background's yellow (owner ruling 2026-11-25,
  // name-tint.ts), resting at its dark breath since the background breathes.
  it.each([
    { name: "an unread done inks the name green", end: "done", tone: "tone-green" },
    { name: "an unread interrupted inks the name green", end: "interrupted", tone: "tone-green" },
    { name: "an unread failed turn inks the name turquoise", end: "turnFailed", tone: "tone-turquoise" },
  ] as const)("$name", ({ end, tone }) => {
    // Arrange, Act.
    const drawn = drawRosterRow(
      row({ id: "ws-1", status: idle, idleAsyncUnread: { turnEnd: { case: end, value: {} } } }),
      sidebarContext(),
      "R",
    );
    const name = nameOf(drawn);

    // Assert.
    expect([name.classList.contains("tinted"), name.classList.contains(tone), paintOf(drawn, ":scope > .row > .name")]).toEqual([true, true, "var(--name-dark)"]);
    expect(drawn.getAttribute("data-unread-turn-end")).toBe(end);
  });

  it("draws an unviewed idle_async row with no unread turn end at the resting ink", () => {
    // Arrange, Act.
    const name = nameOf(drawRosterRow(row({ id: "ws-1", status: idle }), sidebarContext(), "R"));

    // Assert.
    expect([name.classList.contains("tinted"), name.classList.contains("viewed")]).toEqual([false, false]);
  });

  it("keeps the status dot on the background's yellow", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(
      row({ id: "ws-1", status: idle, idleAsyncUnread: { turnEnd: { case: "done", value: {} } } }),
      sidebarContext(),
      "R",
    );

    // Assert.
    expect(paintOf(drawn, ":scope > .row > .st")).toBe("var(--async)");
  });

  it("leaves a viewed idle_async row's name at the viewed grey", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(row({ id: "ws-1", status: idle, viewed: true }), sidebarContext(), "R");

    // Assert.
    expect(paintOf(drawn, ":scope > .row > .name")).toBe("var(--muted)");
    expect(drawn.hasAttribute("data-unread-turn-end")).toBe(false);
  });

  it("draws the turn-end color on a backlogged row as on any other", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(
      row({ id: "ws-1", status: idle, idleAsyncUnread: { turnEnd: { case: "done", value: {} } }, click: SHOW_CLICK }),
      sidebarContext(),
      "R",
    );

    // Assert.
    expect([nameOf(drawn).classList.contains("tone-green"), drawn.getAttribute("data-unread-turn-end")]).toEqual([true, "done"]);
  });

  it("refuses the marker on any arm but idleAsync", () => {
    // Arrange.
    const bad = row({ id: "ws-1", status: { case: "done", value: {} }, idleAsyncUnread: { turnEnd: { case: "done", value: {} } } });

    // Act, Assert.
    expect(() => drawRosterRow(bad, sidebarContext(), "R")).toThrow(MalformedView);
  });

  it("refuses a marker that names no turn end", () => {
    // Arrange.
    const bad = row({ id: "ws-1", status: idle, idleAsyncUnread: {} });

    // Act, Assert.
    expect(() => drawRosterRow(bad, sidebarContext(), "R")).toThrow(MalformedView);
  });
});

describe("the row's display mode", () => {
  it("greys the NAME when the daemon carries the viewed marker", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(row({ id: "ws-1", viewed: true }), sidebarContext(), "R");

    // Assert.
    const name = drawn.querySelector(":scope > .row > .name") as HTMLElement;
    expect(name.classList.contains("viewed")).toBe(true);
  });

  it("leaves the NAME alone when it carries none", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");

    // Assert.
    const name = drawn.querySelector(":scope > .row > .name") as HTMLElement;
    expect(name.classList.contains("viewed")).toBe(false);
  });

  it("marks the whole row PARTIAL for the hook contract", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(row({ id: "ws-1", viewed: true }), sidebarContext(), "R");

    // Assert.
    expect(drawn.getAttribute("data-viewed")).toBe("true");
  });

  it("keeps the status dot's tone class in partial mode", () => {
    // Arrange: the mode says what the user has SEEN, never what the workspace
    // is doing -- the dot is what says that.
    const sc = sidebarContext();

    // Act.
    const full = drawRosterRow(row({ id: "ws-1", status: { case: "done", value: {} } }), sc, "R");
    const partial = drawRosterRow(
      row({ id: "ws-2", status: { case: "done", value: {} }, viewed: true }),
      sc,
      "R",
    );

    // Assert.
    const dot = (el: HTMLElement): string =>
      (el.querySelector(":scope > .row > .st") as HTMLElement).className;
    expect(dot(partial)).toBe(dot(full));
  });

  describe("the status dot's paint", () => {
    const paintOf = (drawn: HTMLElement, selector: string): string =>
      inRail(drawn, () => cascadedValue(drawn.querySelector(selector) as HTMLElement, "color"));

    it.each([
      { name: "a viewed done row's dot is green", status: "done", viewed: true, want: "var(--ok)" },
      { name: "an unviewed done row's dot is green", status: "done", viewed: false, want: "var(--ok)" },
    ] as const)("$name", ({ status, viewed, want }) => {
      // Arrange, Act.
      const drawn = drawRosterRow(row({ id: "ws-1", status: { case: status, value: {} }, viewed }), sidebarContext(), "R");

      // Assert.
      expect(paintOf(drawn, ":scope > .row > .st")).toBe(want);
    });

    it("paints a viewed interrupted row's dot as an unviewed one", () => {
      // Arrange, Act.
      const at = (viewed: boolean): HTMLElement =>
        drawRosterRow(row({ id: "ws-1", status: { case: "interrupted", value: {} }, viewed }), sidebarContext(), "R");

      // Assert.
      expect(paintOf(at(true), ":scope > .row > .st")).toBe(paintOf(at(false), ":scope > .row > .st"));
    });

    it("paints a viewed row's name grey while its dot keeps its tone", () => {
      // Arrange, Act.
      const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "done", value: {} }, viewed: true }), sidebarContext(), "R");

      // Assert.
      expect(paintOf(drawn, ":scope > .row > .name")).toBe("var(--muted)");
    });

    it("holds a running turn's name at its tone", () => {
      // Arrange, Act.
      const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "thinking", value: {} }, when: { case: "turnRunning", value: { startedAtMs: 1n } } }), sidebarContext(), "R");

      // Assert.
      expect(drawn.querySelector(":scope > .row > .name")?.classList.contains("tinted")).toBe(true);
    });

    it.each([
      ["draws a sync-merging row's name red", "merging", false],
      ["draws a sync merge's own turn's name red", "thinking", false],
    ] as const)("%s", (_name, status, viewed) => {
      // Arrange, Act.
      const drawn = drawRosterRow(
        row({ id: "ws-1", status: { case: status, value: {} }, viewed, when: { case: "syncMerging", value: { startedAtMs: 1n } } }),
        sidebarContext(),
        "R",
      );
      const name = drawn.querySelector<HTMLElement>(":scope > .row > .name")!;

      // Assert.
      expect([name.classList.contains("tinted"), name.classList.contains("tone-red")]).toEqual([true, true]);
    });

    it.each([false, true])("greys the name of a sync merge waiting in the queue (viewed %s) beside its purple mark", (viewed) => {
      // Arrange, Act.
      const drawn = drawRosterRow(
        row({ id: "ws-1", status: { case: "mergeQueued", value: {} }, viewed, when: { case: "syncMerging", value: { startedAtMs: 1n } } }),
        sidebarContext(),
        "R",
      );
      const name = drawn.querySelector<HTMLElement>(":scope > .row > .name")!;

      // Assert.
      expect([name.classList.contains("viewed"), name.classList.contains("tinted"), drawn.querySelector(":scope > .row > .st")?.classList.contains("tone-purple")]).toEqual([true, false, true]);
    });

    it("holds a viewed running turn's name at its red", () => {
      // Arrange, Act.
      const drawn = drawRosterRow(
        row({ id: "ws-1", status: { case: "thinking", value: {} }, viewed: true, when: { case: "turnRunning", value: { startedAtMs: 1n } } }),
        sidebarContext(),
        "R",
      );
      const name = nameOf(drawn);

      // Assert.
      expect([name.classList.contains("tinted"), name.classList.contains("viewed"), drawn.getAttribute("data-viewed")]).toEqual([true, false, "true"]);
    });

    it("holds an ended turn's name at its tone however long ago it ended", () => {
      // Arrange, Act.
      const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "done", value: {} }, when: { case: "noTurnRunning", value: { lastTurnEndedAtMs: 1n } } }), sidebarContext(), "R");
      const name = drawn.querySelector<HTMLElement>(":scope > .row > .name")!;

      // Assert.
      expect([name.classList.contains("tinted"), name.getAttribute("style")]).toEqual([true, null]);
    });

    it("draws a viewed row's name at the viewed grey, untinted", () => {
      // Arrange, Act.
      const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "done", value: {} }, viewed: true, when: { case: "noTurnRunning", value: { lastTurnEndedAtMs: 1n } } }), sidebarContext(), "R");
      const name = drawn.querySelector<HTMLElement>(":scope > .row > .name")!;

      // Assert.
      expect([name.classList.contains("viewed"), name.classList.contains("tinted")]).toEqual([true, false]);
    });

    it("holds a cold-gated row's struck name at its tone until it is viewed", () => {
      // Arrange, Act.
      const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "coldGate", value: {} } }), sidebarContext(), "R");
      const name = drawn.querySelector<HTMLElement>(":scope > .row > .name")!;

      // Assert.
      expect([name.classList.contains("cold-gated"), name.classList.contains("tinted")]).toEqual([true, true]);
    });

    it("paints an unviewed row's name in its status tone", () => {
      // Arrange, Act.
      const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "done", value: {} } }), sidebarContext(), "R");

      // Assert.
      expect(paintOf(drawn, ":scope > .row > .name")).toBe("var(--name-tone)");
    });

    it("paints a toneless unviewed row's name in the repository headers' ink", () => {
      // Arrange, Act.
      const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "none", value: {} } }), sidebarContext(), "R");

      // Assert.
      expect(paintOf(drawn, ":scope > .row > .name")).toBe("var(--repo-head-expanded)");
    });

    it.each([
      { viewed: false, want: "var(--name-tone)" },
      { viewed: true, want: "color-mix(in srgb, var(--muted) 55%, transparent)" },
    ])("paints a cold-gate name $want when viewed is $viewed", ({ viewed, want }) => {
      // Arrange, Act.
      const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "coldGate", value: {} }, viewed }), sidebarContext(), "R");

      // Assert.
      expect(paintOf(drawn, ":scope > .row > .name")).toBe(want);
    });

    it("leaves an unviewed child's dot green under a viewed parent", () => {
      // Arrange, Act.
      const drawn = drawRosterFamily(
        openRow(
          row({
            id: "parent",
            status: { case: "done", value: {} },
            viewed: true,
            children: [row({ id: "child", status: { case: "done", value: {} } })],
          }),
        ),
        sidebarContext(),
        "R",
      );

      // Assert.
      expect(paintOf(drawn, ".kids .st")).toBe("var(--ok)");
    });
  });

  it("draws PARTIAL on the push that changes the status when the marker is set", () => {
    // Arrange: the row was last drawn FULL at idle_async.
    const sc = sidebarContext();
    drawRosterRow(row({ id: "ws-1", status: { case: "idleAsync", value: {} } }), sc, "R");

    // Act: the detached work ended and the daemon says the result is read.
    const drawn = drawRosterRow(
      row({ id: "ws-1", status: { case: "done", value: {} }, viewed: true }),
      sc,
      "R",
    );

    // Assert: the daemon resolves the marker with the status, so the page
    // draws what the wire says.
    const name = drawn.querySelector(":scope > .row > .name") as HTMLElement;
    expect(name.classList.contains("viewed")).toBe(true);
  });
});

describe("the reviving shimmer", () => {
  it("shimmers the NAME while the daemon carries the reviving marker", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(row({ id: "ws-1", reviving: true }), sidebarContext(), "R");

    // Assert.
    const name = drawn.querySelector(":scope > .row > .name") as HTMLElement;
    expect(name.classList.contains("reviving")).toBe(true);
  });

  it("draws a reviving name's ink box, which carries the band", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(row({ id: "ws-1", reviving: true }), sidebarContext(), "R");

    // Assert.
    const name = drawn.querySelector(":scope > .row > .name") as HTMLElement;
    expect(name.querySelectorAll(":scope > .name-ink")).toHaveLength(1);
  });

  it("leaves the NAME still once the marker is gone", () => {
    // Arrange, Act: the daemon lowered the marker when the revival ended.
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");

    // Assert.
    const name = drawn.querySelector(":scope > .row > .name") as HTMLElement;
    expect(name.classList.contains("reviving")).toBe(false);
  });

  it("marks the whole row reviving for the hook contract", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(row({ id: "ws-1", reviving: true }), sidebarContext(), "R");

    // Assert.
    expect(drawn.getAttribute("data-reviving")).toBe("true");
  });

  it("leaves the status dot's tone untouched while reviving", () => {
    // Arrange: the marker is not a status arm.
    const sc = sidebarContext();

    // Act.
    const still = drawRosterRow(row({ id: "ws-1" }), sc, "R");
    const reviving = drawRosterRow(row({ id: "ws-2", reviving: true }), sc, "R");

    // Assert.
    const dot = (el: HTMLElement): string =>
      (el.querySelector(":scope > .row > .st") as HTMLElement).className;
    expect(dot(reviving)).toBe(dot(still));
  });

  it("keeps the viewed mode alongside the shimmer", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(
      row({ id: "ws-1", viewed: true, reviving: true }),
      sidebarContext(),
      "R",
    );

    // Assert: the two markers are independent.
    const name = drawn.querySelector(":scope > .row > .name") as HTMLElement;
    expect(name.classList.contains("viewed")).toBe(true);
  });
});

describe("the durable last-selected instant", () => {
  it("draws a row carrying it exactly as the same row without it", () => {
    // Arrange: the instant is an ordering fact for clients, never drawn.
    const plain = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");

    // Act.
    const stamped = drawRosterRow(
      row({ id: "ws-1", lastSelectedAtMs: 1756400000000n }),
      sidebarContext(),
      "R",
    );

    // Assert.
    expect(stamped.outerHTML).toBe(plain.outerHTML);
  });
});

describe("the row's drawn status is recorded", () => {
  /** The sidebar.drawn-status records a capture holds, in order. */
  async function drawnStatuses(capture: LogCapture) {
    capture.logger.flush();
    await Promise.resolve();
    return capture.sent
      .filter((record) => record.operation === "sidebar.drawn-status")
      .map((record) => record.context as Record<string, unknown>);
  }

  it("records the arm a row draws, keyed by its workspace", async () => {
    // Arrange
    const capture = captureLogRecords();
    // Act
    drawRosterRow(row({ id: "ws-1", status: { case: "thinking", value: {} } }), sidebarContext(), "R");
    // Assert
    expect(await drawnStatuses(capture)).toEqual([
      expect.objectContaining({ key: "ws-1", arm: "thinking", source: "daemon" }),
    ]);
  });

  it("records nothing when a redraw draws the row's same arm", async () => {
    // Arrange
    const capture = captureLogRecords();
    const sc = sidebarContext();
    drawRosterRow(row({ id: "ws-1", status: { case: "thinking", value: {} } }), sc, "R");
    // Act
    drawRosterRow(row({ id: "ws-1", status: { case: "thinking", value: {} } }), sc, "R");
    // Assert
    expect(await drawnStatuses(capture)).toHaveLength(1);
  });

  it("records a row whose arm changed with the arm it drew before", async () => {
    // Arrange
    const capture = captureLogRecords();
    const sc = sidebarContext();
    drawRosterRow(row({ id: "ws-1", status: { case: "thinking", value: {} } }), sc, "R");
    // Act
    drawRosterRow(row({ id: "ws-1", status: { case: "severed", value: {} } }), sc, "R");
    // Assert
    expect((await drawnStatuses(capture)).at(-1)).toEqual(
      expect.objectContaining({ arm: "severed", previous_arm: "thinking" }),
    );
  });
});

describe("a merge that landed today", () => {
  const mergedRow = (atMs: number, sc = sidebarContext()): HTMLElement =>
    drawRosterRow(
      row({ id: "ws-1", status: { case: "merged", value: {} }, when: { case: "merged", value: { atMs: BigInt(atMs) } } }),
      sc,
      "R",
    );

  it.each([
    { name: "the same instant", at: () => NOW, now: () => NOW, want: true },
    { name: "local midnight that began today", at: startOfToday, now: () => NOW, want: true },
    { name: "the last millisecond of yesterday", at: () => startOfToday() - 1, now: () => NOW, want: false },
    { name: "a merge seen again after midnight", at: () => NOW, now: startOfTomorrow, want: false },
  ])("decides $name by the local calendar date", ({ at, now, want }) => {
    // Act + Assert
    expect(mergedToday(at(), now())).toBe(want);
  });

  it("draws no gutter on the row", () => {
    // Act
    const drawn = mergedRow(NOW - 60_000);
    // Assert
    expect(drawn.querySelector(".row")?.classList.length).toBe(1);
  });

  it("registers only the age's tick as a teardown", () => {
    // Arrange
    const sc = sidebarContext();
    // Act
    mergedRow(NOW, sc);
    // Assert
    expect(sc.disposers.length).toBe(1);
  });
});

describe("the one-shot mark", () => {
  it.each(["submitting", "thinking", "clearing"] as const)("draws a breathing target in place of the %s mark", (arm) => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: arm, value: {} }, oneShot: true }), sidebarContext(), "R");
    expect([dotOf(drawn).getAttribute("data-glyph"), dotOf(drawn).innerHTML]).toEqual(["target", drawnPicture("target")]);
  });

  it.each(["compacting", "done", "idleAsync", "permission", "question", "coldGate", "mergeQueued", "merging", "mergeFailed"] as const)(
    "draws a one-shot's own %s mark",
    (arm) => {
      const drawn = drawRosterRow(row({ id: "ws-1", status: { case: arm, value: {} }, oneShot: true }), sidebarContext(), "R");
      expect(dotOf(drawn).outerHTML).toBe(drawStatusMark(arm, "R.status", NO_MARKERS).outerHTML);
    },
  );

  // A member drew the target in place of its dot (stage 10 recheck, 0.652.1):
  // the one-shots space's header alone draws it (owner ruling B22).
  it.each([
    ["a working one-shot inside the one-shots space draws its ordinary dot", true, true, "dot"],
    ["a working one-shot placed outside the space draws the target", true, false, "target"],
    ["a working row inside the space that is no one-shot draws its ordinary dot", false, true, "dot"],
  ] as const)("%s", (_name, oneShot, oneShotsMember, want) => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "thinking", value: {} }, oneShot, oneShotsMember }), sidebarContext(), "R");
    expect(dotOf(drawn).getAttribute("data-glyph")).toBe(want);
  });

  it("draws the target on a member from a daemon that sends no member marker", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "thinking", value: {} }, oneShot: true }), sidebarContext(), "R");
    expect(dotOf(drawn).getAttribute("data-glyph")).toBe("target");
  });

  it("draws the plain dot for a thinking row that is no one-shot", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "thinking", value: {} } }), sidebarContext(), "R");
    expect(dotOf(drawn).getAttribute("data-glyph")).toBe("dot");
  });

  it("answers true for a one-shot mark that is there", () => {
    const mark = row({ id: "ws-1", oneShot: true }).oneShot;
    expect(mark).toBeDefined();
    expect(drawRosterRowOneShot(mark!, "R.oneShot")).toBe(true);
  });
});

// AN ASYNC MERGE OF THE WORKSPACE'S OWN BRANCH (owner request, 2026-10-13):
// the NAME keeps the workspace's own status color and only a plain dot gives
// way to the purple merge glyph; every other mark outranks it.
describe("the async-merging marker", () => {

  it("draws no purple ink on a row with no async merge", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "ready", value: {} } }), sidebarContext(), "R");
    expect(dotOf(drawn).classList.contains("ink-purple")).toBe(false);
  });

});

// A PAUSED QUEUE (owner ruling, 2026-10-14; amber per owner request
// 2026-10-25): the merge indicator takes the paused amber and
// the name stops breathing for the merge, keeping its color.
describe("the merge-paused marker", () => {

  it("inks amber a paused merging row's glyph", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "merging", value: {} }, mergePaused: true }), sidebarContext(), "R");
    expect(dotOf(drawn).classList.contains("ink-amber")).toBe(true);
  });

  it("stops a paused merging row's name breathing", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "merging", value: {} }, mergePaused: true }), sidebarContext(), "R");
    expect(nameOf(drawn).classList.contains("breathes")).toBe(false);
  });

  it("keeps a paused merging row's purple tone", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "merging", value: {} }, mergePaused: true }), sidebarContext(), "R");
    expect([drawn.classList.contains("tone-purple"), dotOf(drawn).classList.contains("tone-purple")]).toEqual([true, true]);
  });

  it("inks amber a paused merge_queued row's glyph", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "mergeQueued", value: {} }, mergePaused: true }), sidebarContext(), "R");
    expect([dotOf(drawn).classList.contains("ink-amber"), dotOf(drawn).classList.contains("ink-purple")]).toEqual([true, false]);
  });

  it("answers true for a merge-paused marker that is there", () => {
    const mark = row({ id: "ws-1", mergePaused: true }).mergePaused;
    expect(mark).toBeDefined();
    expect(drawRosterRowMergePaused(mark!, "R.mergePaused")).toBe(true);
  });
});

describe("a row carrying the merge-turn marker", () => {
  it("draws the purple exchange glyph on a thinking row whose dot is purple and whose name is red and breathes", () => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "thinking", value: {} }, mergeTurn: true }), sidebarContext(), "R");
    expect([
      dotOf(drawn).getAttribute("data-glyph"),
      dotOf(drawn).classList.contains("ink-purple"),
      drawn.classList.contains("tone-purple"),
      nameOf(drawn).classList.contains("tone-red"),
      nameOf(drawn).classList.contains("breathes"),
    ]).toEqual(["exchange", true, true, true, true]);
  });

  it("answers true for a merge-turn marker that is there", () => {
    const mark = row({ id: "ws-1", mergeTurn: true }).mergeTurn;
    expect(mark).toBeDefined();
    expect(drawRosterRowMergeTurn(mark!, "R.mergeTurn")).toBe(true);
  });
});

// ONE ROW IN EVERY LIST (owner rulings A1 and A2, 2026-12-04): a backlogged
// or merged row is drawn as an open one is, from what it carries; only its
// click differs, and the row states it.
describe("one row in every list", () => {
  const CLICKS = [
    { name: "an open row", click: undefined },
    { name: "a backlogged row", click: SHOW_CLICK },
    { name: "a finished row", click: REOPEN_CLICK },
    { name: "a merged row", click: REVERT_CLICK },
  ];

  /** The classes of ROW's line's parts, in order: the shape of the line, whatever text it holds. */
  const lineShape = (drawn: HTMLElement): string[] =>
    [...(drawn.querySelector(":scope > .row") as HTMLElement).children].map((child) => child.className);

  it.each(CLICKS.slice(1))("draws $name's line part for part as an open row's", ({ click }) => {
    const status = { case: "thinking", value: {} } as const;
    const open = drawRosterRow(row({ id: "ws-1", status }), sidebarContext(), "R");
    const other = drawRosterRow(row({ id: "ws-1", status, click }), sidebarContext(), "R");
    expect(lineShape(other)).toEqual(lineShape(open));
  });

  it.each(CLICKS)("draws the status mark on $name", ({ click }) => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "thinking", value: {} }, click }), sidebarContext(), "R");
    expect(drawn.querySelector(".st")).not.toBeNull();
  });

  it.each(CLICKS)("wears the status color on $name", ({ click }) => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "severed", value: {} }, click }), sidebarContext(), "R");
    expect(drawn.classList.contains("tone-blue")).toBe(true);
  });

  it.each(CLICKS)("keeps a cold gate's arm on $name for its strike", ({ click }) => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "coldGate", value: {} }, click }), sidebarContext(), "R");
    expect(drawn.getAttribute("data-arm")).toBe("coldGate");
  });

  it.each(CLICKS)("draws the empty gutter and number slots on $name", ({ click }) => {
    const drawn = drawRosterRow(row({ id: "ws-1", click }), sidebarContext(), "R");
    expect([drawn.querySelector(".sb-gutter")?.textContent, drawn.querySelector(".sb-num")?.textContent]).toEqual(["", ""]);
  });

  it.each(CLICKS)("greys a viewed name on $name", ({ click }) => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "done", value: {} }, viewed: true, click }), sidebarContext(), "R");
    expect(drawn.hasAttribute("data-viewed")).toBe(true);
  });

  it.each(CLICKS)("draws the attention marker on $name", ({ click }) => {
    const drawn = drawRosterRow(row({ id: "ws-1", attention: true, click }), sidebarContext(), "R");
    expect([drawn.querySelector(".sb-attn") !== null, drawn.hasAttribute("data-attention")]).toEqual([true, true]);
  });

  it.each(CLICKS)("draws the reviving shimmer on $name", ({ click }) => {
    const drawn = drawRosterRow(row({ id: "ws-1", reviving: true, click }), sidebarContext(), "R");
    expect(drawn.querySelector(".name")?.classList.contains("reviving")).toBe(true);
  });

  it.each(CLICKS)("draws $name's name with no strike at a cold gate", ({ click }) => {
    const drawn = drawRosterRow(row({ id: "ws-1", status: { case: "coldGate", value: {} }, click }), sidebarContext(), "R");
    expect(inRail(drawn, () => cascadedValue(drawn.querySelector(":scope > .row > .name") as HTMLElement, "text-decoration"))).not.toContain(
      "line-through",
    );
  });

  it.each([
    { name: "a finished row recedes", finished: true, click: REVERT_CLICK, want: true },
    { name: "a backlogged row does not recede", finished: false, click: SHOW_CLICK, want: false },
    { name: "an open row does not recede", finished: false, click: undefined, want: false },
  ])("$name", ({ finished, click, want }) => {
    const drawn = drawRosterRow(row({ id: "ws-1", finished, click }), sidebarContext(), "R");
    expect(drawn.classList.contains("receded")).toBe(want);
  });

  it("recedes at 0.55", () => {
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    expect(inRail(drawn, (rail) => cascadedValue(rail, "--receded-opacity"))).toBe("0.55");
  });

  it.each([
    { name: "an open row", finished: false, row: "1", when: "var(--receded-opacity)" },
    { name: "a receded row", finished: true, row: "1", when: "var(--receded-opacity)" },
  ] as const)("draws $name's when-column at the one receded grey", ({ finished, row: rowOpacity, when }) => {
    // Arrange
    const drawn = drawRosterRow(row({ id: "ws-1", finished }), sidebarContext(), "R");
    // Act
    const opacities = inRail(drawn, () => [
      cascadedValue(drawn.querySelector(":scope > .row") as HTMLElement, "opacity") || "1",
      cascadedValue(drawn.querySelector(":scope > .row > .when") as HTMLElement, "opacity") || "1",
    ]);
    // Assert: the row's and the column's opacities compound to the receded one exactly once.
    expect(opacities).toEqual([rowOpacity, when]);
  });

  it.each<{ name: string; when: MessageInitShape<typeof RosterRowWhenSchema>["shown"]; want: string }>([
    { name: "a turn running", when: { case: "turnRunning", value: { startedAtMs: BigInt(NOW - 65_000) } }, want: "var(--when-counting-opacity)" },
    { name: "a sync merge", when: { case: "syncMerging", value: { startedAtMs: BigInt(NOW - 65_000) } }, want: "var(--when-counting-opacity)" },
    { name: "no turn running", when: { case: "noTurnRunning", value: {} }, want: "var(--receded-opacity)" },
  ])("draws an open row's when-column with $name at $want", ({ when, want }) => {
    // Arrange
    const drawn = drawRosterRow(row({ id: "ws-1", when }), sidebarContext(), "R");
    // Act
    const opacity = inRail(drawn, () => cascadedValue(drawn.querySelector(":scope > .row > .when") as HTMLElement, "opacity"));
    // Assert
    expect(opacity).toBe(want);
  });

  it("lifts a counting when-column to 0.75", () => {
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");
    expect(inRail(drawn, (rail) => cascadedValue(rail, "--when-counting-opacity"))).toBe("0.75");
  });
});

describe("appendRowKids", () => {
  it("draws each visible child into one kids box, in order", () => {
    // Arrange
    const ws = document.createElement("div");
    const parent = row({ id: "ws-1", children: [row({ id: "ws-2" }), row({ id: "ws-3" })] });

    // Act
    appendRowKids(ws, { children: openRow(parent).children }, "row", (child, childPath) => drawRosterFamily(child, sidebarContext(), childPath), selectsNothing);

    // Assert
    expect([...ws.querySelectorAll(":scope > .kids > [data-roster-row]")].map((el) => el.getAttribute("data-roster-row"))).toEqual([
      "ws-2",
      "ws-3",
    ]);
  });

  it("hands each child its path under the parent's", () => {
    // Arrange
    const paths: string[] = [];
    const parent = row({ id: "ws-1", children: [row({ id: "ws-2" })] });

    // Act
    appendRowKids(document.createElement("div"), { children: openRow(parent).children }, "row", (child, childPath) => {
      paths.push(childPath);
      return document.createElement("div");
    }, selectsNothing);

    // Assert
    expect(paths).toEqual(["row.children[0]"]);
  });

  it("draws no kids box for a row with no visible child", () => {
    // Arrange
    const ws = document.createElement("div");

    // Act
    appendRowKids(ws, {}, "row", () => document.createElement("div"), selectsNothing);

    // Assert
    expect(ws.querySelector(".kids")).toBeNull();
  });

  it("hands each block row its path under the parent's block", () => {
    // Arrange
    const paths: string[] = [];
    const parent = withRepositoryBlocks(openRow(row({ id: "ws-1" })), [{ repo: "repo-beta", rows: [row({ id: "ws-2" })] }]);

    // Act
    appendRowKids(document.createElement("div"), parent, "row", (child, childPath) => {
      paths.push(childPath);
      return document.createElement("div");
    }, selectsNothing);

    // Assert
    expect(paths).toEqual(["row.repositoryBlocks[0].rows[0]"]);
  });

  it("draws a kids box for a row whose only kin is a block", () => {
    // Arrange
    const ws = document.createElement("div");
    const parent = withRepositoryBlocks(openRow(row({ id: "ws-1" })), [{ repo: "repo-beta", rows: [row({ id: "ws-2" })] }]);

    // Act
    appendRowKids(ws, parent, "row", (child, childPath) => drawRosterFamily(child, sidebarContext(), childPath), selectsNothing);

    // Assert
    expect(ws.querySelector(`:scope > .kids > .${REPOSITORY_BLOCK_CLASS} > [data-roster-row='ws-2']`)).not.toBeNull();
  });
});

describe("the tab number slot", () => {
  it("leads an open row's line with its empty gutter slot, then an empty number slot, then the status mark", () => {
    // Act
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");

    // Assert
    const line = drawn.querySelector(":scope > .row")!;
    expect([
      line.children[0].className,
      line.children[0].hasAttribute("data-recency"),
      line.children[1].className,
      line.children[1].textContent,
      line.children[2].classList.contains("st"),
    ]).toEqual(["sb-gutter", false, "sb-num", "", true]);
  });
});

// AN OPEN OWNED PULL REQUEST INKS THE DURATION GREEN (owner request,
// 2026-11-19): the open section's when-column takes the green the `ready` arm
// paints the rest of the row, at full strength, in every list.
describe("the open owned pull request's duration", () => {
  const paintOf = (drawn: HTMLElement): [string, string] =>
    inRail(drawn, () => [
      cascadedValue(durationOf(drawn), "color"),
      cascadedValue(durationOf(drawn), "opacity") || "1",
    ]);

  it("inks an open row's duration green at full strength", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(row({ id: "ws-1", openOwnedPullRequest: true }), sidebarContext(), "R");

    // Assert.
    expect([durationOf(drawn).hasAttribute("data-open-owned-pull-request"), ...paintOf(drawn)]).toEqual([
      true,
      "var(--ok)",
      "1",
    ]);
  });

  it("inks the duration in the green the ready arm paints the row", () => {
    // Arrange.
    const drawn = drawRosterRow(row({ id: "ws-1", openOwnedPullRequest: true }), sidebarContext(), "R");
    const ready = document.createElement("span");
    ready.className = toneClass(rosterStatusColor("ready"));
    drawn.appendChild(ready);

    // Act.
    const [duration, tone] = inRail(drawn, () => [cascadedValue(durationOf(drawn), "color"), cascadedValue(ready, "color")]);

    // Assert.
    expect(duration).toBe(tone);
  });

  it("inks a counting duration green too", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(
      row({ id: "ws-1", openOwnedPullRequest: true, when: { case: "turnRunning", value: { startedAtMs: BigInt(NOW) } } }),
      sidebarContext(),
      "R",
    );

    // Assert.
    expect(paintOf(drawn)).toEqual(["var(--ok)", "1"]);
  });

  it("leaves the duration grey for a row without the marker", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");

    // Assert.
    expect([durationOf(drawn).hasAttribute("data-open-owned-pull-request"), paintOf(drawn)[0]]).toEqual([false, "var(--muted)"]);
  });

  it.each([
    { name: "a backlogged row", click: SHOW_CLICK },
    { name: "a merged row", click: REVERT_CLICK },
  ])("inks $name's duration as any other's", ({ click }) => {
    // Arrange, Act.
    const drawn = drawRosterRow(row({ id: "ws-1", openOwnedPullRequest: true, click }), sidebarContext(), "R");

    // Assert.
    expect(drawn.querySelector(".when")!.hasAttribute("data-open-owned-pull-request")).toBe(true);
  });
});

describe("the context-heat ink on the duration", () => {
  it("inks the duration with the topbar chip's color for the window fill", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(row({ id: "ws-1", contextHeat: 0.55 }), sidebarContext(), "R");

    // Assert.
    expect([durationOf(drawn).hasAttribute("data-context-heat"), durationOf(drawn).style.color]).toEqual([
      true,
      expectedColor(contextFigureColor(0.55)),
    ]);
  });

  it("leaves the duration's ordinary ink when the marker is absent", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(row({ id: "ws-1" }), sidebarContext(), "R");

    // Assert.
    expect([durationOf(drawn).hasAttribute("data-context-heat"), durationOf(drawn).style.color]).toEqual([false, ""]);
  });

  it("wins over the green an open pull request gives", () => {
    // Arrange, Act.
    const drawn = drawRosterRow(row({ id: "ws-1", contextHeat: 0.95, openOwnedPullRequest: true }), sidebarContext(), "R");

    // Assert.
    expect(durationOf(drawn).style.color).toBe(expectedColor(contextFigureColor(0.95)));
  });

  it.each([
    { name: "a backlogged row", click: SHOW_CLICK },
    { name: "a merged row", click: REVERT_CLICK },
  ])("inks $name's duration as any other's", ({ click }) => {
    // Arrange, Act.
    const drawn = drawRosterRow(row({ id: "ws-1", contextHeat: 0.5, click }), sidebarContext(), "R");

    // Assert.
    expect([drawn.querySelector<HTMLElement>(".when")!.hasAttribute("data-context-heat"), drawn.querySelector<HTMLElement>(".when")!.style.color]).toEqual([
      true,
      expectedColor(contextFigureColor(0.5)),
    ]);
  });

  it("refuses a fill outside [0, 1] rather than painting it", () => {
    // Arrange, Act, Assert.
    expect(() => drawRosterRow(row({ id: "ws-1", contextHeat: 1.5 }), sidebarContext(), "R")).toThrow();
  });
});

/** A color as the DOM reports it after assignment, so equal colors compare equal. */
function expectedColor(color: string): string {
  const probe = document.createElement("span");
  probe.style.color = color;
  return probe.style.color;
}

describe("the row's shift-click", () => {
  afterEach(() => document.body.replaceChildren());

  /** Click DRAWN's line, shifted when SHIFT. */
  const clickLine = (drawn: HTMLElement, shift: boolean): void => {
    lineOf(drawn).dispatchEvent(new MouseEvent("click", { bubbles: true, shiftKey: shift }));
  };

  it("selects with the number keys narrowed", async () => {
    // Arrange
    const { first, sc } = clickRecording();
    const drawn = drawRosterFamily(parent(false), sc, "R");
    document.body.appendChild(drawn);
    // Act
    clickLine(drawn, true);
    // Assert
    expect(await first).toBe("select ws-1 narrowed");
  });

  it("asks no narrowing on a plain click", async () => {
    // Arrange
    const { first, sc } = clickRecording();
    const drawn = drawRosterFamily(parent(false), sc, "R");
    document.body.appendChild(drawn);
    // Act
    clickLine(drawn, false);
    // Assert
    expect(await first).toBe("select ws-1");
  });

  it("narrows on the selected parent row, and never folds it", async () => {
    // Arrange
    const { first, calls, sc } = clickRecording();
    const drawn = drawRosterFamily(parent(true), sc, "R");
    document.body.appendChild(drawn);
    // Act
    clickLine(drawn, true);
    // Assert
    expect([await first, calls, drawn.classList.contains("folded")]).toEqual(["select ws-1 narrowed", ["select ws-1 narrowed"], false]);
  });
});

describe("a backlogged or merged row's key number", () => {
  /** The number slot of DRAWN. */
  const slotOf = (drawn: HTMLElement): HTMLElement => lineOf(drawn).querySelector(".sb-num") as HTMLElement;

  it("paints a backlogged row's key number in the tab number's slot", () => {
    const drawn = drawRosterFamily(create(RosterBacklogRowSchema, { row: row({ id: "ws-b" }), keyNumber: { number: 2 } }), sidebarContext(), "B");
    expect([slotOf(drawn).textContent, slotOf(drawn).getAttribute("data-tab-number")]).toEqual(["2", "2"]);
  });

  it("paints a merged row's key number as given, out of sequence included", () => {
    const merged = row({ id: "ws-m", finished: true, status: { case: "merged", value: {} } });
    const drawn = drawRosterFamily(create(RosterMergedRowSchema, { row: merged, keyNumber: { number: 7 } }), sidebarContext(), "M");
    expect(slotOf(drawn).textContent).toBe("7");
  });

  it.each([
    ["backlogged", () => create(RosterBacklogRowSchema, { row: row({ id: "ws-b" }) })],
    ["merged", () => create(RosterMergedRowSchema, { row: row({ id: "ws-m", finished: true, status: { case: "merged", value: {} } }) })],
  ] as const)("paints nothing in a %s row with no key number", (_kind, make) => {
    const drawn = drawRosterFamily(make(), sidebarContext(), "R");
    expect([slotOf(drawn).textContent, slotOf(drawn).hasAttribute("data-tab-number")]).toEqual(["", false]);
  });
});
