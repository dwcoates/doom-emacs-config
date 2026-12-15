// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { create, fromBinary, toBinary } from "@bufbuild/protobuf";
import { FinishWorkspaceResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_finish_workspace_pb";
import {
  FooterChildRowSchema,
  FooterExpandedSchema,
  FooterStatusIdleActivitySchema,
  type FooterExpanded,
} from "../../../proto/gen/ts/frontend/v1/footer_pb";
import type { FeedId } from "../../../proto/gen/ts/frontend/v1/feed_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import type { FooterActivity } from "../../src/footer/activity.js";
import {
  CHILD_ROW_PANELS,
  CHIP_PANELS,
  EXPANDED_FOOTER_MAX_ROWS,
  FOOTER_PANELS,
  panelHasEntries,
  shownPanel,
  arrivalPanel,
  firstLiveChipPanel,
  countdownClock,
  createJumpNotices,
  rowFigures,
  rowText,
  drawFooterExpanded,
  FIGURE_COLUMNS_ATTRIBUTE,
  layFigureColumns,
  type ExpandedDeps,
  type FooterPanel,
} from "../../src/footer/expanded.js";
import {
  AGENT_ROW,
  CRON_ROW,
  FOOTER_TEST_NOW,
  CHILD_ROW,
  MONITOR_ROW,
  SHELL_ROW,
  TASK_ROW,
  expanded,
  harness,
  toEntry,
  type ExpandedInit,
  type FooterScript,
  type Harness,
} from "./harness.js";
import { createStopControls } from "../../src/footer/stop.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";
import { cascadedValue, inDocument, installStylesheet } from "../stylesheet.js";
import type { ClientLogRecord } from "../../../proto/gen/ts/agentrepl/v1/endpoint_client_log_pb";

const NOW = FOOTER_TEST_NOW;

beforeEach(() => {
  vi.useFakeTimers();
  vi.setSystemTime(NOW);
});
afterEach(() => {
  vi.useRealTimers();
});

interface Drawn {
  panel: HTMLElement;
  revealed: FeedId[];
  h: Harness;
}

/**
 * Draw one panel, recording every jump it asks the feed for. REDRAW draws the
 * same view into the same section, exactly as the mount's redraw does, so a
 * click's outcome lands on the section the test holds.
 */
function drawPanel(
  selection: FooterPanel,
  init: ExpandedInit = {},
  reached: boolean | (() => Promise<boolean>) = true,
  view?: FooterExpanded,
  script: FooterScript = {},
): Drawn {
  const revealed: FeedId[] = [];
  const h = harness(script);
  const u = view ?? expanded(init);
  let panel: HTMLElement | null = null;
  const deps: ExpandedDeps = {
    ctx: h.ctx,
    stops: createStopControls(h.ctx, () => undefined),
    notices: createJumpNotices(),
    redraw: () => {
      panel = drawFooterExpanded(u, selection, deps, panel);
    },
    selectDetachedWork: async (id) => {
      revealed.push(id);
      return typeof reached === "function" ? reached() : reached;
    },
  };
  panel = drawFooterExpanded(u, selection, deps, null);
  if (panel === null) throw new Error("the panel was not drawn");
  return { panel, revealed, h };
}

/** A jump to a known entry. */

/** A jump the daemon could not resolve, for REASON. */
function unresolvedFor(reason: "notDrawn") {
  return { target: { case: "unresolved" as const, value: { reason: { case: reason, value: {} } } } };
}

/** An unpinned cell whose enduring line carries USAGE, for the rows to expand. */
function unpinned(usage?: Record<string, unknown>): FooterActivity {
  return create(FooterStatusIdleActivitySchema, {
    tier: {
      case: "unpinned",
      value: {
        enduring:
          usage === undefined
            ? { line: { case: "unobserved", value: {} } }
            : { line: { case: "usage", value: usage as never } },
      },
    },
  });
}

/** A pinned cell: the dead-query salient line, which ships no enduring line. */
function pinned(): FooterActivity {
  return create(FooterStatusIdleActivitySchema, {
    tier: {
      case: "salient",
      value: { at: { atMs: BigInt(NOW) }, kind: { case: "queryDied", value: { text: "x" } } },
    },
  });
}

/** The tokens panel, drawn with ACTIVITY standing on the strip. */
function drawTokensPanelWith(kind: FooterActivity): HTMLElement {
  const h = harness();
  const panel = drawFooterExpanded(expanded(), "tokens", { ctx: h.ctx, stops: createStopControls(h.ctx, () => undefined), notices: createJumpNotices(), redraw: () => undefined,
    selectDetachedWork: async () => true,
    activity: kind,
  });
  if (panel === null) throw new Error("the panel was not drawn");
  return panel;
}

/** The rate-limit activity the sheet photographs: the weekly window figured, and newsworthy. */
function rateLimited(): FooterActivity {
  return unpinned({
    weekly: { overall: { newsworthy: true, utilization: 0.63, resetsAtS: BigInt((NOW + 259_200_000) / 1000) } },
  });
}

/** The same activity, with the overage window the vendor reported too. */
function rateLimitedWithOverage(): FooterActivity {
  return unpinned({
    weekly: { overall: { newsworthy: true, utilization: 0.63, resetsAtS: BigInt((NOW + 259_200_000) / 1000) } },
    overage: { newsworthy: true, utilization: 0.91, resetsAtS: BigInt((NOW + 7_200_000) / 1000) },
  });
}

/** The same activity, with the per-model weekly windows beside the overall one. */
function rateLimitedWithModels(): FooterActivity {
  const week = BigInt((NOW + 259_200_000) / 1000);
  return unpinned({
    weekly: {
      overall: { newsworthy: false, utilization: 0.63, resetsAtS: week },
      models: {
        opus: { newsworthy: false, utilization: 0.12, resetsAtS: week },
        sonnet: { newsworthy: false, utilization: 0.3, resetsAtS: week },
      },
    },
  });
}

describe("drawFooterUsageRows: what the strip could not fit", () => {
  // THE SECOND WINDOW. The strip cuts it off at 1280 by design; the sheet is
  // where a reader gets to see it.
  it("carries the weekly element's per-model windows", () => {
    // Arrange + Act
    const panel = drawTokensPanelWith(rateLimitedWithModels());

    // Assert
    expect(panel.querySelector('[data-usage-allowance="weekly"]')?.textContent).toBe(
      "weekly 63% (overall) (12% opus 30% sonnet) · pace 1.10x · resets in 3d",
    );
  });

  it("carries the weekly window the strip cut off", () => {
    const panel = drawTokensPanelWith(rateLimited());
    expect(
      panel.querySelector('[data-usage-allowance="weekly"]')?.textContent,
    ).toContain("weekly 63%");
  });

  it("carries the reset countdown of the newsworthy window", () => {
    const panel = drawTokensPanelWith(rateLimited());
    expect(
      panel.querySelector('[data-usage-allowance="weekly"]')?.textContent,
    ).toContain("resets in 3d");
  });

  it("leads with the same window the strip leads with", () => {
    const panel = drawTokensPanelWith(rateLimited());
    expect(
      panel.querySelector("[data-usage-allowance]")?.getAttribute("data-usage-allowance"),
    ).toBe("weekly");
  });

  // THE OVERAGE WINDOW: one more allowance row of exactly the kind the other
  // two windows already draw, as the strip draws it one more figure.
  it("carries the overage window when the vendor reported one", () => {
    const panel = drawTokensPanelWith(rateLimitedWithOverage());
    expect(
      panel.querySelector('[data-usage-allowance="overage"]')?.textContent,
    ).toContain("overage 91%");
  });

  // AN UNSET OVERAGE DRAWS NOTHING EXTRA. Most accounts never have an overage
  // window, and a row for one nobody reported would state a figure the vendor
  // never gave.
  it("draws no overage row when the vendor reported no overage window", () => {
    const panel = drawTokensPanelWith(rateLimited());
    expect(panel.querySelector('[data-usage-allowance="overage"]')).toBeNull();
  });

  it("draws the same allowance rows with and without an overage window, bar the overage one", () => {
    const without = drawTokensPanelWith(rateLimited());
    const with_ = drawTokensPanelWith(rateLimitedWithOverage());
    const labels = (panel: HTMLElement) =>
      [...panel.querySelectorAll("[data-usage-allowance]")].map((row) =>
        row.getAttribute("data-usage-allowance"),
      );
    expect(labels(without)).toEqual(["weekly"]);
    expect(labels(with_)).toEqual(["weekly", "overage"]);
  });

  // A STANDING SALIENT LINE SHIPS NO ENDURING LINE, so there is no usage to
  // expand, and the sheet says nothing rather than something empty.
  it("draws no usage rows while a salient line stands", () => {
    expect(drawTokensPanelWith(pinned()).querySelector("[data-usage]")).toBeNull();
  });

  it("draws no usage rows before any usage has been read", () => {
    expect(drawTokensPanelWith(unpinned()).querySelector("[data-usage]")).toBeNull();
  });

  it("draws no usage rows when no activity stands at all", () => {
    expect(drawPanel("tokens").panel.querySelector("[data-usage]")).toBeNull();
  });
});

/** The smallest view content that gives PANEL one entry. */
function oneEntryOf(panel: FooterPanel): ExpandedInit {
  switch (panel) {
    case "tokens":
      return {};
    case "agents":
      return { agents: [AGENT_ROW] };
    case "tasks":
      return { tasks: [TASK_ROW] };
    case "shells":
      return { shells: [SHELL_ROW] };
    case "monitors":
      return { monitors: [MONITOR_ROW] };
    case "crons":
      return { crons: [CRON_ROW] };
    case "children":
      return { children: [CHILD_ROW] };
    case "subscriptions":
      return { subscriptions: [CHILD_ROW] };
  }
}

/** A stop pair whose fan-wide control holds a success note. */
function stopsHoldingAnswer(h: Harness) {
  const stops = createStopControls(h.ctx, () => undefined);
  const note = document.createElement("span");
  note.className = "footer-stop-note";
  stops.allAgents.appendChild(note);
  return stops;
}

describe("panelHasEntries: whether a panel has anything to show", () => {
  it("answers true for the tokens panel, whose figure lines are required", () => {
    const h = harness();
    expect(panelHasEntries(expanded(), "tokens", createStopControls(h.ctx, () => undefined))).toBe(true);
  });

  it.each(CHIP_PANELS.map((panel) => [panel]))("answers false for the %s panel with no rows", (panel) => {
    const h = harness();
    expect(panelHasEntries(expanded(), panel, createStopControls(h.ctx, () => undefined))).toBe(false);
  });

  it.each(CHIP_PANELS.map((panel) => [panel]))("answers true for the %s panel with one row", (panel) => {
    const h = harness();
    expect(panelHasEntries(expanded(oneEntryOf(panel)), panel, createStopControls(h.ctx, () => undefined))).toBe(true);
  });

  it("answers true for the crons panel holding only a pending wakeup", () => {
    const h = harness();
    expect(panelHasEntries(expanded({ wakeup: {} }), "crons", createStopControls(h.ctx, () => undefined))).toBe(true);
  });

  it("answers true for the emptied agents panel while its fan-wide stop holds an answer", () => {
    const h = harness();
    expect(panelHasEntries(expanded(), "agents", stopsHoldingAnswer(h))).toBe(true);
  });

  it("refuses a view whose asked panel message is unset", () => {
    const h = harness();
    expect(() =>
      panelHasEntries(create(FooterExpandedSchema, {}), "shells", createStopControls(h.ctx, () => undefined)),
    ).toThrow(MalformedView);
  });
});

describe("shownPanel: the panel an open section shows", () => {
  const shown = (wanted: FooterPanel | null, init: ExpandedInit) => {
    const h = harness();
    return shownPanel(expanded(init), wanted, createStopControls(h.ctx, () => undefined));
  };

  it("shows nothing while the section is closed, whatever has entries", () => {
    expect(shown(null, { shells: [SHELL_ROW] })).toBeNull();
  });

  it("shows the wanted panel while it has entries", () => {
    expect(shown("shells", { agents: [AGENT_ROW], shells: [SHELL_ROW] })).toBe("shells");
  });

  it("shows nothing when no chip panel has entries, never falling back onto the tokens panel", () => {
    expect(shown("shells", {})).toBeNull();
  });

  it.each([
    ["agents", "tasks", { tasks: [TASK_ROW], shells: [SHELL_ROW] }],
    ["tasks", "agents", { agents: [AGENT_ROW], children: [CHILD_ROW] }],
    ["children", "shells", { shells: [SHELL_ROW], monitors: [MONITOR_ROW], crons: [CRON_ROW] }],
    ["shells", "monitors", { monitors: [MONITOR_ROW], crons: [CRON_ROW] }],
    ["agents", "children", { children: [CHILD_ROW] }],
  ] as const)(
    "falls back from the empty %s panel to %s, the first chip panel with entries",
    (wanted, expected, init) => {
      expect(shown(wanted, init)).toBe(expected);
    },
  );

  it("keeps the emptied agents panel while its fan-wide stop holds an answer", () => {
    const h = harness();
    expect(shownPanel(expanded({ shells: [SHELL_ROW] }), "agents", stopsHoldingAnswer(h))).toBe("agents");
  });
});

describe("arrivalPanel: the panel a switch to the workspace wants", () => {
  const arrived = (wanted: FooterPanel | null, init: ExpandedInit) => {
    const h = harness();
    return arrivalPanel(expanded(init), wanted, createStopControls(h.ctx, () => undefined));
  };

  it("opens a closed section on the first chip panel with entries", () => {
    expect(arrived(null, { monitors: [MONITOR_ROW], crons: [CRON_ROW] })).toBe("monitors");
  });

  it("keeps the wanted chip panel while it has entries", () => {
    expect(arrived("crons", { agents: [AGENT_ROW], crons: [CRON_ROW] })).toBe("crons");
  });

  it("keeps an emptied wanted panel for the shown one to fall back from", () => {
    expect(arrived("agents", { shells: [SHELL_ROW] })).toBe("agents");
  });

  it("keeps the wanted tokens sheet while a chip panel has entries", () => {
    expect(arrived("tokens", { tasks: [TASK_ROW] })).toBe("tokens");
  });

  it.each([null, "tokens", "shells"] as const)(
    "collapses the section wanting %s when no chip panel has entries",
    (wanted) => {
      expect(arrived(wanted, {})).toBeNull();
    },
  );

  it("opens on the agents panel while only its fan-wide stop holds an answer", () => {
    const h = harness();
    expect(arrivalPanel(expanded({}), null, stopsHoldingAnswer(h))).toBe("agents");
  });

  it("answers the same wanted panel shownPanel then resolves to a drawn one", () => {
    // The two resolvers share panelHasEntries: whatever arrives open, shows.
    const h = harness();
    const stops = createStopControls(h.ctx, () => undefined);
    const u = expanded({ children: [CHILD_ROW] });
    expect(shownPanel(u, arrivalPanel(u, "agents", stops), stops)).toBe("children");
  });
});

describe("firstLiveChipPanel: the first chip panel with entries", () => {
  const first = (init: ExpandedInit) => {
    const h = harness();
    return firstLiveChipPanel(expanded(init), createStopControls(h.ctx, () => undefined));
  };

  it("answers null when no chip panel has entries", () => {
    expect(first({})).toBeNull();
  });

  it("never answers the tokens panel, whose lines are always set", () => {
    expect(first({ crons: [CRON_ROW] })).toBe("crons");
  });

  it("answers the earliest live panel in CHIP_PANELS order", () => {
    expect(first({ children: [CHILD_ROW], tasks: [TASK_ROW], monitors: [MONITOR_ROW] })).toBe("tasks");
  });

  it("counts the agents panel live while its fan-wide stop holds an answer", () => {
    const h = harness();
    expect(firstLiveChipPanel(expanded({ shells: [SHELL_ROW] }), stopsHoldingAnswer(h))).toBe("agents");
  });
});

/** Every promise the click chain queued. */
async function settle(): Promise<void> {
  for (let i = 0; i < 20; i += 1) await vi.advanceTimersByTimeAsync(0);
}

describe("drawFooterExpanded: the selection picks the panel", () => {
  it("draws NOTHING when no strip element is selected", () => {
    const h = harness();
    expect(
      drawFooterExpanded(expanded(), null, { ctx: h.ctx, stops: createStopControls(h.ctx, () => undefined), notices: createJumpNotices(), redraw: () => undefined, selectDetachedWork: async () => true }),
    ).toBeNull();
  });

  it.each(FOOTER_PANELS.map((panel) => [panel]))("draws the %s panel when selected", (panel) => {
    expect(drawPanel(panel, oneEntryOf(panel)).panel.getAttribute("data-panel")).toBe(panel);
  });

  it("wears the shared list-delimiter class every panel and dropdown uses", () => {
    expect(drawPanel("tasks", oneEntryOf("tasks")).panel.classList.contains("list-rows")).toBe(true);
  });

  it.each(CHIP_PANELS.map((panel) => [panel]))(
    "refuses to draw the %s panel with no entries, the empty section never being drawn",
    (panel) => {
      expect(() => drawPanel(panel)).toThrow(`the ${panel} panel has no entries to draw`);
    },
  );

  it("records the refused empty panel at error with its name", async () => {
    // Arrange
    const capture = captureLogRecords();

    // Act
    expect(() => drawPanel("shells")).toThrow();

    // Assert
    const record = await forwardedRecord(capture, "footer.expanded.empty-panel");
    expect(record.level.case).toBe("error");
    expect(field(record, "panel")).toBe("shells");
  });

  it("refuses a view whose selected panel message is unset", () => {
    const h = harness();
    expect(() =>
      drawFooterExpanded(create(FooterExpandedSchema, {}), "agents", { ctx: h.ctx, stops: createStopControls(h.ctx, () => undefined), notices: createJumpNotices(), redraw: () => undefined,
        selectDetachedWork: async () => true,
      }),
    ).toThrow(MalformedView);
  });

  it("draws no element-count scroll toggle, whatever the row count", () => {
    const rows = Array.from({ length: EXPANDED_FOOTER_MAX_ROWS + 2 }, (_unused, index) => ({
      work: { value: `work-${index}` },
      jump: toEntry(`shell-${index}`),
      command: { text: `cmd ${index}` },
      runtime: { startedAtMs: BigInt(NOW) },
    }));
    expect(drawPanel("shells", { shells: rows }).panel.classList.contains("scrolls")).toBe(false);
  });
});

// ---- the tokens panel ------------------------------------------------------

describe("the tokens panel", () => {
  it.each([
    ["input", "input (uncached)"],
    ["cacheRead", "input (cache read)"],
    ["cacheWrite", "input (cache write)"],
    ["output", "output"],
    ["thinking", "thinking"],
    ["firstToken", "first token"],
  ])("always draws the %s line, named '%s'", (line, label) => {
    const { panel } = drawPanel("tokens");
    expect(panel.querySelector(`[data-token-line="${line}"] .footer-token-name`)?.textContent).toBe(
      label,
    );
  });

  it("draws a line's figure verbatim", () => {
    const { panel } = drawPanel("tokens", {
      tokens: {
        contextGrowth: {},

        input: { value: "18.2k" },
        cacheRead: {},
        cacheWrite: {},
        output: {},
        thinking: {},
        firstToken: {},
      },
    });
    expect(panel.querySelector('[data-token-line="input"] .footer-token-value')?.textContent).toBe(
      "18.2k",
    );
  });

  it("draws an EMPTY SLOT for a figure the turn has not reported", () => {
    const { panel } = drawPanel("tokens");
    expect(
      panel
        .querySelector('[data-token-line="output"] .footer-token-value')
        ?.hasAttribute("data-empty-slot"),
    ).toBe(true);
  });

  it("indents thinking under output, because it is already inside it", () => {
    const { panel } = drawPanel("tokens");
    expect(
      panel
        .querySelector('[data-token-line="thinking"]')
        ?.classList.contains("footer-token-line-indented"),
    ).toBe(true);
  });

  it("draws no alarm line when the alarm did not trip", () => {
    const { panel } = drawPanel("tokens");
    expect(panel.querySelector(".footer-token-alarm")).toBeNull();
  });

  it("draws the alarm's composed sentence when it did", () => {
    const { panel } = drawPanel("tokens", {
      tokens: {
        contextGrowth: {},

        input: {},
        cacheRead: {},
        cacheWrite: {},
        output: {},
        thinking: {},
        firstToken: {},
        alarm: { text: "expensive turn — 41k over 20k" },
      },
    });
    expect(panel.querySelector(".footer-token-alarm")?.textContent).toBe(
      "expensive turn — 41k over 20k",
    );
  });

  it("draws the clean verdict with no evidence to show", () => {
    const { panel } = drawPanel("tokens", {
      tokens: {
        contextGrowth: {},

        input: {},
        cacheRead: {},
        cacheWrite: {},
        output: {},
        thinking: {},
        firstToken: {},
        verdict: { verdict: { case: "complete", value: {} } },
      },
    });
    expect(panel.querySelector('[data-verdict="complete"]')?.textContent).toBe("✓ reconciled");
  });

  it.each([
    ["incomplete", "2 responses missing usage"],
    ["invalid", "output exceeds the reported total"],
  ])("draws the %s verdict's evidence verbatim", (arm, text) => {
    const { panel } = drawPanel("tokens", {
      tokens: {
        contextGrowth: {},

        input: {},
        cacheRead: {},
        cacheWrite: {},
        output: {},
        thinking: {},
        firstToken: {},
        verdict: { verdict: { case: arm as never, value: { text } } },
      },
    });
    expect(panel.querySelector(`[data-verdict="${arm}"]`)?.textContent).toBe(`✗ ${text}`);
  });

  it("refuses a verdict line whose oneof sets no arm", () => {
    expect(() =>
      drawPanel("tokens", {
        tokens: {
          contextGrowth: {},

          input: {},
          cacheRead: {},
          cacheWrite: {},
          output: {},
          thinking: {},
          firstToken: {},
          verdict: {},
        },
      }),
    ).toThrow(MalformedView);
  });

  it("refuses a panel missing one of its always-set lines", () => {
    expect(() =>
      drawPanel("tokens", {
        tokens: { contextGrowth: {}, input: {}, cacheRead: {}, cacheWrite: {}, output: {}, thinking: {} },
      }),
    ).toThrow(MalformedView);
  });
});

// ---- the tokens panel: context growth and per-agent spend -------------------

/** The token lines every panel carries, with nothing reported yet. */
const EMPTY_TOKEN_LINES = {
  contextGrowth: {},
  input: {},
  cacheRead: {},
  cacheWrite: {},
  output: {},
  thinking: {},
  firstToken: {},
};

/** One agent's share, as the daemon ships it. */
function agentShare(label: string, input: string) {
  return {
    label,
    input: { value: input },
    cacheRead: { value: "90k" },
    cacheWrite: { value: "18k" },
    output: { value: "1.5k" },
  };
}

describe("the tokens panel's context growth", () => {
  it("draws the growth line first", () => {
    const { panel } = drawPanel("tokens");
    expect(panel.firstElementChild?.getAttribute("data-token-line")).toBe("contextGrowth");
  });

  it("names the growth line 'context growth'", () => {
    const { panel } = drawPanel("tokens");
    expect(panel.querySelector('[data-token-line="contextGrowth"] .footer-token-name')?.textContent).toBe(
      "context growth",
    );
  });

  it("draws the growth figure verbatim", () => {
    const { panel } = drawPanel("tokens", {
      tokens: { ...EMPTY_TOKEN_LINES, contextGrowth: { value: "18.2k" } },
    });
    expect(panel.querySelector('[data-token-line="contextGrowth"] .footer-token-value')?.textContent).toBe(
      "18.2k",
    );
  });

  it("draws an EMPTY SLOT when no growth is known", () => {
    const { panel } = drawPanel("tokens");
    expect(
      panel.querySelector('[data-token-line="contextGrowth"] .footer-token-value')?.hasAttribute("data-empty-slot"),
    ).toBe(true);
  });

  it("names the line as measured since the cut when the daemon marks one", () => {
    const { panel } = drawPanel("tokens", {
      tokens: { ...EMPTY_TOKEN_LINES, contextGrowth: { value: "5k", sinceCut: {} } },
    });
    const line = panel.querySelector("[data-since-cut]");
    expect(line?.querySelector(".footer-token-name")?.textContent).toBe("context growth (since cut)");
  });

  it("refuses a panel with no growth line", () => {
    const { contextGrowth: _omitted, ...withoutGrowth } = EMPTY_TOKEN_LINES;
    expect(() => drawPanel("tokens", { tokens: withoutGrowth })).toThrow(MalformedView);
  });
});

describe("the tokens panel's per-agent spend", () => {
  it("heads the summed lines 'all agents'", () => {
    const { panel } = drawPanel("tokens");
    const header = panel.querySelector(".footer-token-header");
    expect(header?.textContent).toBe("all agents");
    expect(header?.nextElementSibling?.getAttribute("data-token-line")).toBe("input");
  });

  it("draws no agent entry when the daemon lists none", () => {
    const { panel } = drawPanel("tokens");
    expect(panel.querySelector("[data-token-agent]")).toBeNull();
  });

  it("draws each agent's name verbatim, in the daemon's order", () => {
    const { panel } = drawPanel("tokens", {
      tokens: { ...EMPTY_TOKEN_LINES, agents: [agentShare("main", "18.2k"), agentShare("Explore · find", "2k")] },
    });
    expect([...panel.querySelectorAll("[data-token-agent]")].map((el) => el.textContent)).toEqual([
      "main",
      "Explore · find",
    ]);
  });

  it.each([
    ["input", "2k"],
    ["cacheRead", "90k"],
    ["cacheWrite", "18k"],
    ["output", "1.5k"],
  ])("draws an agent's %s line verbatim", (line, value) => {
    const { panel } = drawPanel("tokens", {
      tokens: { ...EMPTY_TOKEN_LINES, agents: [agentShare("Explore", "2k")] },
    });
    expect(
      panel.querySelector(`[data-token-agent-row="Explore"][data-token-line="${line}"] .footer-token-value`)
        ?.textContent,
    ).toBe(value);
  });

  it("draws the agent entries after the turn's verdict", () => {
    const { panel } = drawPanel("tokens", {
      tokens: {
        ...EMPTY_TOKEN_LINES,
        verdict: { verdict: { case: "complete", value: {} } },
        agents: [agentShare("main", "1k")],
      },
    });
    expect(panel.querySelector("[data-verdict]")?.nextElementSibling?.getAttribute("data-token-agent")).toBe("main");
  });

  it("refuses an agent entry missing one of its lines", () => {
    const { output: _omitted, ...partial } = agentShare("main", "1k");
    expect(() => drawPanel("tokens", { tokens: { ...EMPTY_TOKEN_LINES, agents: [partial] } })).toThrow(
      MalformedView,
    );
  });
});

// ---- the agents panel ------------------------------------------------------

describe("the agents panel", () => {
  it("carries the fan-wide stop in its header", () => {
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    expect(panel.querySelector(".footer-panel-header [data-interrupt]")).not.toBeNull();
  });

  it("draws the subagent's type label verbatim", () => {
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    expect(panel.querySelector(".footer-row-label")?.textContent).toBe("Explore");
  });

  it("draws the commission's description when the spawn carried one", () => {
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    expect(panel.querySelector(".footer-row-description")?.textContent).toBe("sweep the repo");
  });

  it("draws NO description when the spawn carried none — never a synthesized one", () => {
    const { panel } = drawPanel("agents", {
      agents: [{ ...AGENT_ROW, description: undefined }],
    });
    expect(panel.querySelector(".footer-row-description")).toBeNull();
  });

  it("draws the model its latest response named verbatim", () => {
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    expect(panel.querySelector(".footer-row-model")?.textContent).toBe("claude-sonnet-5");
  });

  it("draws the running token sum verbatim", () => {
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    expect(panel.querySelector(".footer-row-tokens")?.textContent).toBe("12.4k");
  });

  it("ticks the row's runtime from the shipped instant", () => {
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    expect(panel.querySelector(".footer-row-clock")?.textContent).toBe("1m 5s");
  });

  it("re-reads the runtime on the shared tick", () => {
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    vi.advanceTimersByTime(1000);
    expect(panel.querySelector(".footer-row-clock")?.textContent).toBe("1m 6s");
  });

  it("reads the row clock's nearest second when a tick samples just short of one", () => {
    // Arrange + Act: the row's start does not share the shared ticker's phase.
    const { panel } = drawPanel("agents", {
      agents: [{ ...AGENT_ROW, runtime: { startedAtMs: BigInt(NOW - 4920) } }],
    });
    // Assert: five real seconds of running reads 5s, not the lagging 4s.
    expect(panel.querySelector(".footer-row-clock")?.textContent).toBe("5s");
  });

  it("is a jump target carrying the bubble's id verbatim", () => {
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    expect(panel.querySelector("[data-jump]")?.getAttribute("data-jump")).toBe("bubble-1");
  });

  it("hands the SERVED id back to the feed's reveal", async () => {
    const { panel, revealed } = drawPanel("agents", { agents: [AGENT_ROW] });
    panel.querySelector<HTMLElement>("[data-jump]")?.dispatchEvent(new MouseEvent("click"));
    await settle();
    expect(revealed[0]?.value).toBe("bubble-1");
  });

  it("says so at the row when the jump could not land", async () => {
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] }, false);
    panel.querySelector<HTMLElement>("[data-jump]")?.dispatchEvent(new MouseEvent("click"));
    await settle();
    expect(panel.querySelector(".footer-row-unreachable")?.textContent).toBe("not on screen");
  });

  it("leaves no unreachable mark on a jump that landed", async () => {
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] }, true);
    panel.querySelector<HTMLElement>("[data-jump]")?.dispatchEvent(new MouseEvent("click"));
    await settle();
    expect(panel.querySelector(".footer-row-unreachable")).toBeNull();
  });

  it("refuses to draw a bare stop-all when nothing is live", () => {
    // The header carries the fan-wide "stop all"; with no rows there is nothing
    // to stop, so the panel has no entries and is never drawn.
    expect(() => drawPanel("agents", { agents: [] })).toThrow("the agents panel has no entries");
  });

  it("stays drawn while the fan-wide stop is holding its outcome, even with no rows", () => {
    // The push "stop all" causes has no rows — the set it just emptied — and
    // that is exactly when the control carries "stopped N agents". Folding then
    // would erase the count, so the panel stays until the answer clears.
    const h = harness();
    const stops = createStopControls(h.ctx, () => undefined);
    const note = document.createElement("span");
    note.className = "footer-stop-note";
    note.textContent = "stopped 4 agents";
    stops.allAgents.appendChild(note);
    const panel = drawFooterExpanded(expanded({ agents: [] }), "agents", {
      ctx: h.ctx,
      stops,
      notices: createJumpNotices(),
      redraw: () => undefined,
      selectDetachedWork: async () => true,
    });
    expect(panel).not.toBeNull();
    expect(panel?.querySelector(".footer-stop-note")?.textContent).toBe("stopped 4 agents");
  });

  it("refuses a row with no jump", () => {
    expect(() =>
      drawPanel("agents", { agents: [{ ...AGENT_ROW, jump: undefined }] }),
    ).toThrow(MalformedView);
  });
});

/**
 * FIXED COLUMNS FOR TOKENS AND DURATION (owner request, 2026-10-01): the panel
 * is one grid whose header and rows share its columns, "stop all" leads the
 * header, and "tokens" and "duration" head their columns. jsdom lays nothing
 * out, so the widths themselves are measured in WebKit
 * (test/webkit/footer-columns.webkit.test.ts); these pin the cells and the
 * declarations the cascade hands them.
 */
describe("the agents panel's fixed columns", () => {
  let uninstall: () => void = () => undefined;
  afterEach(() => {
    uninstall();
    uninstall = () => undefined;
  });

  /** A drawn panel attached to the document, with the real stylesheet installed. */
  function styled(rows = [AGENT_ROW]) {
    uninstall = installStylesheet();
    const { panel } = drawPanel("agents", { agents: rows });
    document.body.append(panel);
    const header = panel.querySelector<HTMLElement>(".footer-panel-header");
    const row = panel.querySelector<HTMLElement>(".footer-row");
    if (header === null || row === null) throw new Error("the panel drew no header or row");
    return { panel, header, row };
  }

  /** The classes (or column name) of EL's children, in order. */
  const cells = (el: HTMLElement): string[] =>
    [...el.children].map((c) => c.getAttribute("data-column") ?? c.classList[0] ?? "");

  it("leads the header with the stop-all control, where the title was", () => {
    // Arrange / Act
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    // Assert
    const header = panel.querySelector(".footer-panel-header");
    expect(header?.firstElementChild?.querySelector("[data-interrupt]")).not.toBeNull();
  });

  it("no longer draws the live agents title", () => {
    // Arrange / Act
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    // Assert
    expect([panel.querySelector(".footer-panel-title"), panel.textContent?.includes("live agents")]).toEqual([
      null,
      false,
    ]);
  });

  it("draws no column titles", () => {
    // Arrange / Act
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    // Assert
    expect(panel.querySelectorAll(".footer-column-header, [data-column]").length).toBe(0);
  });

  it("draws the header as the stop-all control alone", () => {
    // Arrange / Act
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    const header = panel.querySelector<HTMLElement>(".footer-panel-header") as HTMLElement;
    // Assert
    expect(cells(header)).toEqual(["footer-stop"]);
  });

  it("draws each row as the grid's five cells: main, tokens, duration, model, caret", () => {
    // Arrange / Act
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    const row = panel.querySelector<HTMLElement>(".footer-row") as HTMLElement;
    // Assert
    expect(cells(row)).toEqual([
      "footer-row-main",
      "footer-row-tokens",
      "footer-row-clock",
      "footer-row-model",
      "footer-row-caret",
    ]);
  });

  it("keeps a modelless row at five cells, its model cell empty", () => {
    // Arrange / Act
    const { panel } = drawPanel("agents", { agents: [{ ...AGENT_ROW, model: undefined }] });
    const row = panel.querySelector<HTMLElement>(".footer-row") as HTMLElement;
    // Assert
    expect([row.children.length, row.querySelector(".footer-row-model")?.textContent]).toEqual([5, ""]);
  });

  it("keeps a waiting row's wait inside the main cell, so the row stays five cells", () => {
    // Arrange / Act
    const { panel } = drawPanel("agents", {
      agents: [
        {
          ...AGENT_ROW,
          state: { case: "waitingForApi" as const, value: { failedAtMs: BigInt(NOW), givesUpAtMs: BigInt(NOW + 60_000) } },
        },
      ],
    });
    const row = panel.querySelector<HTMLElement>(".footer-row") as HTMLElement;
    // Assert
    expect([row.children.length, row.querySelector(".footer-row-main .footer-row-state")]).toEqual([
      5,
      expect.any(HTMLElement),
    ]);
  });

  it("keeps the not-on-screen note inside the main cell", async () => {
    // Arrange
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] }, false);
    // Act
    panel.querySelector<HTMLElement>("[data-jump]")?.dispatchEvent(new MouseEvent("click"));
    await settle();
    // Assert
    expect(panel.querySelector(".footer-row-main > .footer-row-unreachable")).not.toBeNull();
  });

  it("lays the section out as one grid with floors for the figure columns", () => {
    // Arrange / Act
    const { panel } = styled();
    // Assert
    expect([
      cascadedValue(panel, "display"),
      cascadedValue(panel, "grid-template-columns").replace(/\s+/g, " "),
    ]).toEqual([
      "grid",
      "minmax(0, 1fr) minmax(var(--footer-tokens-col-min), max-content) minmax(var(--footer-duration-col-min), max-content) max-content auto",
    ]);
  });

  it.each([
    ["a row", ".footer-row"],
  ])("has %s take the section's columns through subgrid", (_name, selector) => {
    // Arrange
    const { panel } = styled();
    const el = panel.querySelector(selector) as HTMLElement;
    // Act
    const columns = [cascadedValue(el, "display"), cascadedValue(el, "grid-template-columns")];
    // Assert
    expect(columns).toEqual(["grid", "subgrid"]);
  });

  it.each([
    ["a row's duration cell", ".footer-row > .footer-row-clock"],
    ["a row's model cell", ".footer-row > .footer-row-model"],
  ])("draws the bar left of %s at the row delimiters' thickness and color", (_name, selector) => {
    // Arrange
    const { panel } = styled();
    const el = panel.querySelector(selector) as HTMLElement;
    // Act
    const bar = ["width", "style", "color"].map((part) => cascadedValue(el, `border-left-${part}`));
    // Assert
    expect(bar).toEqual(["1px", "solid", "var(--border)"]);
  });

  it.each([
    ["a row's model cell", ".footer-row > .footer-row-model"],
  ])("reads %s left to right from its bar", (_name, selector) => {
    // Arrange
    const { panel } = styled();
    const el = panel.querySelector(selector) as HTMLElement;
    // Act
    const align = cascadedValue(el, "text-align");
    // Assert
    expect(align).toBe("left");
  });

  it("draws a row's model in the topbar's model hue", () => {
    // Arrange
    const { row } = styled();
    const model = row.querySelector(".footer-row-model") as HTMLElement;
    // Act
    const color = cascadedValue(model, "color");
    // Assert
    expect(color).toBe("var(--info-model)");
  });

  it("puts the stop-all control at the header's left edge", () => {
    // Arrange
    const { header } = styled();
    const stop = header.firstElementChild as HTMLElement;
    // Act
    const placement = [cascadedValue(stop, "margin-left"), cascadedValue(stop, "justify-self")];
    // Assert
    expect(placement).toEqual(["0px", "start"]);
  });
});

/**
 * THE WHOLE ROW IS THE HIT TARGET (owner request, 2026-10-01): a click on any
 * part of a detached-work row is the row's jump, through ONE handler on the
 * row, and hovering anywhere in it washes the whole row.
 */
describe("a detached-work row is one hit target", () => {
  it.each([
    ["the label", ".footer-row-label"],
    ["the description", ".footer-row-description"],
    ["the glyph", ".footer-glyph"],
    ["the tokens column", ".footer-row-tokens"],
    ["the duration column", ".footer-row-clock"],
    ["the caret", ".footer-row-caret"],
    ["the row itself (a gap between columns)", ".footer-row"],
  ])("jumps to the row's entry on a click on %s", async (_name, selector) => {
    // Arrange
    const { panel, revealed } = drawPanel("agents", { agents: [AGENT_ROW] });
    // Act
    panel.querySelector<HTMLElement>(selector)?.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    await settle();
    // Assert
    expect(revealed.map((id) => id.value)).toEqual(["bubble-1"]);
  });

  it("answers every click through one handler, on the row", () => {
    // Arrange
    const spy = vi.spyOn(HTMLElement.prototype, "addEventListener");
    // Act
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    // The capture-phase listener every armed button carries is its disabled
    // refusal (armButtonRole), not a handler of the click.
    const clickers = spy.mock.calls.flatMap(([type, , options], i) =>
      type === "click" && !(typeof options === "object" && options.capture === true)
        ? [spy.mock.contexts[i] as Element]
        : [],
    );
    spy.mockRestore();
    // Assert -- the row's own handler; the header's stop control owns its own.
    const row = panel.querySelector(".footer-row");
    expect(clickers.filter((el) => row?.contains(el))).toEqual([row]);
  });
});

// ---- the tasks panel -------------------------------------------------------

describe("the tasks panel", () => {
  it.each([
    ["pending", "☐"],
    ["completed", "☑"],
  ])("draws the %s glyph", (arm, glyph) => {
    const { panel } = drawPanel("tasks", {
      tasks: [{ status: { status: { case: arm as never, value: {} } }, subject: { text: "ship it" } }],
    });
    expect(panel.querySelector(`[data-glyph="${arm}"]`)?.textContent).toBe(glyph);
  });

  it("breathes the running glyph rather than drawing it still", () => {
    const { panel } = drawPanel("tasks", {
      tasks: [{ status: { status: { case: "running", value: {} } }, subject: { text: "ship it" } }],
    });
    expect(
      panel.querySelector('[data-glyph="running"]')?.classList.contains("footer-glyph-running"),
    ).toBe(true);
  });

  it("draws the subject verbatim", () => {
    const { panel } = drawPanel("tasks", {
      tasks: [{ status: { status: { case: "pending", value: {} } }, subject: { text: "ship it" } }],
    });
    expect(panel.querySelector(".footer-row-label")?.textContent).toBe("ship it");
  });

  it("draws the ACTIVE FORM in place of the subject while running", () => {
    const { panel } = drawPanel("tasks", {
      tasks: [
        {
          status: {
            status: { case: "running", value: { activeForm: { text: "Running the migration…" } } },
          },
          subject: { text: "Run the migration" },
        },
      ],
    });
    expect(panel.querySelector(".footer-row-label")?.textContent).toBe("Running the migration…");
  });

  it("falls back to the subject for a running task with no phrasing", () => {
    const { panel } = drawPanel("tasks", {
      tasks: [
        { status: { status: { case: "running", value: {} } }, subject: { text: "Run it" } },
      ],
    });
    expect(panel.querySelector(".footer-row-label")?.textContent).toBe("Run it");
  });

  it("is NOT a jump target: a tracker task has no feed bubble", () => {
    const { panel } = drawPanel("tasks", {
      tasks: [{ status: { status: { case: "pending", value: {} } }, subject: { text: "x" } }],
    });
    expect(panel.querySelector("[data-jump]")).toBeNull();
  });

  it("refuses a row whose status oneof sets no arm", () => {
    expect(() =>
      drawPanel("tasks", { tasks: [{ status: {}, subject: { text: "x" } }] }),
    ).toThrow(MalformedView);
  });
});

// ---- the shells panel ------------------------------------------------------

describe("the shells panel", () => {
  it("draws the command verbatim", () => {
    const { panel } = drawPanel("shells", { shells: [SHELL_ROW] });
    expect(panel.querySelector(".footer-row-command")?.textContent).toBe("npm run build");
  });

  it("ticks the shell's runtime", () => {
    const { panel } = drawPanel("shells", { shells: [SHELL_ROW] });
    expect(panel.querySelector(".footer-row-clock")?.textContent).toBe("5s");
  });

  it("draws NO token figure: a shell has no token cost", () => {
    const { panel } = drawPanel("shells", { shells: [SHELL_ROW] });
    expect(panel.querySelector(".footer-row-tokens")).toBeNull();
  });

  it("jumps to the shell's bubble", async () => {
    const { panel, revealed } = drawPanel("shells", { shells: [SHELL_ROW] });
    panel.querySelector<HTMLElement>("[data-jump]")?.dispatchEvent(new MouseEvent("click"));
    await settle();
    expect(revealed[0]?.value).toBe("shell-1");
  });

  it("degrades to a note when the bubble is collapsed and could not be reached", async () => {
    const { panel } = drawPanel("shells", { shells: [SHELL_ROW] }, false);
    panel.querySelector<HTMLElement>("[data-jump]")?.dispatchEvent(new MouseEvent("click"));
    await settle();
    expect(panel.querySelector("[data-unreachable]")).not.toBeNull();
  });
});

// ---- the monitors panel ----------------------------------------------------

describe("the monitors panel", () => {
  it("draws what is being watched verbatim", () => {
    const { panel } = drawPanel("monitors", { monitors: [MONITOR_ROW] });
    expect(panel.querySelector(".footer-row-description")?.textContent).toBe("watching the deploy");
  });

  it("ticks the monitor's runtime", () => {
    const { panel } = drawPanel("monitors", { monitors: [MONITOR_ROW] });
    expect(panel.querySelector(".footer-row-clock")?.textContent).toBe("1m 30s");
  });

  it("draws the persistent marker only when the watch is persistent", () => {
    const { panel } = drawPanel("monitors", {
      monitors: [{ ...MONITOR_ROW, persistent: {} }],
    });
    expect(panel.querySelector('[data-marker="persistent"]')).not.toBeNull();
  });

  it("draws no marker for an ordinary watch", () => {
    const { panel } = drawPanel("monitors", { monitors: [MONITOR_ROW] });
    expect(panel.querySelector("[data-marker]")).toBeNull();
  });

  it("is a jump row naming its Monitor call's tool-call card", () => {
    const { panel } = drawPanel("monitors", { monitors: [MONITOR_ROW] });
    expect(panel.querySelector("[data-jump]")?.getAttribute("data-jump")).toBe("monitor-card");
  });

  it("states the daemon's unresolved reason for a monitor whose card is not placed", () => {
    const { panel } = drawPanel("monitors", { monitors: [{ ...MONITOR_ROW, jump: unresolvedFor("notDrawn") }] });
    expect(panel.querySelector("[data-jump-unresolved]")?.getAttribute("data-jump-unresolved")).toBe("notDrawn");
  });
});

// ---- the children panel ----------------------------------------------------

describe("the children panel", () => {
  it("draws the child's name verbatim", () => {
    const { panel } = drawPanel("children", { children: [CHILD_ROW] });
    expect(panel.querySelector(".footer-row-label")?.textContent).toBe("fix-flaky");
  });

  it("draws the child's name in the color its sidebar row's name wears", () => {
    const { panel } = drawPanel("children", { children: [CHILD_ROW] });
    expect(panel.querySelector(".footer-row-label")?.classList.contains("tone-red")).toBe(true);
  });

  it("draws no status word, since the name's color and the icon carry the status", () => {
    const { panel } = drawPanel("children", { children: [CHILD_ROW] });
    expect(panel.querySelector(".footer-row-state")).toBeNull();
  });

  it("draws the child's short summary verbatim", () => {
    const { panel } = drawPanel("children", { children: [CHILD_ROW] });
    expect(panel.querySelector(".footer-row-description")?.textContent).toBe("Fix the flaky reconnect test");
  });

  it("draws an empty summary cell for a child that set none", () => {
    const { panel } = drawPanel("children", { children: [{ ...CHILD_ROW, shortSummary: undefined }] });
    expect(panel.querySelector(".footer-row-summary")?.textContent).toBe("");
  });

  it("draws a child row as one line ending on its close control, with only the name and the summary as its words", () => {
    // Arrange / Act
    const { panel } = drawPanel("children", { children: [CHILD_ROW] });

    // Assert
    const row = panel.querySelector(".footer-child-row");
    expect({
      last: row?.lastElementChild?.className,
      name: row?.querySelector(".footer-row-label")?.textContent,
      summary: row?.querySelector(".footer-row-summary")?.textContent,
    }).toEqual({ last: "footer-row-close", name: "fix-flaky", summary: "Fix the flaky reconnect test" });
  });

  it("draws no activity line for a child whose push still carries the retired activity (tag 8)", () => {
    // Arrange: an older daemon's row, carrying FooterChildRow's retired tag 8
    // (a FooterChildRowActivity of text "Fixed the reconnect race.").
    const text = new TextEncoder().encode("Fixed the reconnect race.");
    const activity = [0x0a, text.length, ...text];
    const wire = new Uint8Array([
      ...toBinary(FooterChildRowSchema, create(FooterChildRowSchema, CHILD_ROW)),
      0x42,
      activity.length,
      ...activity,
    ]);
    const row = fromBinary(FooterChildRowSchema, wire);
    const plain = drawPanel("children", { children: [CHILD_ROW] }).panel.querySelector(".footer-child-row");

    // Act
    const { panel } = drawPanel("children", { children: [row] });

    // Assert
    const drawn = panel.querySelector(".footer-child-row");
    expect(drawn?.textContent).not.toContain("Fixed the reconnect race.");
    expect(drawn?.children.length).toBe(plain?.children.length);
  });

  it("draws the status mark the sidebar row draws, in place of a glyph", () => {
    const { panel } = drawPanel("children", { children: [CHILD_ROW] });
    const mark = panel.querySelector(".footer-row-main > .st");
    expect([mark?.getAttribute("data-glyph"), mark?.classList.contains("tone-red"), panel.querySelector(".footer-glyph")]).toEqual([
      "dot",
      true,
      null,
    ]);
  });

  it.each([
    ["a cold gate draws the snowflake", { arm: { name: "cold_gate" } }, "snowflake", "tone-green"],
    ["a one-shot at work draws the target", { arm: { name: "thinking" }, oneShot: {} }, "target", "tone-red"],
    ["a merge turn draws the exchange arrows in the merge's purple", { arm: { name: "thinking" }, mergeTurn: {} }, "exchange", "tone-purple"],
  ])("%s, as the sidebar row does", (_name, mark, glyph, tone) => {
    const { panel } = drawPanel("children", { children: [{ ...CHILD_ROW, mark }] });
    const drawnMark = panel.querySelector(".footer-row-main > .st");
    expect([drawnMark?.getAttribute("data-glyph"), drawnMark?.classList.contains(tone)]).toEqual([glyph, true]);
  });

  it("draws a merge turn's name in the turn's red, beside the merge's purple mark", () => {
    const { panel } = drawPanel("children", { children: [{ ...CHILD_ROW, mark: { arm: { name: "thinking" }, mergeTurn: {} } }] });
    expect(panel.querySelector(".footer-row-label")?.classList.contains("tone-red")).toBe(true);
  });

  it("draws a name whose arm the vocabulary colors none in the resting ink", () => {
    const { panel } = drawPanel("children", { children: [{ ...CHILD_ROW, mark: { arm: { name: "inactive" } } }] });
    expect([...(panel.querySelector(".footer-row-label")?.classList ?? [])].filter((c) => c.startsWith("tone-"))).toEqual([]);
  });

  it("names the child the row selects", () => {
    const { panel } = drawPanel("children", { children: [CHILD_ROW] });
    expect(panel.querySelector(".footer-child-row")?.getAttribute("data-child")).toBe("ws-child");
  });

  it("refuses a mark naming an arm the vocabulary does not declare", () => {
    expect(() => drawPanel("children", { children: [{ ...CHILD_ROW, mark: { arm: { name: "chartreuse" } } }] })).toThrow(MalformedView);
  });

  it("refuses a mark with no arm", () => {
    expect(() => drawPanel("children", { children: [{ ...CHILD_ROW, mark: {} }] })).toThrow(MalformedView);
  });

  it("refuses a row with no select", () => {
    const view = expanded({ children: [CHILD_ROW] });
    const row = view.children?.rows[0] as unknown as { select: unknown };
    row.select = undefined;
    expect(() => drawPanel("children", {}, true, view)).toThrow(MalformedView);
  });

  it("refuses a row with no runtime", () => {
    expect(() => drawPanel("children", { children: [{ ...CHILD_ROW, runtime: undefined }] })).toThrow(MalformedView);
  });
});

// ---- the child-row table ----------------------------------------------------

/**
 * THE CHILDREN AND SUBSCRIPTIONS PANELS ARE ONE TABLE: the stylesheet lays the
 * child rows' columns out from `data-table="child-rows"`, so every section
 * drawing child rows must carry it, and the two panels' grids must be one.
 */
describe("the child-row table", () => {
  it.each(FOOTER_PANELS.map((panel) => [panel]))(
    "marks the %s section as the child-row table exactly when its rows are child rows",
    (selection) => {
      // Arrange / Act
      const { panel } = drawPanel(selection, oneEntryOf(selection));

      // Assert
      const drawsChildRows = panel.querySelector(".footer-child-row") !== null;
      expect([panel.getAttribute("data-table") === "child-rows", CHILD_ROW_PANELS.has(selection)]).toEqual([
        drawsChildRows,
        drawsChildRows,
      ]);
    },
  );

  it("lays the subscriptions panel out on the children panel's grid columns", () => {
    // Arrange
    const grid = (selection: "children" | "subscriptions"): string[] =>
      inDocument(drawPanel(selection, oneEntryOf(selection)).panel, (drawn) => [
        cascadedValue(drawn, "display"),
        cascadedValue(drawn, "grid-template-columns"),
      ]);

    // Act
    const subscriptions = grid("subscriptions");

    // Assert
    expect([subscriptions[0], subscriptions]).toEqual(["grid", grid("children")]);
  });
});

// ---- the subscriptions panel -----------------------------------------------

describe("the subscriptions panel", () => {
  it("draws the same cells a child row draws, in the same order, but for the close control's cell", () => {
    const cells = (panel: "children" | "subscriptions"): string[] => {
      const { panel: drawn } = drawPanel(panel, { [panel]: [CHILD_ROW] });
      const row = drawn.querySelector(".footer-child-row") as HTMLElement;
      return [...row.children].map((c) => c.getAttribute("data-column") ?? c.classList[0] ?? "");
    };
    expect(cells("subscriptions").slice(0, -1)).toEqual(cells("children").slice(0, -1));
    expect(cells("subscriptions")).toHaveLength(cells("children").length);
  });

  it("draws the same status mark a child row draws, with no chip glyph", () => {
    const { panel } = drawPanel("subscriptions", { subscriptions: [CHILD_ROW] });
    expect([panel.querySelector(".footer-row-main > .st")?.getAttribute("data-glyph"), panel.querySelector(".footer-glyph")]).toEqual([
      "dot",
      null,
    ]);
  });

  it("draws a followed workspace that has merged or closed with no mark and its name muted", () => {
    // Arrange
    const uninstall = installStylesheet();
    const { panel } = drawPanel("subscriptions", { subscriptions: [{ ...CHILD_ROW, mark: undefined }] });
    document.body.append(panel);

    // Act
    const row = panel.querySelector<HTMLElement>(".footer-child-row") as HTMLElement;
    const label = row.querySelector<HTMLElement>(".footer-row-label") as HTMLElement;

    // Assert
    expect([row.hasAttribute("data-settled"), row.querySelector(".st"), cascadedValue(label, "color")]).toEqual([
      true,
      null,
      "var(--muted)",
    ]);
    uninstall();
  });

  it("draws no close control, so a followed workspace is never closed from it", () => {
    const { panel } = drawPanel("subscriptions", { subscriptions: [CHILD_ROW] });
    expect(panel.querySelector(".footer-row-close")).toBeNull();
  });

  it("draws the followed workspace's name in its sidebar color", () => {
    const { panel } = drawPanel("subscriptions", { subscriptions: [CHILD_ROW] });
    expect(panel.querySelector(".footer-row-label")?.textContent).toBe("fix-flaky");
    expect(panel.querySelector(".footer-row-label")?.classList.contains("tone-red")).toBe(true);
  });

  it("refuses a row with no runtime", () => {
    expect(() => drawPanel("subscriptions", { subscriptions: [{ ...CHILD_ROW, runtime: undefined }] })).toThrow(MalformedView);
  });
});

/**
 * A CHILD ROW IS A SUBAGENT ROW'S SHAPE (owner request, 2026-11-27): the
 * status icon and name lead in the main cell as the row's title, the summary
 * follows in a column of its own (owner request, 2026-11-30), then the agents panel's tokens, duration, model and caret columns, filled
 * with the child's own figures. The status column was dropped (owner request,
 * 2026-12-02).
 */
describe("the children panel's columns", () => {
  let uninstall: () => void = () => undefined;
  afterEach(() => {
    uninstall();
    uninstall = () => undefined;
  });

  /** The classes (or column name) of EL's children, in order. */
  const cells = (el: Element): string[] =>
    [...el.children].map((c) => c.getAttribute("data-column") ?? c.classList[0] ?? "");

  /** A drawn children panel, its header and its first row. */
  function drawn(rows: Array<Omit<typeof CHILD_ROW, "tokens" | "model"> & { tokens?: { text: string }; model?: { text: string } }> = [CHILD_ROW]) {
    const { panel } = drawPanel("children", { children: rows });
    const row = panel.querySelector<HTMLElement>(".footer-child-row");
    if (row === null) throw new Error("the panel drew no row");
    return { panel, row };
  }

  /** DRAWN, attached to the document with the real stylesheet installed. */
  function styled() {
    uninstall = installStylesheet();
    const out = drawn();
    document.body.append(out.panel);
    return out;
  }

  it("draws each row as the grid's six cells: main, summary, tokens, duration, model, close X", () => {
    // Arrange / Act
    const { row } = drawn();
    // Assert
    expect(cells(row)).toEqual([
      "footer-row-main",
      "footer-row-description",
      "footer-row-tokens",
      "footer-row-clock",
      "footer-row-model",
      "footer-row-close",
    ]);
  });

  it("reveals the finish choice from the X, finishing nothing and selecting nothing", async () => {
    // Arrange
    const { panel, revealed, h } = drawPanel("children", { children: [CHILD_ROW] });
    // Act
    panel.querySelector<HTMLElement>(".footer-row-close-x")?.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    await settle();
    // Assert
    expect([panel.querySelector<HTMLElement>(".footer-row-close .sb-confirm")?.hidden, h.calls.finishWorkspace, revealed]).toEqual([false, [], []]);
  });

  it.each(["delivered", "abandoned"] as const)("finishes the child as %s from the X's choice, without selecting it", async (outcome) => {
    // Arrange
    const { panel, revealed, h } = drawPanel("children", { children: [CHILD_ROW] });
    panel.querySelector<HTMLElement>(".footer-row-close-x")?.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    // Act
    panel.querySelector<HTMLElement>(`.footer-row-close [data-outcome="${outcome}"]`)?.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    await settle();
    // Assert
    expect([h.calls.finishWorkspace.map((r) => [r.workspace?.id, r.outcome.case]), revealed]).toEqual([[["ws-child", outcome]], []]);
  });

  it("draws the daemon's refusal of the finish beside the choice", async () => {
    // Arrange
    const { panel } = drawPanel("children", { children: [CHILD_ROW] }, true, undefined, {
      finishWorkspace: () =>
        create(FinishWorkspaceResponseSchema, {
          result: { case: "error", value: { cause: { case: "blocked", value: {} } } },
        }),
    });
    // Act
    panel.querySelector<HTMLElement>('.footer-row-close [data-outcome="delivered"]')?.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    await settle();
    // Assert
    expect(panel.querySelector(".refusal[data-arm]")?.getAttribute("data-arm")).toBe("blocked");
  });

  it("lays the X out as the row's last cell in place of a caret", () => {
    // Arrange
    const row = document.createElement("div");
    const x = document.createElement("button");
    // Act
    layFigureColumns(row, document.createElement("span"), [], { tokens: document.createElement("i"), runtime: document.createElement("b"), model: document.createElement("u") }, x);
    // Assert
    expect(row.lastElementChild).toBe(x);
  });

  it("draws the child's status icon and name as the title in the leftmost cell", () => {
    // Arrange / Act
    const { row } = drawn();
    const main = row.firstElementChild;
    // Assert
    expect([
      main?.classList.contains("footer-row-main"),
      main?.querySelector(".st") !== null,
      main?.querySelector(".footer-row-label")?.textContent,
      main?.querySelector(".footer-row-summary"),
    ]).toEqual([true, true, CHILD_ROW.name.text, null]);
  });

  it("draws the child's summary in the column right of the title, verbatim", () => {
    // Arrange / Act
    const { row } = drawn();
    const summary = row.children[1];
    // Assert
    expect([summary?.classList.contains("footer-row-summary"), summary?.textContent]).toEqual([
      true,
      "Fix the flaky reconnect test",
    ]);
  });

  it("draws a name whose arm the vocabulary colors in that color", () => {
    // Arrange
    const { row } = styled();
    // Act
    const label = row.querySelector<HTMLElement>(".footer-row-label") as HTMLElement;
    // Assert
    expect(cascadedValue(label, "color")).toBe("var(--err)");
  });

  it("leads the main cell with the status mark then the name", () => {
    // Arrange / Act
    const { row } = drawn();
    // Assert
    expect(cells(row.querySelector(".footer-row-main") as HTMLElement)).toEqual([
      "st",
      "footer-row-label",
    ]);
  });

  it("draws the child's session tokens verbatim", () => {
    // Arrange / Act
    const { row } = drawn();
    // Assert
    expect(row.querySelector(".footer-row-tokens")?.textContent).toBe("88.1k");
  });

  it("keeps a child with no token data yet at six cells, its tokens cell empty", () => {
    // Arrange / Act
    const { row } = drawn([{ ...CHILD_ROW, tokens: undefined }]);
    // Assert
    expect([row.children.length, row.querySelector(".footer-row-tokens")?.textContent]).toEqual([6, ""]);
  });

  it("ticks the child's duration from its creation instant", () => {
    // Arrange / Act
    const { row } = drawn();
    // Assert
    expect(row.querySelector(".footer-row-clock")?.textContent).toBe("2m 5s");
  });

  it("draws the child's model text verbatim", () => {
    // Arrange / Act
    const { row } = drawn();
    // Assert
    expect(row.querySelector(".footer-row-model")?.textContent).toBe("Opus 5");
  });

  it("draws the child's unknown token dash verbatim", () => {
    // Arrange / Act
    const { row } = drawn([{ ...CHILD_ROW, tokens: { text: "—" } }]);
    // Assert
    expect(row.querySelector(".footer-row-tokens")?.textContent).toBe("—");
  });

  it("keeps a modelless child at six cells, its model cell empty", () => {
    // Arrange / Act
    const { row } = drawn([{ ...CHILD_ROW, model: undefined }]);
    // Assert
    expect([row.children.length, row.querySelector(".footer-row-model")?.textContent]).toEqual([6, ""]);
  });

  it("lays the panel out as one grid of six columns", () => {
    // Arrange
    const { panel } = styled();
    // Act
    const grid = [cascadedValue(panel, "display"), cascadedValue(panel, "grid-template-columns").replace(/\s+/g, " ")];
    // Assert
    expect(grid).toEqual([
      "grid",
      "minmax(0, max-content) minmax(0, 1fr) minmax(var(--footer-tokens-col-min), max-content) minmax(var(--footer-duration-col-min), max-content) max-content auto",
    ]);
  });

  it.each([
    ["a row", ".footer-child-row"],
  ])("has %s take the section's columns through subgrid", (_name, selector) => {
    // Arrange
    const { panel } = styled();
    const el = panel.querySelector(selector) as HTMLElement;
    // Act
    const columns = [cascadedValue(el, "display"), cascadedValue(el, "grid-template-columns")];
    // Assert
    expect(columns).toEqual(["grid", "subgrid"]);
  });

  it.each([
    ["a row's summary cell", ".footer-child-row > .footer-row-summary"],
    ["a row's tokens cell", ".footer-child-row > .footer-row-tokens"],
    ["a row's duration cell", ".footer-child-row > .footer-row-clock"],
    ["a row's model cell", ".footer-child-row > .footer-row-model"],
  ])("draws the bar left of %s at the row delimiters' thickness and color", (_name, selector) => {
    // Arrange
    const { panel } = styled();
    const el = panel.querySelector(selector) as HTMLElement;
    // Act
    const bar = ["width", "style", "color"].map((part) => cascadedValue(el, `border-left-${part}`));
    // Assert
    expect(bar).toEqual(["1px", "solid", "var(--border)"]);
  });

  it.each([
    ["a row's summary cell", ".footer-child-row > .footer-row-summary"],
  ])("reads %s left to right", (_name, selector) => {
    // Arrange
    const { panel } = styled();
    const el = panel.querySelector(selector) as HTMLElement;
    // Act
    const align = cascadedValue(el, "text-align");
    // Assert
    expect(align).toBe("left");
  });
});

/**
 * ONE ROW SHAPE FOR SUBAGENTS AND CHILDREN: both row kinds
 * are laid out by `layFigureColumns`, which stamps their mark, and both end on the same figure cells, so a row kind that
 * hand-rolls its columns fails here rather than drifting silently.
 */
describe("the figure columns", () => {
  /** The class of each of ROW's last four cells. */
  const tail = (row: Element): string[] => [...row.children].slice(-4).map((c) => c.classList[0] ?? "");

  it.each([
    ["a subagent row", "agents" as const, { agents: [AGENT_ROW] }, ".footer-row"],
    ["a child row", "children" as const, { children: [CHILD_ROW] }, ".footer-child-row"],
  ])("lays out %s through the shared helper", (_name, selection, init, selector) => {
    // Arrange / Act
    const { panel } = drawPanel(selection, init);
    // Assert
    expect(panel.querySelector(selector)?.hasAttribute(FIGURE_COLUMNS_ATTRIBUTE)).toBe(true);
  });

  it("ends a subagent row and a child row on the same figure cells", () => {
    // Arrange / Act
    const agent = drawPanel("agents", { agents: [AGENT_ROW] }).panel.querySelector(".footer-row") as Element;
    const child = drawPanel("children", { children: [CHILD_ROW] }).panel.querySelector(".footer-child-row") as Element;
    // Assert
    expect([tail(agent), tail(child)]).toEqual([
      ["footer-row-tokens", "footer-row-clock", "footer-row-model", "footer-row-caret"],
      ["footer-row-tokens", "footer-row-clock", "footer-row-model", "footer-row-close"],
    ]);
  });

  it("lays a row out as main, the leading cells, then tokens, duration, model and caret", () => {
    // Arrange
    const row = document.createElement("div");
    const main = document.createElement("span");
    const lead = document.createElement("span");
    const figures = { tokens: document.createElement("i"), runtime: document.createElement("b"), model: document.createElement("u") };
    // Act
    layFigureColumns(row, main, [lead], figures);
    // Assert
    expect([...row.children]).toEqual([main, lead, figures.tokens, figures.runtime, figures.model, expect.any(HTMLElement)]);
    expect([row.classList.contains("footer-columns"), row.lastElementChild?.textContent]).toEqual([true, "▸"]);
  });
});

/**
 * NO EXPANDED SECTION DRAWS COLUMN TITLES (owner request, 2026-12-07): the
 * figures label themselves, so no panel carries a title row above its rows.
 */
describe("no expanded section draws column titles", () => {
  const PANELS = ["tokens", "agents", "tasks", "shells", "monitors", "crons", "children", "subscriptions"] as const;

  it.each(PANELS)("draws no column title in the %s panel", (selection) => {
    // Arrange / Act
    const { panel } = drawPanel(selection, oneEntryOf(selection));
    // Assert
    expect(panel.querySelectorAll(".footer-column-header, [data-column]").length).toBe(0);
  });

  it.each([
    ["agents", "agents" as const, ".footer-row"],
    ["children", "children" as const, ".footer-child-row"],
    ["subscriptions", "subscriptions" as const, ".footer-child-row"],
  ])("still draws the %s panel's data rows", (_name, selection, rowSelector) => {
    // Arrange / Act
    const { panel } = drawPanel(selection, oneEntryOf(selection));
    // Assert
    expect(panel.querySelectorAll(rowSelector).length).toBe(1);
  });

  it.each(["children", "subscriptions"] as const)("opens the %s panel on its first data row", (selection) => {
    // Arrange / Act
    const { panel } = drawPanel(selection, oneEntryOf(selection));
    // Assert
    expect(panel.firstElementChild?.classList.contains("footer-child-row")).toBe(true);
  });
});

// ---- the crons panel -------------------------------------------------------

describe("the crons panel", () => {
  it("draws the vendor's schedule verbatim", () => {
    const { panel } = drawPanel("crons", { crons: [CRON_ROW] });
    expect(panel.querySelector(".footer-row-label")?.textContent).toBe("every 5 min");
  });

  it("draws the job's prompt verbatim", () => {
    const { panel } = drawPanel("crons", { crons: [CRON_ROW] });
    expect(panel.querySelector(".footer-row-description")?.textContent).toBe("check the queue");
  });

  it("counts down to the next fire when the daemon resolved one", () => {
    const { panel } = drawPanel("crons", {
      crons: [{ ...CRON_ROW, nextFire: { fireAtMs: BigInt(NOW + 312_000) } }],
    });
    expect(panel.querySelector("[data-countdown]")?.textContent).toBe("5m 12s");
  });

  it("draws the schedule alone when the daemon could not resolve a next fire", () => {
    const { panel } = drawPanel("crons", { crons: [CRON_ROW] });
    expect(panel.querySelector("[data-countdown]")).toBeNull();
  });

  it.each([
    ["recurring", { recurring: {} }],
    ["durable", { durable: {} }],
  ])("draws the %s marker when the job carries it", (marker, extra) => {
    const { panel } = drawPanel("crons", { crons: [{ ...CRON_ROW, ...extra }] });
    expect(panel.querySelector(`[data-marker="${marker}"]`)).not.toBeNull();
  });

  it("is NOT a jump target: a job has no feed bubble", () => {
    const { panel } = drawPanel("crons", { crons: [CRON_ROW] });
    expect(panel.querySelector("[data-jump]")).toBeNull();
  });

  it("draws a pending wakeup alone as a row, not the empty line", () => {
    const { panel } = drawPanel("crons", { wakeup: {} });
    expect(panel.querySelector("[data-empty]")).toBeNull();
    expect(panel.querySelector("[data-wakeup] .footer-row-label")?.textContent).toBe("wakeup");
  });

  it("draws the wakeup row ahead of the cron rows", () => {
    const { panel } = drawPanel("crons", { crons: [CRON_ROW], wakeup: {} });
    const rows = panel.querySelectorAll("[data-row]");
    expect(rows).toHaveLength(2);
    expect(rows[0].hasAttribute("data-wakeup")).toBe(true);
  });

  it("draws the wakeup's reason verbatim when it has one", () => {
    const { panel } = drawPanel("crons", { wakeup: { reason: { text: "waiting on CI" } } });
    expect(panel.querySelector("[data-wakeup] .footer-row-description")?.textContent).toBe(
      "waiting on CI",
    );
  });

  it("draws no reason when the wakeup has none", () => {
    const { panel } = drawPanel("crons", { wakeup: {} });
    expect(panel.querySelector("[data-wakeup] .footer-row-description")).toBeNull();
  });

  it("counts down to the wakeup when the daemon sent its instant", () => {
    const { panel } = drawPanel("crons", { wakeup: { wakeAt: { wakeAtMs: BigInt(NOW + 312_000) } } });
    expect(panel.querySelector("[data-wakeup] [data-countdown]")?.textContent).toBe("5m 12s");
  });

  it("draws no countdown while the wakeup's instant is unconfirmed", () => {
    const { panel } = drawPanel("crons", { wakeup: {} });
    expect(panel.querySelector("[data-countdown]")).toBeNull();
  });

  it("does not make the wakeup a jump target", () => {
    const { panel } = drawPanel("crons", { wakeup: {} });
    expect(panel.querySelector("[data-jump]")).toBeNull();
  });

  it("refuses a wakeup instant past the safe integer range", () => {
    expect(() =>
      drawPanel("crons", { wakeup: { wakeAt: { wakeAtMs: BigInt(Number.MAX_SAFE_INTEGER) + 1n } } }),
    ).toThrow(MalformedView);
  });
});

describe("rowText", () => {
  it("draws its text verbatim under its class", () => {
    const span = rowText("footer-row-label", "every 5 min");
    expect([span.tagName, span.className, span.textContent]).toEqual([
      "SPAN",
      "footer-row-label",
      "every 5 min",
    ]);
  });
});

describe("countdownClock", () => {
  it("ticks the remaining duration to its instant", () => {
    const h = harness();
    const deps = { ctx: h.ctx } as ExpandedDeps;
    expect(countdownClock(BigInt(NOW + 65_000), deps, "x").textContent).toBe("1m 5s");
  });

  it("refuses an instant past the safe integer range", () => {
    const h = harness();
    const deps = { ctx: h.ctx } as ExpandedDeps;
    expect(() => countdownClock(BigInt(Number.MAX_SAFE_INTEGER) + 1n, deps, "x")).toThrow(MalformedView);
  });

  it("is the one countdown both scheduled-job rows draw", () => {
    const at = { fireAtMs: BigInt(NOW + 65_000) };
    const { panel } = drawPanel("crons", {
      crons: [{ ...CRON_ROW, nextFire: at }],
      wakeup: { wakeAt: { wakeAtMs: at.fireAtMs } },
    });
    const h = harness();
    const reference = countdownClock(at.fireAtMs, { ctx: h.ctx } as ExpandedDeps, "x");
    const shape = (el: Element) => [el.tagName, el.className, el.getAttributeNames().sort(), el.textContent];
    const clocks = [...panel.querySelectorAll("[data-countdown]")];
    expect(clocks).toHaveLength(2);
    for (const clock of clocks) expect(shape(clock)).toEqual(shape(reference));
  });
});

describe("an arm this build has no case for", () => {
  it("refuses a PANEL selection the bundle has no drawing for", () => {
    // ARRANGE
    const h = harness();
    // ACT / ASSERT
    expect(() =>
      drawFooterExpanded(expanded(), "sessions" as FooterPanel, { ctx: h.ctx, stops: createStopControls(h.ctx, () => undefined), notices: createJumpNotices(), redraw: () => undefined,
        selectDetachedWork: async () => true,
      }),
    ).toThrow(MalformedView);
  });

  it("refuses a TOKENS VERDICT arm the bundle cannot name", () => {
    // ARRANGE — legal, then poked: `create` drops an unknown case.
    const view = expanded({
      tokens: {
        contextGrowth: {},

        input: {},
        cacheRead: {},
        cacheWrite: {},
        output: {},
        thinking: {},
        firstToken: {},
        verdict: { verdict: { case: "complete", value: {} } },
      },
    });
    (
      view.tokens as unknown as { verdict: { verdict: { case: string; value: unknown } } }
    ).verdict.verdict = { case: "unaudited", value: {} };
    // ACT / ASSERT
    expect(() => drawPanel("tokens", {}, true, view)).toThrow(MalformedView);
  });

  it("refuses a TASK STATUS arm the bundle cannot name", () => {
    const view = expanded({
      tasks: [{ status: { status: { case: "pending", value: {} } }, subject: { text: "x" } }],
    });
    const row = (
      view.tasks as unknown as {
        rows: { status: { status: { case: string; value: unknown } } }[];
      }
    ).rows[0];
    row.status.status = { case: "abandoned", value: {} };
    expect(() => drawPanel("tasks", {}, true, view)).toThrow(MalformedView);
  });
});

// ---- the click invariant ---------------------------------------------------

/** One field of a forwarded record's context. */
function field(record: ClientLogRecord, key: string): unknown {
  return record.context?.[key];
}

/** What one click on the first jump row came to. */
interface Outcome {
  selected: boolean;
  notice: boolean;
}

/** Click the first jump row in PANEL and read what the click came to. */
async function clickFirstJump(drawn: Drawn, reached: boolean): Promise<Outcome> {
  drawn.panel.querySelector<HTMLElement>(".footer-row-jump")?.dispatchEvent(new MouseEvent("click"));
  await settle();
  return {
    selected: drawn.revealed.length === 1 && reached,
    notice: drawn.panel.querySelector(".footer-row-unreachable")?.textContent === "not on screen",
  };
}

/** AGENT_ROW, waiting for the API until GIVESUPINMS from now. */
function waitingRow(givesUpInMs: number) {
  return {
    ...AGENT_ROW,
    state: {
      case: "waitingForApi" as const,
      value: {
        failedAtMs: BigInt(NOW - 60_000),
        givesUpAtMs: BigInt(NOW + givesUpInMs),
        resumesDelivered: 0,
      },
    },
  };
}

describe("the agents panel: what each agent is doing", () => {
  it("stamps a running agent's state on its row", () => {
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    expect(panel.querySelector(".footer-row-jump")?.getAttribute("data-state")).toBe("running");
  });

  it("draws nothing more for a running agent", () => {
    const { panel } = drawPanel("agents", { agents: [AGENT_ROW] });
    expect(panel.querySelector(".footer-row-state")).toBeNull();
  });

  it("stamps a waiting agent's state on its row", () => {
    const { panel } = drawPanel("agents", { agents: [waitingRow(24 * 60_000)] });
    expect(panel.querySelector(".footer-row-jump")?.getAttribute("data-state")).toBe("waitingForApi");
  });

  it("draws the wait with the give-up countdown", () => {
    const { panel } = drawPanel("agents", { agents: [waitingRow(24 * 60_000)] });
    expect(panel.querySelector(".footer-row-state")?.textContent).toBe(
      "waiting for the API · gives up in 24m",
    );
  });

  it("ticks the give-up countdown down on the shared clock", () => {
    const { panel } = drawPanel("agents", { agents: [waitingRow(24 * 60_000)] });
    vi.advanceTimersByTime(60_000);
    expect(panel.querySelector(".footer-row-state [data-countdown]")?.textContent).toBe("gives up in 23m");
  });

  it("floors a give-up deadline already past rather than counting backwards", () => {
    const { panel } = drawPanel("agents", { agents: [waitingRow(-5_000)] });
    expect(panel.querySelector(".footer-row-state [data-countdown]")?.textContent).toBe("gives up in 0m");
  });

  it("refuses a row whose state sets no arm", () => {
    expect(() => drawPanel("agents", { agents: [{ ...AGENT_ROW, state: undefined }] })).toThrow(
      MalformedView,
    );
  });

  it("refuses a state arm the bundle cannot name", () => {
    const view = expanded({ agents: [AGENT_ROW] });
    const row = view.agents?.rows[0] as unknown as { state: unknown };
    row.state = { case: "hibernating", value: {} };
    expect(() => drawPanel("agents", {}, true, view)).toThrow(MalformedView);
  });
});

describe("the click invariant: exactly one outcome, never neither", () => {
  const cases: {
    name: string;
    row: Record<string, unknown>;
    panel: "agents" | "shells" | "monitors";
    select: () => Promise<boolean>;
    reached: boolean;
    want: Outcome;
  }[] = [
    {
      name: "a known entry that lands is selected, with no notice",
      row: AGENT_ROW,
      panel: "agents",
      select: async () => true,
      reached: true,
      want: { selected: true, notice: false },
    },
    {
      name: "a known entry the feed cannot bring on screen shows the notice",
      row: AGENT_ROW,
      panel: "agents",
      select: async () => false,
      reached: false,
      want: { selected: false, notice: true },
    },
    {
      name: "a known entry whose selection answer is unreadable shows the notice",
      row: SHELL_ROW,
      panel: "shells",
      select: async () => {
        throw new MalformedView("OpenFeedResponse.result", "a oneof sets no arm");
      },
      reached: false,
      want: { selected: false, notice: true },
    },
    {
      name: "a known entry whose selection throws shows the notice",
      row: SHELL_ROW,
      panel: "shells",
      select: async () => {
        throw new Error("the reveal broke");
      },
      reached: false,
      want: { selected: false, notice: true },
    },
    {
      name: "an entry the feed has not drawn shows the notice without asking the feed",
      row: { ...AGENT_ROW, jump: unresolvedFor("notDrawn") },
      panel: "agents",
      select: async () => true,
      reached: false,
      want: { selected: false, notice: true },
    },
    {
      name: "a monitor's card that lands is selected and draws no notice",
      row: MONITOR_ROW,
      panel: "monitors",
      select: async () => true,
      reached: true,
      want: { selected: true, notice: false },
    },
    {
      name: "an unplaced monitor shows the notice without asking the feed",
      row: { ...MONITOR_ROW, jump: unresolvedFor("notDrawn") },
      panel: "monitors",
      select: async () => true,
      reached: false,
      want: { selected: false, notice: true },
    },
  ];

  it.each(cases)("$name", async ({ row, panel, select, reached, want }) => {
    // Arrange
    const drawn = drawPanel(panel, { [panel]: [row] }, select);

    // Act
    const got = await clickFirstJump(drawn, reached);

    // Assert
    expect(got).toEqual(want);
  });

  it.each(cases)("never neither: $name", async ({ row, panel, select, reached }) => {
    // Arrange
    const drawn = drawPanel(panel, { [panel]: [row] }, select);

    // Act
    const got = await clickFirstJump(drawn, reached);

    // Assert: exactly one of the two outcomes, every arm.
    expect(Number(got.selected) + Number(got.notice)).toBe(1);
  });

  it("does not ask the feed for an unresolved row", async () => {
    // Arrange
    const drawn = drawPanel("agents", { agents: [{ ...AGENT_ROW, jump: unresolvedFor("notDrawn") }] });

    // Act
    await clickFirstJump(drawn, false);

    // Assert
    expect(drawn.revealed).toHaveLength(0);
  });

  it("refuses a jump that sets no arm", () => {
    expect(() =>
      drawPanel("agents", { agents: [{ ...AGENT_ROW, jump: {} }] }),
    ).toThrow(MalformedView);
  });

  it("refuses an unresolved jump that states no reason", () => {
    expect(() =>
      drawPanel("agents", {
        agents: [{ ...AGENT_ROW, jump: { target: { case: "unresolved" as const, value: {} } } }],
      }),
    ).toThrow(MalformedView);
  });

  it("refuses a row with no work id", () => {
    expect(() => drawPanel("shells", { shells: [{ ...SHELL_ROW, work: undefined }] })).toThrow(
      MalformedView,
    );
  });
});

describe("the not-on-screen record", () => {
  it.each([
    {
      name: "an unresolved row names its work, kind, the missing entry and the reason",
      row: { ...AGENT_ROW, jump: unresolvedFor("notDrawn") },
      panel: "agents" as const,
      want: { work_id: "work-a", kind: "agents", feed_id: "unresolved", jump: "notDrawn", reason: "notDrawn" },
      level: "warn",
    },
    {
      name: "a known entry that did not land names the entry it tried",
      row: AGENT_ROW,
      panel: "agents" as const,
      want: { work_id: "work-a", kind: "agents", feed_id: "bubble-1", jump: "entry", reason: "entry_not_revealed" },
      level: "warn",
    },
    {
      name: "an unplaced monitor names its work, kind and the missing card",
      row: { ...MONITOR_ROW, jump: unresolvedFor("notDrawn") },
      panel: "monitors" as const,
      want: { work_id: "work-m", kind: "monitors", feed_id: "unresolved", jump: "notDrawn", reason: "notDrawn" },
      level: "warn",
    },
  ])("$name", async ({ row, panel, want, level }) => {
    // Arrange
    const capture = captureLogRecords();
    const drawn = drawPanel(panel, { [panel]: [row] }, false);

    // Act
    await clickFirstJump(drawn, false);

    // Assert
    const record = await forwardedRecord(capture, "footer.expanded.jump-unreachable");
    expect(record.level.case).toBe(level);
    for (const [key, value] of Object.entries(want)) expect(field(record, key)).toBe(value);
  });

  it("records an unreadable selection answer at error and files it", async () => {
    // Arrange
    const capture = captureLogRecords();
    const drawn = drawPanel("shells", { shells: [SHELL_ROW] }, async () => {
      throw new MalformedView("OpenFeedResponse.result", "a oneof sets no arm");
    });

    // Act
    await clickFirstJump(drawn, false);

    // Assert
    const record = await forwardedRecord(capture, "footer.expanded.jump-undecodable");
    expect(record.level.case).toBe("error");
    expect(field(record, "work_id")).toBe("work-s");
    expect(drawn.h.sink.reported).toContain("frameUndecodable");
  });

  it("records a thrown selection at error with its cause", async () => {
    // Arrange
    const capture = captureLogRecords();
    const drawn = drawPanel("shells", { shells: [SHELL_ROW] }, async () => {
      throw new Error("the reveal broke");
    });

    // Act
    await clickFirstJump(drawn, false);

    // Assert
    const record = await forwardedRecord(capture, "footer.expanded.jump-failed");
    expect(record.level.case).toBe("error");
    expect(field(record, "cause")).toBe("Error: the reveal broke");
  });

  it("clears a standing notice when a later click selects", async () => {
    // Arrange: the first click misses, the second lands.
    let answer = false;
    const drawn = drawPanel("agents", { agents: [AGENT_ROW] }, async () => answer);
    await clickFirstJump(drawn, false);
    answer = true;

    // Act
    const got = await clickFirstJump(drawn, true);

    // Assert
    expect(got.notice).toBe(false);
  });
});

describe("the section keeps the reader's scroll", () => {
  it("caps the section at four rows", () => {
    expect(EXPANDED_FOOTER_MAX_ROWS).toBe(4);
  });

  it("carries the cap in the markup for the stylesheet to read", () => {
    const { panel } = drawPanel("shells", { shells: [SHELL_ROW] });
    expect(panel.style.getPropertyValue("--pfooter-sheet-rows")).toBe("4");
  });

  it("scrolls one-row-tall child rows past the ceiling, deciding from the drawn height", () => {
    // Arrange
    const children = Array.from({ length: EXPANDED_FOOTER_MAX_ROWS + 1 }, (_unused, index) => ({
      ...CHILD_ROW,
      select: { target: { id: `ws-child-${index}` } },
    }));
    const uninstall = installStylesheet();

    // Act
    const { panel } = drawPanel("children", { children });
    document.body.append(panel);
    const rows = [...panel.querySelectorAll(".footer-child-row")];
    const seen = {
      rows: rows.length,
      overflow: cascadedValue(panel, "overflow-y"),
      shrinks: [...new Set(rows.map((row) => cascadedValue(row, "flex-shrink")))],
      ceiling: panel.style.getPropertyValue("--pfooter-sheet-rows"),
    };
    panel.remove();
    uninstall();

    // Assert: five rows plus the header line overflow a ceiling of four row
    // heights, and no row shrinks to fit it, so the box scrolls.
    expect(seen).toEqual({ rows: 5, overflow: "auto", shrinks: ["0"], ceiling: "4" });
  });

  it("never toggles a scrolls class on the section, at or past the cap", () => {
    // Arrange
    const draw = (rows: number) =>
      drawPanel("shells", {
        shells: Array.from({ length: rows }, (_unused, index) => ({ ...SHELL_ROW, work: { value: `work-${index}` } })),
      }).panel.classList.contains("scrolls");

    // Act / Assert
    expect([draw(4), draw(5)]).toEqual([false, false]);
  });

  it("redraws a push's rows inside the section it already drew", () => {
    // Arrange
    const h = harness();
    const deps: ExpandedDeps = {
      ctx: h.ctx,
      stops: createStopControls(h.ctx, () => undefined),
      notices: createJumpNotices(),
      redraw: () => undefined,
      selectDetachedWork: async () => true,
    };
    const first = drawFooterExpanded(expanded({ shells: [SHELL_ROW] }), "shells", deps, null);

    // Act
    const second = drawFooterExpanded(expanded({ shells: [SHELL_ROW] }), "shells", deps, first);

    // Assert
    expect(second).toBe(first);
  });

  it("keeps the reader's scroll position across a push", () => {
    // Arrange: the reader has scrolled the section.
    const h = harness();
    const deps: ExpandedDeps = {
      ctx: h.ctx,
      stops: createStopControls(h.ctx, () => undefined),
      notices: createJumpNotices(),
      redraw: () => undefined,
      selectDetachedWork: async () => true,
    };
    const shells = Array.from({ length: 6 }, (_unused, index) => ({ ...SHELL_ROW, work: { value: `w-${index}` } }));
    const first = drawFooterExpanded(expanded({ shells }), "shells", deps, null);
    if (first === null) throw new Error("not drawn");
    document.body.replaceChildren(first);
    first.scrollTop = 40;

    // Act
    drawFooterExpanded(expanded({ shells }), "shells", deps, first);

    // Assert
    expect(first.scrollTop).toBe(40);
  });

  it("starts a fresh section for a different panel", () => {
    // Arrange
    const h = harness();
    const deps: ExpandedDeps = {
      ctx: h.ctx,
      stops: createStopControls(h.ctx, () => undefined),
      notices: createJumpNotices(),
      redraw: () => undefined,
      selectDetachedWork: async () => true,
    };
    const shells = drawFooterExpanded(expanded({ shells: [SHELL_ROW] }), "shells", deps, null);

    // Act
    const monitors = drawFooterExpanded(expanded({ monitors: [MONITOR_ROW] }), "monitors", deps, shells);

    // Assert
    expect(monitors).not.toBe(shells);
  });
});

// ---- the rows' figures cell ------------------------------------------------

describe("rowFigures", () => {
  it("is the figures cell", () => {
    expect(rowFigures().className).toBe("footer-row-figures");
  });

  it("holds its children in the order given", () => {
    const clock = document.createElement("span");
    const caret = document.createElement("span");
    expect([...rowFigures(clock, caret).children]).toEqual([clock, caret]);
  });

  it.each([
    ["shells", { shells: [SHELL_ROW] }, 2],
    ["monitors", { monitors: [MONITOR_ROW] }, 2],
    ["crons", { crons: [{ ...CRON_ROW, nextFire: { fireAtMs: BigInt(NOW + 60_000) } }] }, 1],
    ["crons", { wakeup: { wakeAt: { wakeAtMs: BigInt(NOW + 60_000) } } }, 1],
  ] as const)("is the one figures cell a %s row draws", (selection, init, children) => {
    const { panel } = drawPanel(selection, init);
    const cells = panel.querySelectorAll(".footer-row-figures");
    expect(cells).toHaveLength(1);
    expect(cells[0]?.children).toHaveLength(children);
  });
});
