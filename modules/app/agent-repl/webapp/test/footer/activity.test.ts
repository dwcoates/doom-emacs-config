// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { createTicker } from "../../src/clock.js";
import { create } from "@bufbuild/protobuf";
import {
  FooterActivityUsageFiguresSchema,
  FooterAllowanceSchema,
  FooterMoneySchema,
  FooterMonthlySpendSchema,
  FooterStatusActivityUpdateSchema,
  FooterStatusSchema,
  type FooterActivityUsageFigures,
} from "../../../proto/gen/ts/frontend/v1/footer_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import {
  FOOTER_RATE_SEPARATOR_GAP,
  INTERRUPTING_TEXT,
  MONTHLY_SPEND_GAP,
  USAGE_UNOBSERVED_TEXT,
  drawFooterDeployActivity,
  drawFooterMonthlySpend,
  drawFooterRateDivider,
  drawFooterStatusActivity,
  drawLabelledAllowance,
  footerCountdownSpan,
  formatMoney,
  orderedAllowances,
  weeklyPace,
  type FooterActivity,
} from "../../src/footer/activity.js";
import { cascadedValue, installStylesheet } from "../stylesheet.js";
import { activityDatumClass } from "../../src/footer/tones.js";
import { pressurePercentColor } from "../../src/pressure-color.js";

/**
 * Every `FooterAllowance.status` arm, read off the generated schema.
 *
 * Read directly here rather than through `src/footer/tones.ts`: the colour
 * chain that once lived there (`ALLOWANCE_ARM_CLASS`) was removed as dead
 * code once the rate-limit line stopped painting an allowance
 * colour, but this suite still needs the arm set itself to parametrize its
 * assertions about `drawFooterAllowance`.
 */
const FOOTER_ALLOWANCE_STATUS_CASES: readonly string[] = (
  FooterAllowanceSchema.oneofs.find((oneof) => oneof.name === "status")
    ?.fields ?? []
).map((field) => field.localName);

/** The color a footer percent of PERCENT is painted, as the DOM reports it. */
function paintedAs(percent: number): string {
  const probe = document.createElement("span");
  probe.style.color = pressurePercentColor(percent);
  return probe.style.color;
}
import { harness } from "./harness.js";
import { SETTLED_ARMS, USAGE_BEARING_ARMS, usageActivity, type UsageFixture } from "./usage-line.js";

/** Every test's clock reads from here, so a countdown's arithmetic is exact. */
const NOW = 1_800_000_000_000;

beforeEach(() => {
  vi.useFakeTimers();
  vi.setSystemTime(NOW);
});
afterEach(() => {
  vi.useRealTimers();
});

// ---- fixtures ---------------------------------------------------------------

/**
 * The activity message of STATUSCASE carrying INIT, built through the status
 * arm so its type is the generated one. The one cast: the arm is named at run
 * time, so there is no static type to build it under.
 */
function activityOf(statusCase: string, init: Record<string, unknown>): FooterActivity {
  const status = create(FooterStatusSchema, {
    status: { case: statusCase, value: { activity: init } },
  } as never).status;
  const activity = (status.value as { activity?: FooterActivity } | undefined)?.activity;
  if (activity === undefined) throw new Error(`no fixture: the ${statusCase} status carries no activity`);
  return activity;
}

/** Draw ACTIVITY's cell. */
function draw(activity: FooterActivity): HTMLElement {
  return drawFooterStatusActivity(activity, { ctx: harness().ctx }, "FooterStatus.activity");
}

/** Draw STATUSCASE's cell carrying INIT. */
function drawCell(statusCase: string, init: Record<string, unknown>): HTMLElement {
  return draw(activityOf(statusCase, init));
}

/** The idle cell drawing the account's usage. */
function usageCell(fixture: UsageFixture = {}): HTMLElement {
  return drawCell("idle", usageActivity("idle", fixture));
}

/** FIGURES as the generated message. */
function usageFigures(figures: Record<string, unknown>): FooterActivityUsageFigures {
  return create(FooterActivityUsageFiguresSchema, figures as never);
}

/** A cause line standing since ATMS. */
function causeOf(text: string, atMs: bigint = BigInt(NOW)): Record<string, unknown> {
  return { at: { atMs }, text };
}

/** The merging cell on its step's LINECASE line. */
function mergingCell(lineCase: string, value: Record<string, unknown>): HTMLElement {
  return drawCell("merging", {
    line: { case: "step", value: { at: { atMs: BigInt(NOW) }, line: { case: lineCase, value } } },
  });
}

/** The vendor fault's cell on the retry in progress. */
function retryingCell(retrying: Record<string, unknown>): HTMLElement {
  return drawCell("vendorFault", { line: { case: "retrying", value: retrying } });
}

/** The vendor fault's cell on its cause, with the wait it stated, if any. */
function vendorCauseCell(text: string, retryAtMs?: number): HTMLElement {
  return drawCell("vendorFault", {
    line: {
      case: "cause",
      value: {
        cause: causeOf(text),
        ...(retryAtMs === undefined ? {} : { retryAt: { atMs: BigInt(retryAtMs) } }),
      },
    },
  });
}

/** The waiting cell on its wakeup. */
function wakeupCell(wakeup: Record<string, unknown>): HTMLElement {
  return drawCell("waiting", { line: { case: "wakeup", value: wakeup } });
}

/** An allowance resetting RESETINMS from NOW. */
function allowance(
  utilization: number,
  newsworthy: boolean,
  resetInMs: number,
  arm?: string,
): Record<string, unknown> {
  return {
    newsworthy,
    utilization,
    resetsAtS: BigInt((NOW + resetInMs) / 1000),
    ...(arm === undefined ? {} : { status: { case: arm, value: {} } }),
  };
}

/** USD cents. */
function usd(cents: bigint): Record<string, unknown> {
  return { amountMinor: cents, currency: "USD" };
}

/** A monthly spend of SPENT cents against LIMIT cents at UTILIZATION. */
function cappedSpend(spent: bigint, limit: bigint, utilization: number): Record<string, unknown> {
  return { spent: usd(spent), limit: { case: "capped", value: { limit: usd(limit), utilization } } };
}

// ---- each status's one source ----------------------------------------------------

describe("the workspace's activity sentence", () => {
  it.each(SETTLED_ARMS)("draws the sentence verbatim under %s", (arm) => {
    const cell = drawCell(arm, { source: { case: "sentence", value: { text: "Moved the footer's stall detail." } } });
    expect([cell.getAttribute("data-arm"), cell.textContent]).toEqual(["sentence", "Moved the footer's stall detail."]);
  });

  it.each(SETTLED_ARMS)("draws the usage under %s when no sentence is set", (arm) => {
    const cell = drawCell(arm, usageActivity(arm));
    expect([cell.getAttribute("data-arm"), cell.textContent]).toEqual(["usage", USAGE_UNOBSERVED_TEXT]);
  });

  it("draws a long sentence whole, leaving the cut to the stylesheet", () => {
    const text = "x".repeat(500);
    expect(drawCell("idle", { source: { case: "sentence", value: { text } } }).textContent).toBe(text);
  });

  it("titles the cell with the whole sentence", () => {
    const text = "a long sentence the cell may cut";
    expect(drawCell("idle", { source: { case: "sentence", value: { text } } }).title).toBe(text);
  });

  it("refuses a settled activity with no source", () => {
    expect(() => drawCell("idle", {})).toThrow(MalformedView);
  });

  it("refuses a source the bundle cannot name", () => {
    // Arrange: a legal cell, then the arm a NEWER daemon set, poked in: the
    // generated `create` drops a case its descriptors do not know.
    const activity = activityOf("idle", usageActivity("idle"));
    (activity as unknown as { source: unknown }).source = { case: "teleporting", value: {} };
    // Act / Assert
    expect(() => draw(activity)).toThrow(MalformedView);
  });
});

describe("the usage under a running or gated turn", () => {
  it.each(USAGE_BEARING_ARMS)("draws the usage under %s", (arm) => {
    expect(drawCell(arm, usageActivity(arm)).getAttribute("data-arm")).toBe("usage");
  });

  it("refuses a usage-only status whose usage is unset", () => {
    expect(() => drawCell("permission", {})).toThrow(MalformedView);
  });

  it.each(["working", "waiting", "merging", "vendorFault"])("refuses a %s activity with no line", (arm) => {
    expect(() => drawCell(arm, {})).toThrow(MalformedView);
  });

  it.each(["working", "waiting", "merging"])("refuses a %s line the bundle cannot name", (arm) => {
    // Arrange
    const activity = activityOf(arm, usageActivity(arm));
    (activity as unknown as { line: unknown }).line = { case: "teleporting", value: {} };
    // Act / Assert
    expect(() => draw(activity)).toThrow(MalformedView);
  });

  it("refuses an activity message the bundle cannot name", () => {
    const activity = { $typeName: "frontend.v1.FooterTeleportingActivity" } as unknown as FooterActivity;
    expect(() => draw(activity)).toThrow(MalformedView);
  });
});

describe("a fault's cause", () => {
  it.each(["agentReplFault", "degraded", "mergeFailed"])("draws the %s cause verbatim", (arm) => {
    const cell = drawCell(arm, causeOf("the session could not be resumed"));
    expect([cell.getAttribute("data-arm"), cell.querySelector(".footer-activity-cause")?.textContent]).toEqual([
      "cause",
      "the session could not be resumed",
    ]);
  });

  it("draws the vendor fault's cause verbatim", () => {
    const cell = vendorCauseCell("the vendor API is overloaded");
    expect(cell.querySelector(".footer-activity-cause")?.textContent).toBe("the vendor API is overloaded");
  });

  it("draws the network fault's cause alone while no retry waits for the network", () => {
    const cell = drawCell("networkFault", { cause: causeOf("the network is unreachable") });
    expect(cell.querySelector(".footer-activity-cause")?.textContent).toBe("the network is unreachable");
  });

  it("says the failed turn is retried when the network returns", () => {
    const cell = drawCell("networkFault", { cause: causeOf("the network is unreachable"), retry: { attempt: 1 } });
    expect(cell.querySelector(".footer-activity-cause")?.textContent).toBe(
      "the network is unreachable · retrying when the network returns",
    );
  });

  it("counts a stated wait down beside the cause", () => {
    const cell = vendorCauseCell("rate limited by the vendor", NOW + 42_000);
    expect(cell.querySelector(".footer-activity-cause")?.textContent).toBe("rate limited by the vendor · retry in 42s");
  });

  it("says the wait is over once it has passed", () => {
    const cell = vendorCauseCell("rate limited by the vendor", NOW - 1_000);
    expect(cell.querySelector(".footer-turn-retry")?.textContent).toBe("ready to retry");
  });

  it("draws no countdown for a cause that stated no wait", () => {
    expect(vendorCauseCell("stopped at the turn limit").querySelector(".footer-turn-retry")).toBeNull();
  });

  it("keeps the cell's title on the ticking countdown", () => {
    const cell = vendorCauseCell("rate limited", NOW + 42_000);
    vi.advanceTimersByTime(1000);
    expect(cell.title).toBe("rate limited · retry in 41s");
  });

  it("ticks the cause's age", () => {
    const cell = drawCell("agentReplFault", causeOf("x", BigInt(NOW - 120_000)));
    expect(cell.querySelector("[data-age]")?.textContent).toBe(" · 2m ago");
  });

  it("reads the nearest second when a tick samples just short of one", () => {
    const cell = drawCell("agentReplFault", causeOf("x", BigInt(NOW - 4920)));
    expect(cell.querySelector("[data-age]")?.textContent).toBe(" · 5s ago");
  });

  it("re-reads the age on the shared tick", () => {
    const cell = drawCell("agentReplFault", causeOf("x", BigInt(NOW - 120_000)));
    vi.advanceTimersByTime(60_000);
    expect(cell.querySelector("[data-age]")?.textContent).toBe(" · 3m ago");
  });

  it("refuses a cause with no standing instant", () => {
    expect(() => drawCell("agentReplFault", { text: "x" })).toThrow(MalformedView);
  });

  it("refuses a vendor cause that carries none", () => {
    expect(() => drawCell("vendorFault", { line: { case: "cause", value: {} } })).toThrow(MalformedView);
  });

  it("refuses a network fault with no cause", () => {
    expect(() => drawCell("networkFault", {})).toThrow(MalformedView);
  });

  it("refuses a vendor fault line the bundle cannot name", () => {
    // Arrange
    const activity = activityOf("vendorFault", { line: { case: "retrying", value: { attempt: 1 } } });
    (activity as unknown as { line: unknown }).line = { case: "teleporting", value: {} };
    // Act / Assert
    expect(() => draw(activity)).toThrow(MalformedView);
  });
});

describe("the vendor call being retried", () => {
  it("colours the attempt as its own datum", () => {
    const attempt = retryingCell({ attempt: 2 }).querySelector('[data-datum="attempt"]');
    expect([attempt?.textContent, attempt?.className]).toEqual(["2", activityDatumClass("attempt")]);
  });

  it.each([
    ["the attempt alone", { attempt: 2 }, "attempt 2"],
    ["the vendor's attempt limit", { attempt: 9, maxAttempt: 11 }, "attempt 9 of 11"],
    [
      "a countdown to the next attempt",
      { attempt: 9, next: { case: "nextAttempt", value: { atMs: BigInt(NOW + 12_000) } } },
      "attempt 9 · next try in 12s",
    ],
    ["agent-repl's retry being made", { attempt: 2, next: { case: "retryingNow", value: {} } }, "attempt 2 · retrying now"],
    [
      "a retry waiting for the network",
      { attempt: 3, next: { case: "awaitingNetwork", value: {} } },
      "attempt 3 · waits for the network",
    ],
  ])("draws %s", (_name, retrying, expected) => {
    expect(retryingCell(retrying).querySelector(".footer-activity-retrying")?.textContent).toBe(expected);
  });

  it.each([
    ["re-reads the countdown on the shared tick", 12_000, 1000, "next try in 11s"],
    ["holds a next attempt already past at zero", -120_000, 0, "next try in 0s"],
    ["never counts up once the promised instant passes", 1000, 3000, "next try in 0s"],
  ])("%s", (_name, inMs, advanceMs, expected) => {
    // Arrange
    const cell = retryingCell({ attempt: 9, next: { case: "nextAttempt", value: { atMs: BigInt(NOW + inMs) } } });
    // Act
    vi.advanceTimersByTime(advanceMs);
    // Assert
    expect(cell.querySelector("[data-countdown]")?.textContent).toBe(expected);
  });
});

describe("the merge's line", () => {
  it.each([
    [
      "mergeStep",
      { step: { case: "committing", value: { subject: "Merge branch 'fix-reconnect'" } } },
      ".footer-activity-merge-step",
      "Merge branch 'fix-reconnect'",
    ],
    ["gatedCall", { text: "Bash: git push" }, ".footer-activity-gated-call", "Bash: git push"],
    ["questionLead", { text: "2 questions · which?" }, ".footer-activity-question-lead", "2 questions · which?"],
  ])("draws the %s line and names it on the cell", (lineCase, value, selector, expected) => {
    const cell = mergingCell(lineCase, value);
    expect([cell.getAttribute("data-arm"), cell.querySelector(selector)?.textContent]).toEqual([lineCase, expected]);
  });

  it("draws the step's age", () => {
    const cell = mergingCell("gatedCall", { text: "x" });
    vi.advanceTimersByTime(3000);
    expect(cell.querySelector("[data-age]")?.textContent).toBe(" · 3s ago");
  });

  it("refuses a step with no standing instant", () => {
    const step = { line: { case: "gatedCall", value: { text: "x" } } };
    expect(() => drawCell("merging", { line: { case: "step", value: step } })).toThrow(MalformedView);
  });

  it("refuses a step that names no line", () => {
    const step = { at: { atMs: BigInt(NOW) } };
    expect(() => drawCell("merging", { line: { case: "step", value: step } })).toThrow(MalformedView);
  });
});

describe("the finish's blockers", () => {
  it("draws what blocks the finish verbatim", () => {
    const cell = drawCell("finishing", { at: { atMs: BigInt(NOW) }, blockers: { text: "a turn is in flight" } });
    expect([cell.getAttribute("data-arm"), cell.querySelector(".footer-activity-blockers")?.textContent]).toEqual([
      "blockers",
      "a turn is in flight",
    ]);
  });

  it("refuses a finish that names no blockers", () => {
    expect(() => drawCell("finishing", { at: { atMs: BigInt(NOW) } })).toThrow(MalformedView);
  });

  it("refuses a finish with no standing instant", () => {
    expect(() => drawCell("finishing", { blockers: { text: "x" } })).toThrow(MalformedView);
  });
});

describe("the waiting line", () => {
  it("says an interrupt is landing", () => {
    const cell = drawCell("waiting", { line: { case: "interrupting", value: {} } });
    expect([cell.getAttribute("data-arm"), cell.textContent]).toEqual(["interrupting", INTERRUPTING_TEXT]);
  });

  it("counts a wakeup down at second resolution", () => {
    const cell = wakeupCell({ wakeAtMs: BigInt(NOW + 252_000) });
    expect(cell.querySelector("[data-countdown]")?.textContent).toBe("wakes in 4m 12s");
  });

  it("re-reads the wakeup countdown on the shared tick", () => {
    const cell = wakeupCell({ wakeAtMs: BigInt(NOW + 252_000) });
    vi.advanceTimersByTime(1000);
    expect(cell.querySelector("[data-countdown]")?.textContent).toBe("wakes in 4m 11s");
  });

  it("draws the wakeup's reason when the agent gave one", () => {
    const cell = wakeupCell({ wakeAtMs: BigInt(NOW + 60_000), reason: { text: "check the deploy" } });
    expect(cell.querySelector(".footer-activity-wakeup")?.textContent).toBe("wakes in 1m · check the deploy");
  });

  it("floors a wakeup whose deadline has passed rather than counting backwards", () => {
    const cell = wakeupCell({ wakeAtMs: BigInt(NOW - 5000) });
    expect(cell.querySelector("[data-countdown]")?.textContent).toBe("wakes in 0s");
  });
});

describe("the deploy line: a deploy's progress", () => {
  const deployCell = (update: Record<string, unknown>): HTMLElement =>
    drawFooterDeployActivity(
      create(FooterStatusActivityUpdateSchema, update as never),
      { ctx: harness().ctx },
      "FooterStrip.deploy",
    );
  const updateText = (
    update: Record<string, unknown>,
  ): string | null | undefined =>
    deployCell(update).querySelector(".footer-activity-update")
      ?.textContent;

  it("draws the building phase with the components it builds", () => {
    expect(
      updateText({
        phase: {
          case: "building",
          value: {
            components: [
              { component: { case: "shim", value: {} } },
              { component: { case: "webapp", value: {} } },
            ],
          },
        },
      }),
    ).toBe("building · shim, webapp");
  });

  it("draws a phase with no payload as its arm name alone", () => {
    expect(updateText({ phase: { case: "handingOver", value: {} } })).toBe(
      "handing over",
    );
  });

  it("draws the services being restarted", () => {
    expect(
      updateText({
        phase: {
          case: "restartingServices",
          value: {
            services: [
              { component: { case: "store", value: {} } },
              { component: { case: "sidecar", value: {} } },
            ],
          },
        },
      }),
    ).toBe("restarting services · store, sidecar");
  });

  it("draws what a waiting workspace's move waits on", () => {
    expect(
      updateText({
        phase: { case: "waiting", value: { turns: 1, background: 2 } },
      }),
    ).toBe("waiting · 1 turn, 2 background");
  });

  it("colours the waiting counts as figures", () => {
    const cell = deployCell({
      phase: { case: "waiting", value: { turns: 0, background: 3 } },
    });
    const figures = cell.querySelectorAll(
      ".footer-activity-update [data-datum='count']",
    );
    expect([...figures].map((f) => f.textContent)).toEqual(["3"]);
  });

  it("draws the notes after the phase", () => {
    expect(
      updateText({
        phase: { case: "installing", value: {} },
        notes: [{ note: { case: "shimWhenIdle", value: {} } }],
      }),
    ).toBe("installing · shim when idle");
  });

  it("stamps the phase arm on the line", () => {
    const cell = deployCell({
      phase: { case: "installing", value: {} },
    });
    expect(
      cell.querySelector(".footer-activity-update")?.getAttribute("data-phase"),
    ).toBe("installing");
  });

  it("refuses an update line whose phase is unset", () => {
    expect(() => deployCell({})).toThrow(MalformedView);
  });

  it("refuses a component whose arm is unset", () => {
    expect(() =>
      deployCell({
        phase: { case: "building", value: { components: [{}] } },
      }),
    ).toThrow(MalformedView);
  });

  it("refuses a note whose arm is unset", () => {
    expect(() =>
      deployCell({
        phase: { case: "installing", value: {} },
        notes: [{}],
      }),
    ).toThrow(MalformedView);
  });

  it("names the deploy on the cell", () => {
    expect(deployCell({ phase: { case: "installing", value: {} } }).getAttribute("data-arm")).toBe("deploy");
  });
});

// ---- the account's usage ---------------------------------------------------------

describe("the usage line", () => {
  // THE CELL IS NEVER EMPTY (owner ruling, 2026-10-06): the unobserved arm
  // once drew an empty line, and the ruling replaced that with words.
  it("draws words when nothing is known of the account's usage", () => {
    expect(
      usageCell({}).querySelector(".footer-activity-usage")?.textContent,
    ).toBe(USAGE_UNOBSERVED_TEXT);
  });

  it.each(USAGE_BEARING_ARMS)(
    "never draws an empty %s cell on an account never observed",
    (arm) => {
      expect(drawCell(arm, usageActivity(arm)).textContent).not.toBe("");
    },
  );

  it("draws an allowance whose reset has passed as reset since last seen", () => {
    const cell = usageCell({
      usage: { overage: allowance(0.97, true, -60_000, "rejected") },
    });
    expect(cell.querySelector('[data-allowance="overage"]')?.textContent).toBe(
      "overage reset since last seen",
    );
  });

  it("draws no percentage for an allowance whose reset has passed", () => {
    const cell = usageCell({
      usage: { overage: allowance(0.97, true, -60_000) },
    });
    expect(
      cell.querySelector('[data-allowance="overage"] [data-datum="percent"]'),
    ).toBeNull();
  });

  it("drops the verdict of an allowance whose reset has passed", () => {
    const cell = usageCell({
      usage: { overage: allowance(0.97, true, -60_000, "rejected") },
    });
    const overage = cell.querySelector<HTMLElement>('[data-allowance="overage"]');
    expect([overage?.className, overage?.hasAttribute("data-arm"), overage?.title]).toEqual([
      "footer-allowance",
      false,
      "",
    ]);
  });

  it("lapses an allowance when the clock passes its reset", () => {
    const cell = usageCell({
      usage: { overage: allowance(0.4, false, 60_000) },
    });
    vi.advanceTimersByTime(60_000);
    const overage = cell.querySelector('[data-allowance="overage"]');
    expect([overage?.getAttribute("data-lapsed"), overage?.textContent]).toEqual([
      "true",
      "overage reset since last seen",
    ]);
  });

  it("draws the weekly and overage allowances as percentages", () => {
    const cell = usageCell({
      usage: {
        weekly: { overall: allowance(0.31, false, 259_200_000, "allowed") },
        overage: allowance(0.72, true, 3_900_000, "allowedWarning"),
      },
    });
    expect(cell.querySelector(".footer-activity-usage")?.textContent).toBe(
      `weekly 31% · pace 0.54x · resets in 3d${FOOTER_RATE_SEPARATOR_GAP}|${FOOTER_RATE_SEPARATOR_GAP}overage 72% · resets in 1h 5m`,
    );
  });

  it("draws the overage window beside the weekly one when the vendor reported one", () => {
    const cell = usageCell({
      usage: {
        weekly: { overall: allowance(0.3, false, 259_200_000) },
        overage: allowance(0.1, false, 7_200_000),
      },
    });
    expect(cell.querySelector('[data-allowance="overage"]')?.textContent).toBe(
      "overage 10% · resets in 2h",
    );
  });

  it("refuses a usage message that sets no line", () => {
    expect(() => drawCell("idle", { source: { case: "usage", value: {} } })).toThrow(MalformedView);
  });

  it("colours an allowance's percent by how full it is", () => {
    const cell = usageCell({
      usage: { overage: allowance(0.85, true, 60_000) },
    });
    const percent = cell.querySelector<HTMLElement>(
      '[data-allowance="overage"] [data-datum="percent"]',
    );
    expect(percent?.textContent).toBe("85%");
    expect(percent?.style.color).toBe(paintedAs(85));
  });

  it("emphasizes the newsworthy allowance", () => {
    const cell = usageCell({
      usage: { overage: allowance(0.85, true, 60_000) },
    });
    expect(
      cell
        .querySelector('[data-allowance="overage"]')
        ?.getAttribute("data-newsworthy"),
    ).toBe("true");
  });

  it("leaves an allowance that is not newsworthy unemphasized", () => {
    const cell = usageCell({
      usage: { overage: allowance(0.2, false, 60_000) },
    });
    expect(
      cell
        .querySelector('[data-allowance="overage"]')
        ?.hasAttribute("data-newsworthy"),
    ).toBe(false);
  });

  it("keeps weekly left of the separator and overage right of it when only overage is newsworthy", () => {
    // Arrange
    const cell = usageCell({
      usage: {
        weekly: { overall: allowance(0.31, false, 60_000) },
        overage: allowance(0.91, true, 60_000),
      },
    });

    // Act
    const figures = cell.querySelector(".footer-rate-figures");
    const drawn = [...(figures?.children ?? [])].map(
      (el) => el.getAttribute("data-allowance") ?? el.textContent,
    );

    // Assert
    expect(drawn).toEqual(["weekly", "|", "overage"]);
  });

  it("draws one blue-classed separator between two allowances", () => {
    const cell = usageCell({
      usage: {
        weekly: { overall: allowance(0.2, false, 60_000) },
        overage: allowance(0.31, false, 60_000),
      },
    });
    const separators = [
      ...cell.querySelectorAll(".footer-rate-figures .footer-rate-separator"),
    ];
    expect(separators.map((s) => s.textContent)).toEqual(["|"]);
  });

  it("draws no separator beside a single allowance", () => {
    const cell = usageCell({
      usage: { overage: allowance(0.31, false, 60_000) },
    });
    expect(cell.querySelector(".footer-rate-separator")).toBeNull();
  });

  it("keeps the gaps around the separator in the line's own color", () => {
    const cell = usageCell({
      usage: {
        weekly: { overall: allowance(0.2, false, 60_000) },
        overage: allowance(0.31, false, 60_000),
      },
    });
    const separator = cell.querySelector(".footer-rate-separator");
    expect([
      separator?.previousSibling?.nodeType,
      separator?.nextSibling?.nodeType,
    ]).toEqual([Node.TEXT_NODE, Node.TEXT_NODE]);
  });

  it("spaces the separator with exactly three spaces on each side", () => {
    const cell = usageCell({
      usage: {
        weekly: { overall: allowance(0.2, false, 60_000) },
        overage: allowance(0.31, false, 60_000),
      },
    });
    const separator = cell.querySelector(".footer-rate-separator");
    expect([
      separator?.previousSibling?.textContent,
      separator?.nextSibling?.textContent,
    ]).toEqual(["\u00a0\u00a0\u00a0", "\u00a0\u00a0\u00a0"]);
  });

  it("spaces the separator with no-break spaces, which whitespace collapsing never folds", () => {
    expect([...FOOTER_RATE_SEPARATOR_GAP]).toEqual([
      "\u00a0",
      "\u00a0",
      "\u00a0",
    ]);
  });

  it("composes the divider as gap, bar, gap", () => {
    const [before, bar, after] = drawFooterRateDivider();
    expect([before, bar.className, bar.textContent, after]).toEqual([
      FOOTER_RATE_SEPARATOR_GAP,
      "footer-rate-separator",
      "|",
      FOOTER_RATE_SEPARATOR_GAP,
    ]);
  });

  it("sets the separator bold in the stylesheet", () => {
    // Arrange
    const teardown = installStylesheet();
    const cell = usageCell({
      usage: {
        weekly: { overall: allowance(0.2, false, 60_000) },
        overage: allowance(0.31, false, 60_000),
      },
    });
    document.body.replaceChildren(cell);
    // Act
    const weight = cascadedValue(
      cell.querySelector(".footer-rate-separator") as Element,
      "font-weight",
    );
    teardown();
    // Assert
    expect(weight).toBe("700");
  });

  it("ticks an allowance's reset countdown on the shared clock", () => {
    const cell = usageCell({
      usage: { overage: allowance(0.2, false, 3_600_000) },
    });
    vi.advanceTimersByTime(60_000);
    expect(
      cell.querySelector('[data-allowance="overage"] [data-countdown]')
        ?.textContent,
    ).toBe(" · resets in 59m");
  });

  it.each([
    ["figures", { usage: { overage: allowance(0.2, false, 60_000) } }],
    ["unobserved", {}],
  ] as const)("stamps the %s line on the usage line", (line, figures) => {
    expect(
      usageCell(figures)
        .querySelector(".footer-activity-usage")
        ?.getAttribute("data-line"),
    ).toBe(line);
  });

  it("draws no reading age beside the usage figures", () => {
    const cell = usageCell({
      usage: { overage: allowance(0.41, false, 60_000) },
    });
    expect(cell.querySelector("[data-age]")).toBeNull();
  });

  it.each(FOOTER_ALLOWANCE_STATUS_CASES)(
    "colours nothing of a %s allowance but its percentage",
    (arm) => {
      const cell = armCell(arm) as HTMLElement | null;
      expect([
        cell?.className,
        cell?.style.color,
        cell?.querySelector<HTMLElement>("[data-countdown]")?.style.color,
      ]).toEqual([
        `footer-allowance arm-${arm} footer-allowance-newsworthy`,
        "",
        "",
      ]);
    },
  );

  it("draws no age for the usage line itself", () => {
    expect(usageCell({}).querySelector(".footer-activity-age")).toBeNull();
  });

  /** A usage line whose OVERAGE allowance stands at ARM. */
  const armCell = (arm: string): Element | null =>
    usageCell({
      usage: { overage: allowance(0.5, true, 60_000, arm) },
    }).querySelector('[data-allowance="overage"]');

  it.each(FOOTER_ALLOWANCE_STATUS_CASES)(
    "carries the %s arm on the allowance",
    (arm) => {
      expect(armCell(arm)?.getAttribute("data-arm")).toBe(arm);
    },
  );

  it.each(FOOTER_ALLOWANCE_STATUS_CASES)(
    "titles the %s arm with its own sentence",
    (arm) => {
      expect((armCell(arm) as HTMLElement | null)?.title).not.toBe("");
    },
  );

  it("paints no verdict colour before the vendor has given one", () => {
    const cell = usageCell({
      usage: { overage: allowance(0.5, true, 60_000) },
    });
    expect(cell.querySelector('[data-allowance="overage"]')?.className).toBe(
      "footer-allowance footer-allowance-newsworthy",
    );
  });

  it("marks no arm on an allowance with no vendor verdict yet", () => {
    const cell = usageCell({
      usage: { overage: allowance(0.5, true, 60_000) },
    });
    expect(
      cell
        .querySelector('[data-allowance="overage"]')
        ?.hasAttribute("data-arm"),
    ).toBe(false);
  });
});

describe("drawFooterWeeklyAllowance", () => {
  const WEEK = 259_200_000;

  it("labels the overall figure and draws the per-model ones in parentheses", () => {
    // Arrange + Act
    const cell = usageCell({
      usage: {
        weekly: {
          overall: allowance(0.4, false, WEEK),
          models: { opus: allowance(0.12, false, WEEK), sonnet: allowance(0.3, false, WEEK) },
        },
      },
    });

    // Assert
    expect(cell.querySelector('[data-allowance="weekly"]')?.textContent).toBe(
      "weekly 40% (overall) (12% opus 30% sonnet) · pace 0.70x · resets in 3d",
    );
  });

  it("draws no (overall) label when no per-model window stands", () => {
    // Arrange + Act
    const cell = usageCell({ usage: { weekly: { overall: allowance(0.4, false, WEEK) } } });

    // Assert
    expect(cell.querySelector('[data-allowance="weekly"]')?.textContent).toBe(
      "weekly 40% · pace 0.70x · resets in 3d",
    );
  });

  it("draws only the model windows the vendor reported", () => {
    // Arrange + Act
    const cell = usageCell({
      usage: { weekly: { overall: allowance(0.4, false, WEEK), models: { opus: allowance(0.12, false, WEEK) } } },
    });

    // Assert
    expect(cell.querySelector('[data-allowance="weekly"]')?.textContent).toBe(
      "weekly 40% (overall) (12% opus) · pace 0.70x · resets in 3d",
    );
  });

  it("draws the per-model windows alone, with no countdown, when no overall figure stands", () => {
    // Arrange + Act
    const cell = usageCell({
      usage: {
        weekly: { models: { opus: allowance(0.12, false, WEEK), sonnet: allowance(0.3, false, WEEK) } },
      },
    });

    // Assert
    expect(cell.querySelector('[data-allowance="weekly"]')?.textContent).toBe(
      "weekly (12% opus 30% sonnet)",
    );
  });

  it("colors each model's percentage by how full it is", () => {
    // Arrange + Act
    const cell = usageCell({
      usage: { weekly: { overall: allowance(0.4, false, WEEK), models: { opus: allowance(0.95, true, WEEK) } } },
    });
    const percent = cell.querySelector<HTMLElement>('[data-weekly-model="opus"] [data-datum="percent"]');

    // Assert
    expect([percent?.textContent, percent?.style.color]).toEqual(["95%", paintedAs(95)]);
  });

  it("wears a model window's own verdict on its figure, not on the overall one", () => {
    // Arrange + Act
    const cell = usageCell({
      usage: {
        weekly: {
          overall: allowance(0.4, false, WEEK, "allowed"),
          models: { opus: allowance(1, true, WEEK, "rejected") },
        },
      },
    });
    const weekly = cell.querySelector('[data-allowance="weekly"]');
    const opus = cell.querySelector('[data-weekly-model="opus"]');

    // Assert
    expect([weekly?.getAttribute("data-arm"), opus?.getAttribute("data-arm"), opus?.className,
      opus?.getAttribute("data-newsworthy"), opus?.getAttribute("title")]).toEqual([
      "allowed",
      "rejected",
      "footer-weekly-model arm-rejected footer-allowance-newsworthy",
      "true",
      "the allowance is spent — calls are being rejected",
    ]);
  });

  it("lapses a model window whose reset has passed on its own", () => {
    // Arrange
    const cell = usageCell({
      usage: {
        weekly: {
          overall: allowance(0.4, false, WEEK),
          models: { opus: allowance(0.12, true, 60_000, "rejected"), sonnet: allowance(0.3, false, WEEK) },
        },
      },
    });

    // Act
    vi.advanceTimersByTime(60_000);
    const opus = cell.querySelector('[data-weekly-model="opus"]');

    // Assert
    expect([opus?.getAttribute("data-lapsed"), opus?.className, opus?.hasAttribute("data-arm"),
      cell.querySelector('[data-allowance="weekly"]')?.textContent]).toEqual([
      "true",
      "footer-weekly-model",
      false,
      "weekly 40% (overall) (opus reset 30% sonnet) · pace 0.70x · resets in 2d 23h 59m",
    ]);
  });

  it("lapses the whole element, models with it, when the overall window resets", () => {
    // Arrange
    const cell = usageCell({
      usage: {
        weekly: { overall: allowance(0.4, false, 60_000), models: { opus: allowance(0.12, false, WEEK) } },
      },
    });

    // Act
    vi.advanceTimersByTime(60_000);
    const weekly = cell.querySelector('[data-allowance="weekly"]');

    // Assert
    expect([weekly?.getAttribute("data-lapsed"), weekly?.textContent]).toEqual([
      "true",
      "weekly reset since last seen",
    ]);
  });

  it("refuses a weekly element carrying neither an overall nor a model window", () => {
    // Arrange + Act + Assert
    expect(() => usageCell({ usage: { weekly: {} } })).toThrow(MalformedView);
  });

  it("refuses a models element carrying no model window", () => {
    // Arrange + Act + Assert
    expect(() =>
      usageCell({ usage: { weekly: { overall: allowance(0.4, false, WEEK), models: {} } } }),
    ).toThrow(MalformedView);
  });
});

describe("drawFooterMonthlySpend", () => {
  it("draws a capped spend against its limit", () => {
    // Act
    const cell = drawFooterMonthlySpend(create(FooterMonthlySpendSchema, cappedSpend(199_396n, 1_200_000n, 0.166)), "p");

    // Assert
    expect(cell.textContent).toBe(`$1,993.96${MONTHLY_SPEND_GAP}of $12,000 this month`);
  });

  it("draws an uncapped spend with no limit", () => {
    // Act
    const cell = drawFooterMonthlySpend(
      create(FooterMonthlySpendSchema, { spent: usd(199_396n), limit: { case: "uncapped", value: {} } }),
      "p",
    );

    // Assert
    expect(cell.textContent).toBe(`$1,993.96${MONTHLY_SPEND_GAP}this month`);
  });

  it("paints a capped spent figure by its fullness", () => {
    // Act
    const cell = drawFooterMonthlySpend(create(FooterMonthlySpendSchema, cappedSpend(199_396n, 1_200_000n, 0.17)), "p");

    // Assert
    expect(cell.querySelector<HTMLElement>('[data-datum="spent"]')?.style.color).toBe(paintedAs(17));
  });

  it("leaves an uncapped spent figure unpainted", () => {
    // Act
    const cell = drawFooterMonthlySpend(
      create(FooterMonthlySpendSchema, { spent: usd(500n), limit: { case: "uncapped", value: {} } }),
      "p",
    );

    // Assert
    expect(cell.querySelector<HTMLElement>('[data-datum="spent"]')?.style.color).toBe("");
  });

  it("names its limit arm", () => {
    // Act
    const cell = drawFooterMonthlySpend(create(FooterMonthlySpendSchema, cappedSpend(1n, 2n, 0.5)), "p");

    // Assert
    expect([cell.getAttribute("data-allowance"), cell.getAttribute("data-limit")]).toEqual(["monthly_spend", "capped"]);
  });

  it("refuses a spend with no spent amount", () => {
    // Arrange
    const spend = create(FooterMonthlySpendSchema, { limit: { case: "uncapped", value: {} } });

    // Act / Assert
    expect(() => drawFooterMonthlySpend(spend, "p")).toThrow(MalformedView);
  });

  it("refuses a spend with no limit arm", () => {
    // Arrange
    const spend = create(FooterMonthlySpendSchema, { spent: usd(500n) });

    // Act / Assert
    expect(() => drawFooterMonthlySpend(spend, "p")).toThrow(MalformedView);
  });
});

describe("formatMoney", () => {
  it.each([
    { name: "a whole amount drops its minor digits", money: { amountMinor: 1_200_000n, currency: "USD" }, want: "$12,000" },
    { name: "an amount with cents keeps them", money: { amountMinor: 22_388n, currency: "USD" }, want: "$223.88" },
    { name: "a currency with no minor unit", money: { amountMinor: 1500n, currency: "JPY" }, want: "¥1,500" },
  ])("$name", ({ money, want }) => {
    // Act / Assert
    expect(formatMoney(create(FooterMoneySchema, money), "p")).toBe(want);
  });

  it("refuses a code that is not a currency", () => {
    // Arrange
    const money = create(FooterMoneySchema, { amountMinor: 1n, currency: "dollars" });

    // Act / Assert
    expect(() => formatMoney(money, "p")).toThrow(MalformedView);
  });
});

describe("orderedAllowances", () => {
  // The order is weekly, overage, whichever windows are newsworthy (owner
  // ruling, 2026-10-08). Every row but the first is a case that once drew a
  // newsworthy window ahead of the others.
  it.each([
    { name: "nothing is newsworthy", weekly: false, overage: false },
    { name: "only weekly is newsworthy", weekly: true, overage: false },
    { name: "only overage is newsworthy", weekly: false, overage: true },
    { name: "both are newsworthy", weekly: true, overage: true },
  ])("keeps weekly, overage when $name", ({ weekly, overage }) => {
    // Arrange
    const usage = usageFigures({
      weekly: { overall: allowance(weekly ? 0.9 : 0.1, weekly, 1000) },
      overage: allowance(overage ? 0.9 : 0.1, overage, 1000),
    });

    // Act
    const labels = orderedAllowances(usage).map((a) => a.label);

    // Assert
    expect(labels).toEqual(["weekly", "overage"]);
  });

  it("draws the monthly spend last", () => {
    // Arrange
    const usage = usageFigures({
      weekly: { overall: allowance(0.1, false, 1000) },
      overage: allowance(0.1, false, 1000),
      monthlySpend: cappedSpend(1n, 2n, 0.5),
    });

    // Act
    const labels = orderedAllowances(usage).map((a) => a.label);

    // Assert
    expect(labels).toEqual(["weekly", "overage", "monthly_spend"]);
  });

  it("draws a monthly spend alone on the usage line", () => {
    // Act
    const cell = usageCell({ usage: { monthlySpend: cappedSpend(199_396n, 1_200_000n, 0.166) } });

    // Assert
    expect(cell.querySelector(".footer-rate-figures")?.textContent).toBe(
      `$1,993.96${MONTHLY_SPEND_GAP}of $12,000 this month`,
    );
  });

  // THE STRIP AND THE SHEET SHARE ONE DRAWING: every cell the strip draws is
  // drawLabelledAllowance's output for its entry, so a hand-rolled strip cell
  // that drifted from the sheet's fails here.
  it("draws every strip cell exactly as drawLabelledAllowance draws its entry", () => {
    // Arrange
    const usage = usageFigures({
      weekly: { overall: allowance(0.5, false, 1000), models: { sonnet: allowance(0.2, false, 1000) } },
      overage: allowance(0.1, false, 1000, "allowed"),
      monthlySpend: cappedSpend(199_396n, 1_200_000n, 0.166),
    });
    const cell = usageCell({ usage });

    // Act
    const strip = [...cell.querySelectorAll(".footer-rate-figures > [data-allowance]")].map((e) => e.outerHTML);
    const shared = orderedAllowances(usage).map(
      (entry) => drawLabelledAllowance(entry, { ctx: harness().ctx }, "p").outerHTML,
    );

    // Assert
    expect(strip).toEqual(shared);
  });
});

describe("footerCountdownSpan", () => {
  it.each([
    ["reads its label then the time remaining", NOW + 12_000, 0, "next try in 12s"],
    ["ticks down on the shared clock", NOW + 12_000, 1000, "next try in 11s"],
    ["holds at 0s once its instant passes", NOW + 1000, 3000, "next try in 0s"],
    ["reads 0s for an instant already past", NOW - 120_000, 0, "next try in 0s"],
  ])("%s", (_name, atMs, advanceMs, expected) => {
    // Arrange
    const span = footerCountdownSpan(createTicker(1000), undefined, "next try in ", atMs);

    // Act
    vi.advanceTimersByTime(advanceMs);

    // Assert
    expect(span.textContent).toBe(expected);
  });

  it("marks itself a countdown", () => {
    expect(footerCountdownSpan(createTicker(1000), undefined, "", NOW).hasAttribute("data-countdown")).toBe(true);
  });

  it("wears the class it is given", () => {
    expect(footerCountdownSpan(createTicker(1000), "footer-next-attempt", "", NOW).className).toBe("footer-next-attempt");
  });

  it("draws the bare remaining time under an empty label", () => {
    expect(footerCountdownSpan(createTicker(1000), undefined, "", NOW + 12_000).textContent).toBe("12s");
  });
});

describe("the vendor's silence line", () => {
  /** The working cell's vendor-silence line, last heard SILENTMS before NOW. */
  function silenceCell(response: Record<string, unknown>, silentMs = 72_000): HTMLElement {
    const heardAt = { atMs: BigInt(NOW - silentMs) };
    return drawCell("working", { line: { case: "vendorSilence", value: { heardAt, response } } });
  }

  it("draws a response that never started with what was last heard", () => {
    const cell = silenceCell({ case: "notStarted", value: { lastHeard: { text: "read finished" } } });
    expect(cell.querySelector(".footer-activity-vendor-silence")?.textContent).toBe(
      "no API response for 1m 12s · response not started · last heard: read finished",
    );
  });

  it("draws a response that started and went quiet as stalled", () => {
    const cell = silenceCell({ case: "stalled", value: { lastHeard: { text: "thinking" } } });
    expect(cell.querySelector(".footer-activity-vendor-silence")?.textContent).toBe(
      "no API response for 1m 12s · response stalled · last heard: thinking",
    );
  });

  it("counts the silence up on the shared tick", () => {
    const cell = silenceCell({ case: "stalled", value: { lastHeard: { text: "thinking" } } });
    vi.advanceTimersByTime(1000);
    expect(cell.querySelector(".footer-vendor-silence-for")?.textContent).toBe(
      "no API response for 1m 13s",
    );
  });

  it("draws no trailing age, because the line is its own age", () => {
    const cell = silenceCell({ case: "notStarted", value: { lastHeard: { text: "read finished" } } });
    expect(cell.querySelector(".footer-activity-age")).toBeNull();
  });

  it("names the silence on the cell", () => {
    const cell = silenceCell({ case: "notStarted", value: { lastHeard: { text: "read finished" } } });
    expect(cell.getAttribute("data-arm")).toBe("vendorSilence");
  });

  it("refuses a silence line that says nothing of the response", () => {
    expect(() => silenceCell({})).toThrow(MalformedView);
  });

  it("refuses a silence line with nothing last heard", () => {
    expect(() => silenceCell({ case: "stalled", value: {} })).toThrow(MalformedView);
  });

  it("refuses a silence line with no instant last heard", () => {
    const value = { response: { case: "stalled", value: { lastHeard: { text: "thinking" } } } };
    expect(() => drawCell("working", { line: { case: "vendorSilence", value } })).toThrow(MalformedView);
  });
});

describe("the weekly pace", () => {
  const DAY = 86_400_000;
  const paceOf = (utilization: number, remainingMs: number): Element | null =>
    usageCell({ usage: { weekly: { overall: allowance(utilization, false, remainingMs) } } }).querySelector(
      ".footer-weekly-pace",
    );
  const figureOf = (pace: Element | null): HTMLElement =>
    pace?.querySelector(".footer-weekly-pace-figure") as HTMLElement;

  it("reads 2 sevenths used one seventh into the week as 2.00x, in red", () => {
    // Arrange + Act
    const pace = paceOf(2 / 7, 6 * DAY);

    // Assert
    expect([pace?.textContent, figureOf(pace).textContent, figureOf(pace).style.color]).toEqual([
      " · pace 2.00x",
      "2.00x",
      "rgb(207, 23, 23)",
    ]);
  });

  it("reads an even burn as 1.00x, in green", () => {
    // Arrange + Act
    const figure = figureOf(paceOf(3 / 7, 4 * DAY));

    // Assert
    expect([figure.textContent, figure.style.color]).toEqual(["1.00x", "rgb(23, 207, 84)"]);
  });

  it("reads a burn under the week as 0.<two decimals>x, in red at 0.40x", () => {
    // Arrange + Act
    const figure = figureOf(paceOf(0.4 * (3 / 7), 4 * DAY));

    // Assert
    expect([figure.textContent, figure.style.color]).toEqual(["0.40x", "rgb(207, 23, 23)"]);
  });

  it("sits between the weekly percentage and the reset countdown", () => {
    // Arrange + Act
    const cell = usageCell({ usage: { weekly: { overall: allowance(3 / 7, false, 4 * DAY) } } });

    // Assert
    expect(cell.querySelector('[data-allowance="weekly"]')?.textContent).toBe(
      "weekly 43% · pace 1.00x · resets in 4d",
    );
  });

  it("draws no pace on the overage allowance", () => {
    // Arrange + Act
    const cell = usageCell({ usage: { overage: allowance(0.5, false, 3 * DAY) } });

    // Assert
    expect(cell.querySelector(".footer-weekly-pace")).toBeNull();
  });

  it.each([
    ["the window has not begun", 0.5, 7 * DAY],
    ["the window has ended", 0.5, 0],
  ])("computes no ratio when %s", (_name, utilization, remainingMs) => {
    // Act + Assert
    expect(weeklyPace(utilization, remainingMs)).toBeNull();
  });
});
