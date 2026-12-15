// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { createTicker } from "../../src/clock.js";
import { create } from "@bufbuild/protobuf";
import {
  FooterAllowanceSchema,
  FooterMoneySchema,
  FooterMonthlySpendSchema,
  FooterStatusSchema,
} from "../../../proto/gen/ts/frontend/v1/footer_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import {
  ENDURING_UNOBSERVED_TEXT,
  FOOTER_RATE_SEPARATOR_GAP,
  MONTHLY_SPEND_GAP,
  drawFooterMonthlySpend,
  drawFooterRateDivider,
  drawFooterStatusActivity,
  drawLabelledAllowance,
  enduringUsage,
  footerCountdownSpan,
  formatMoney,
  orderedAllowances,
  salientKind,
  weeklyPace,
  type FooterActivity,
} from "../../src/footer/activity.js";
import { TRANSIENT_WINDOW_MS, type EditorNotice } from "../../src/footer/editor-notice.js";
import { footerStatusActivity } from "../../src/footer/strip.js";
import { cascadedValue, installStylesheet } from "../stylesheet.js";
import { FOOTER_STATUS_CASES, activityDatumClass } from "../../src/footer/tones.js";
import { coldGatePercentColor, pressurePercentColor } from "../../src/pressure-color.js";

/**
 * Every `FooterAllowance.status` arm, read off the generated schema.
 *
 * Read directly here rather than through `src/footer/tones.ts`: the colour
 * chain that once lived there (`ALLOWANCE_ARM_CLASS`) was removed as dead
 * code once the salient rate-limit line stopped painting an allowance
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
import { enduringLine } from "./enduring-line.js";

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
 * The status arms whose cell has NO unpinned branch: a session parked on the
 * user always stands on a salient line.
 */
const SALIENT_ONLY_ARMS: readonly string[] = ["waiting", "permission", "question"];

/** Every status arm whose cell has an unpinned branch. */
const UNPINNED_ARMS: readonly string[] = FOOTER_STATUS_CASES.filter(
  (arm) => !SALIENT_ONLY_ARMS.includes(arm),
);

/**
 * The activity cell of STATUSCASE carrying INIT, built through the status arm
 * so the per-arm container is the generated one. The one cast: the arm is
 * named at run time, so there is no static type to build it under.
 */
function activityOf(
  statusCase: string,
  init: Record<string, unknown>,
): FooterActivity {
  const status = create(FooterStatusSchema, {
    status: { case: statusCase, value: { activity: init } },
  } as never);
  return footerStatusActivity(status);
}

/** A salient line of KINDCASE, in the shape STATUSCASE's cell holds it. */
function salientInit(
  statusCase: string,
  kindCase: string,
  value: Record<string, unknown>,
  atMs: bigint = BigInt(NOW),
): Record<string, unknown> {
  const salient = { at: { atMs }, kind: { case: kindCase, value } };
  return SALIENT_ONLY_ARMS.includes(statusCase)
    ? { salient }
    : { tier: { case: "salient", value: salient } };
}

/** What a test varies about a transient. */
interface TransientInit {
  atMs?: bigint;
  expiresAtMs?: bigint;
  agent?: string;
}

/** One transient of KINDCASE, live for ten seconds from NOW unless told otherwise. */
function transientInit(
  kindCase: string,
  value: Record<string, unknown>,
  init: TransientInit = {},
): Record<string, unknown> {
  return {
    at: { atMs: init.atMs ?? BigInt(NOW) },
    expiry: { expiresAtMs: init.expiresAtMs ?? BigInt(NOW + 10_000) },
    ...(init.agent === undefined ? {} : { agent: { label: init.agent } }),
    kind: { case: kindCase, value },
  };
}

/** An unpinned cell: TRANSIENT (if any) over ENDURING (empty unless given). */
function unpinnedInit(
  transient?: Record<string, unknown>,
  enduring: Record<string, unknown> = {},
): Record<string, unknown> {
  return {
    tier: {
      case: "unpinned",
      value: {
        ...(transient === undefined ? {} : { transient }),
        enduring: enduringLine(enduring),
      },
    },
  };
}

interface Drawn {
  cell: HTMLElement;
  /** Every instant the cell asked the mount to re-render at. */
  scheduled: number[];
}

/** Draw ACTIVITY's cell, recording the expiry re-renders it asks for. */
function draw(activity: FooterActivity, editorNotice: EditorNotice | null = null): Drawn {
  const scheduled: number[] = [];
  const h = harness();
  const cell = drawFooterStatusActivity(
    activity,
    { ctx: h.ctx, expiry: { schedule: (atMs) => scheduled.push(atMs) }, editorNotice },
    "FooterStatus.activity",
  );
  return { cell, scheduled };
}

/** Draw STATUSCASE's cell carrying INIT. */
function drawCell(
  statusCase: string,
  init: Record<string, unknown>,
  editorNotice: EditorNotice | null = null,
): Drawn {
  return draw(activityOf(statusCase, init), editorNotice);
}

/** The idle cell's salient line of KINDCASE. */
function salientCell(
  kindCase: string,
  value: Record<string, unknown>,
  statusCase = "idle",
): HTMLElement {
  return drawCell(statusCase, salientInit(statusCase, kindCase, value)).cell;
}

/** The idle cell drawing a live transient of KINDCASE. */
function transientCell(
  kindCase: string,
  value: Record<string, unknown>,
  init: TransientInit = {},
): HTMLElement {
  return drawCell("idle", unpinnedInit(transientInit(kindCase, value, init)))
    .cell;
}

/** The idle cell drawing the enduring line ENDURING. */
function enduringCell(enduring: Record<string, unknown>): HTMLElement {
  return drawCell("idle", unpinnedInit(undefined, enduring)).cell;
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

// ---- the tier walk ------------------------------------------------------------

describe("drawFooterStatusActivity: the tier the daemon resolved", () => {
  it("draws a salient line as the salient tier", () => {
    const cell = salientCell("queryDied", {
      text: "the next prompt restarts it",
    });
    expect(cell.getAttribute("data-tier")).toBe("salient");
  });

  it("names the salient kind on the cell", () => {
    const cell = salientCell("queryDied", { text: "x" });
    expect(cell.getAttribute("data-arm")).toBe("queryDied");
  });

  it.each([
    ["waiting", "interrupting", { text: "stopping the turn…" }],
    ["permission", "gatedCall", { text: "Bash: rm -rf …" }],
    ["question", "questionLead", { text: "2 questions · which?" }],
  ])("reads the %s cell, which has no tier oneof, as salient", (statusCase, kind, value) => {
    const cell = salientCell(kind, value, statusCase);
    expect(cell.getAttribute("data-tier")).toBe("salient");
  });

  it("draws a live transient as the transient tier", () => {
    const cell = transientCell("hook", { name: "done." });
    expect(cell.getAttribute("data-tier")).toBe("transient");
  });

  it("names the transient kind on the cell", () => {
    const cell = transientCell("hook", { name: "done." });
    expect(cell.getAttribute("data-arm")).toBe("hook");
  });

  it("draws the enduring line when no transient was raised", () => {
    const cell = enduringCell({});
    expect(cell.getAttribute("data-tier")).toBe("enduring");
  });

  it("names the enduring line on the cell", () => {
    expect(enduringCell({}).getAttribute("data-arm")).toBe("enduring");
  });

  it("refuses a cell whose tier oneof sets no arm", () => {
    expect(() => drawCell("idle", {})).toThrow(MalformedView);
  });

  it("refuses a waiting cell with no salient line", () => {
    expect(() => drawCell("waiting", {})).toThrow(MalformedView);
  });

  it("refuses a salient line whose kind sets no arm", () => {
    expect(() =>
      drawCell("idle", {
        tier: { case: "salient", value: { at: { atMs: BigInt(NOW) } } },
      }),
    ).toThrow(MalformedView);
  });

  it("refuses a salient line with no standing instant", () => {
    expect(() =>
      drawCell("idle", {
        tier: {
          case: "salient",
          value: { kind: { case: "queryDied", value: { text: "x" } } },
        },
      }),
    ).toThrow(MalformedView);
  });

  it("refuses an unpinned pair with no enduring line", () => {
    expect(() =>
      drawCell("idle", { tier: { case: "unpinned", value: {} } }),
    ).toThrow(MalformedView);
  });

  it("refuses a salient KIND the bundle cannot name", () => {
    // ARRANGE — a legal cell, then the arm a NEWER daemon set, poked in: the
    // generated `create` drops a case its descriptors do not know.
    const activity = activityOf(
      "idle",
      salientInit("idle", "queryDied", { text: "x" }),
    );
    const tier = (activity as unknown as { tier: { value: { kind: unknown } } })
      .tier;
    tier.value.kind = { case: "teleporting", value: {} };
    // ACT / ASSERT
    expect(() => draw(activity)).toThrow(MalformedView);
  });

  it("refuses a TIER the bundle cannot name", () => {
    const activity = activityOf("idle", unpinnedInit());
    (activity as unknown as { tier: unknown }).tier = {
      case: "pinned",
      value: {},
    };
    expect(() => draw(activity)).toThrow(MalformedView);
  });

  it("titles the cell with the whole drawn line", () => {
    const cell = transientCell(
      "hook",
      { name: "a long line the cell may cut" },
      { agent: "Explore" },
    );
    expect(cell.title).toBe("Explore · a long line the cell may cut");
  });
});

// ---- the one clock decision ---------------------------------------------------

describe("the transient's expiry: the client's one clock decision", () => {
  it("draws the transient while the clock is before its expiry", () => {
    const cell = transientCell(
      "hook",
      { name: "still here" },
      { expiresAtMs: BigInt(NOW + 1) },
    );
    expect(cell.querySelector(".footer-activity-hook")?.textContent).toBe(
      "still here",
    );
  });

  it("draws the enduring line once the clock reaches the expiry", () => {
    const cell = transientCell(
      "hook",
      { name: "gone" },
      { expiresAtMs: BigInt(NOW) },
    );
    expect(cell.getAttribute("data-tier")).toBe("enduring");
  });

  it("draws nothing of a lapsed transient", () => {
    const cell = transientCell(
      "hook",
      { name: "gone" },
      { expiresAtMs: BigInt(NOW - 1) },
    );
    expect(cell.textContent).not.toContain("gone");
  });

  it("schedules exactly one re-render at a drawn transient's expiry", () => {
    const { scheduled } = drawCell(
      "idle",
      unpinnedInit(
        transientInit(
          "hook",
          { name: "x" },
          { expiresAtMs: BigInt(NOW + 7_000) },
        ),
      ),
    );
    expect(scheduled).toEqual([NOW + 7_000]);
  });

  it("schedules nothing for a lapsed transient", () => {
    const { scheduled } = drawCell(
      "idle",
      unpinnedInit(
        transientInit("hook", { name: "x" }, { expiresAtMs: BigInt(NOW - 1) }),
      ),
    );
    expect(scheduled).toEqual([]);
  });

  it("schedules nothing for the enduring line alone", () => {
    expect(drawCell("idle", unpinnedInit()).scheduled).toEqual([]);
  });

  it("schedules nothing for a salient line", () => {
    expect(
      drawCell("idle", salientInit("idle", "queryDied", { text: "x" }))
        .scheduled,
    ).toEqual([]);
  });

  it("refuses a lapsed transient whose kind sets no arm, drawn or not", () => {
    const transient = transientInit(
      "hook",
      { name: "x" },
      { expiresAtMs: BigInt(NOW - 1) },
    );
    delete transient.kind;
    expect(() => drawCell("idle", unpinnedInit(transient))).toThrow(
      MalformedView,
    );
  });

  it("refuses a transient with no expiry", () => {
    const transient = transientInit("hook", { name: "x" });
    delete transient.expiry;
    expect(() => drawCell("idle", unpinnedInit(transient))).toThrow(
      MalformedView,
    );
  });

  it("refuses a transient with no event instant", () => {
    const transient = transientInit("hook", { name: "x" });
    delete transient.at;
    expect(() => drawCell("idle", unpinnedInit(transient))).toThrow(
      MalformedView,
    );
  });

  it.each(UNPINNED_ARMS.map((arm) => [arm]))(
    "draws a transient under the %s arm",
    (arm) => {
      const { cell } = drawCell(
        arm,
        unpinnedInit(transientInit("hook", { name: "fmt" })),
      );
      expect(cell.querySelector(".footer-activity-hook")?.textContent).toBe(
        "fmt",
      );
    },
  );
});

// ---- the salient tier -----------------------------------------------------------

describe("the unpinned tiers under working and background", () => {
  // THE QUIET TIER IS RETIRED (owner ruling, 2026-10-01): these statuses carry
  // the same transient-over-enduring cell every other status does.
  it.each(["working", "background"])(
    "draws a live transient under %s",
    (statusCase) => {
      const { cell } = drawCell(
        statusCase,
        unpinnedInit(transientInit("hook", { name: "fmt" })),
      );
      expect(cell.getAttribute("data-tier")).toBe("transient");
    },
  );

  it.each(["working", "background"])(
    "draws the enduring line once the transient under %s lapses",
    (statusCase) => {
      const { cell } = drawCell(
        statusCase,
        unpinnedInit(
          transientInit(
            "hook",
            { name: "fmt" },
            { expiresAtMs: BigInt(NOW) },
          ),
        ),
      );
      expect(cell.getAttribute("data-tier")).toBe("enduring");
    },
  );

  it.each(["working", "background"])(
    "draws the enduring line under %s with no transient",
    (statusCase) => {
      const { cell } = drawCell(statusCase, unpinnedInit());
      expect(cell.getAttribute("data-tier")).toBe("enduring");
    },
  );
});

describe("the salient kinds", () => {
  it.each([
    ["permission", "gatedCall", { text: "Bash: rm -rf …" }, "Bash: rm -rf …"],
    [
      "question",
      "questionLead",
      { text: "2 questions · which?" },
      "2 questions · which?",
    ],
    [
      "waiting",
      "blockedOnUser",
      { detail: "requires action" },
      "requires action",
    ],
    [
      "waiting",
      "coldGateCost",
      { text: "cold at 182k tokens", lead: "cold at ", figure: { text: "182k", windowFill: 0.2 }, tail: " tokens" },
      "cold at 182k tokens",
    ],
    [
      "waiting",
      "interrupting",
      { text: "stopping the turn…" },
      "stopping the turn…",
    ],
    [
      "working",
      "compaction",
      { text: "compacting · 412 of 900" },
      "compacting · 412 of 900",
    ],
    ["vendorFault", "authenticating", { line: "open the login" }, "open the login"],
    // A dead query is a FAILED TURN (owner ruling, 2026-09-28): its line
    // stands in the idle cell the turn_failed arm shares.
    [
      "turnFailed",
      "queryDied",
      { text: "the next prompt restarts it" },
      "the next prompt restarts it",
    ],
    [
      "finishing",
      "finishBlocked",
      { text: "a turn is in flight" },
      "a turn is in flight",
    ],
    [
      "agentReplFault",
      "fault",
      { kind: "resume_failed", detail: "the shim refused" },
      "resume failed · the shim refused",
    ],
    [
      "agentReplFault",
      "fault",
      { kind: "prompts_dir_missing", detail: "no prompts" },
      "prompts dir missing · no prompts",
    ],
    [
      "networkFault",
      "offline",
      { text: "cannot reach api.anthropic.com: no route to host" },
      "cannot reach api.anthropic.com: no route to host",
    ],
    [
      "idle",
      "notification",
      { text: "the agent addressed you" },
      "the agent addressed you",
    ],
  ])("draws the %s cell's %s line", (statusCase, kindCase, value, expected) => {
    expect(salientCell(kindCase, value, statusCase).textContent).toContain(
      expected,
    );
  });

  it("draws the bring-up failure's cause verbatim", () => {
    const cell = salientCell(
      "startFailed",
      { detail: "exit 1: no module" },
      "agentReplFault",
    );
    expect(
      cell.querySelector(".footer-activity-start-failed")?.textContent,
    ).toBe("exit 1: no module");
  });

  it.each([
    "Claude SDK did not start (attempt 3): timed out · retrying",
    "Claude SDK refused to start: auth rejected · restart: SPC o C-c",
    "Claude SDK failed to start · restart: SPC o C-c",
  ])("draws the daemon's vendor-start line verbatim: %s", (text) => {
    const cell = salientCell("vendorStart", { text }, "vendorFault");
    expect(
      cell.querySelector(".footer-activity-vendor-start")?.textContent,
    ).toBe(text);
  });

  it.each([
    ["vendorFault", "the vendor API is overloaded"],
    ["agentReplFault", "the agent process died, and the turn it was running ended with it"],
  ])("draws a %s turn fault's per-cause sentence verbatim", (status, text) => {
    const cell = salientCell("turnEnded", { text }, status);
    expect(cell.querySelector(".footer-activity-turn-ended")?.textContent).toBe(text);
  });

  it("counts a turn fault's stated wait down beside its sentence", () => {
    const cell = salientCell(
      "turnEnded",
      { text: "rate limited by the vendor", retryAt: { atMs: BigInt(NOW + 42_000) } },
      "vendorFault",
    );
    expect(cell.querySelector(".footer-activity-turn-ended")?.textContent).toBe(
      "rate limited by the vendor · retry in 42s",
    );
  });

  it("says a turn fault's wait is over once it has passed", () => {
    const cell = salientCell(
      "turnEnded",
      { text: "rate limited by the vendor", retryAt: { atMs: BigInt(NOW - 1_000) } },
      "vendorFault",
    );
    expect(cell.querySelector(".footer-turn-retry")?.textContent).toBe("ready to retry");
  });

  it("draws no countdown for a turn fault that stated no wait", () => {
    const cell = salientCell("turnEnded", { text: "stopped at the turn limit" }, "vendorFault");
    expect(cell.querySelector(".footer-turn-retry")).toBeNull();
  });

  it("colours the retry ATTEMPT as its own datum", () => {
    const cell = salientCell(
      "retrying",
      { attempt: 2, status: "overloaded" },
      "working",
    );
    expect(cell.querySelector('[data-datum="attempt"]')?.textContent).toBe(
      "2",
    );
  });

  it("draws the retry's status verbatim beside the attempt", () => {
    const cell = salientCell(
      "retrying",
      { attempt: 2, status: "overloaded" },
      "working",
    );
    expect(cell.querySelector(".footer-activity-retrying")?.textContent).toBe(
      "attempt 2 · overloaded",
    );
  });

  it("draws the vendor's attempt limit after the attempt", () => {
    const cell = salientCell(
      "retrying",
      { attempt: 9, status: "overloaded", maxAttempt: 11 },
      "working",
    );
    expect(cell.querySelector(".footer-activity-retrying")?.textContent).toBe(
      "attempt 9 of 11 · overloaded",
    );
  });

  it("counts down to the vendor's next attempt at second resolution", () => {
    const cell = salientCell(
      "retrying",
      {
        attempt: 9,
        status: "overloaded",
        next: { case: "nextAttempt", value: { atMs: BigInt(NOW + 12_000) } },
      },
      "working",
    );
    expect(cell.querySelector(".footer-activity-retrying")?.textContent).toBe(
      "attempt 9 · next try in 12s · overloaded",
    );
  });

  it("draws agent-repl's retry being made as retrying now", () => {
    const cell = salientCell(
      "retrying",
      { attempt: 2, status: "overloaded", next: { case: "retryingNow", value: {} } },
      "working",
    );
    expect(cell.querySelector(".footer-activity-retrying")?.textContent).toBe(
      "attempt 2 · retrying now · overloaded",
    );
  });

  it("draws the offline line alone while no retry waits for the network", () => {
    const cell = salientCell("offline", { text: "cannot reach api.anthropic.com" }, "networkFault");
    expect(cell.querySelector(".footer-activity-network-offline")?.textContent).toBe(
      "cannot reach api.anthropic.com",
    );
  });

  it("draws the offline line saying the failed turn is retried when the network returns", () => {
    const cell = salientCell(
      "offline",
      { text: "cannot reach api.anthropic.com", retry: { attempt: 1 } },
      "networkFault",
    );
    expect(cell.querySelector(".footer-activity-network-offline")?.textContent).toBe(
      "cannot reach api.anthropic.com · retrying when the network returns",
    );
  });

  it("draws agent-repl's retry waiting for the network with no countdown", () => {
    const cell = salientCell(
      "retrying",
      { attempt: 3, status: "ENOTFOUND", next: { case: "awaitingNetwork", value: {} } },
      "working",
    );
    expect(cell.querySelector(".footer-activity-retrying")?.textContent).toBe(
      "attempt 3 · waits for the network · ENOTFOUND",
    );
  });

  it("re-reads the next-attempt countdown on the shared tick", () => {
    const cell = salientCell(
      "retrying",
      {
        attempt: 9,
        status: "overloaded",
        next: { case: "nextAttempt", value: { atMs: BigInt(NOW + 12_000) } },
      },
      "working",
    );
    vi.advanceTimersByTime(1000);
    expect(cell.querySelector("[data-countdown]")?.textContent).toBe(
      "next try in 11s",
    );
  });

  it("holds a next attempt that has already passed at zero", () => {
    const cell = salientCell(
      "retrying",
      {
        attempt: 9,
        status: "overloaded",
        next: { case: "nextAttempt", value: { atMs: BigInt(NOW - 120_000) } },
      },
      "working",
    );
    expect(cell.querySelector("[data-countdown]")?.textContent).toBe(
      "next try in 0s",
    );
  });

  it("keeps counting down, never up, once the promised instant passes", () => {
    const cell = salientCell(
      "retrying",
      {
        attempt: 9,
        status: "overloaded",
        next: { case: "nextAttempt", value: { atMs: BigInt(NOW + 1000) } },
      },
      "working",
    );
    vi.advanceTimersByTime(3000);
    expect(cell.querySelector("[data-countdown]")?.textContent).toBe(
      "next try in 0s",
    );
  });

  it("draws a merge's step line as the salient line under merging", () => {
    const cell = salientCell(
      "mergeStep",
      {
        step: {
          case: "committing",
          value: { subject: "Merge branch 'fix-reconnect'" },
        },
      },
      "merging",
    );
    expect(cell.querySelector(".footer-activity-merge-step")?.textContent).toBe(
      "Merge branch 'fix-reconnect'",
    );
  });

  it("names the merge step line's arm on the cell", () => {
    const cell = salientCell(
      "mergeStep",
      {
        step: {
          case: "committing",
          value: { subject: "Merge branch 'fix-reconnect'" },
        },
      },
      "merging",
    );
    expect(cell.getAttribute("data-arm")).toBe("mergeStep");
  });

  it("counts a wakeup down at second resolution", () => {
    const cell = salientCell(
      "wakeup",
      { wakeAtMs: BigInt(NOW + 252_000) },
      "waiting",
    );
    expect(cell.querySelector("[data-countdown]")?.textContent).toBe(
      "wakes in 4m 12s",
    );
  });

  it("re-reads the wakeup countdown on the shared tick", () => {
    const cell = salientCell(
      "wakeup",
      { wakeAtMs: BigInt(NOW + 252_000) },
      "waiting",
    );
    vi.advanceTimersByTime(1000);
    expect(cell.querySelector("[data-countdown]")?.textContent).toBe(
      "wakes in 4m 11s",
    );
  });

  it("draws the wakeup's reason when the agent gave one", () => {
    const cell = salientCell(
      "wakeup",
      { wakeAtMs: BigInt(NOW + 60_000), reason: { text: "check the deploy" } },
      "waiting",
    );
    expect(
      cell.querySelector(".footer-activity-wakeup")?.textContent,
    ).toContain("check the deploy");
  });

  it("floors a wakeup whose deadline has passed rather than counting backwards", () => {
    const cell = salientCell(
      "wakeup",
      { wakeAtMs: BigInt(NOW - 5000) },
      "waiting",
    );
    expect(cell.querySelector("[data-countdown]")?.textContent).toBe(
      "wakes in 0s",
    );
  });

  it("ticks the salient line's relative age", () => {
    const { cell } = drawCell(
      "idle",
      salientInit("idle", "queryDied", { text: "x" }, BigInt(NOW - 120_000)),
    );
    expect(cell.querySelector("[data-age]")?.textContent).toBe(" · 2m ago");
  });

  it("reads the nearest second when a tick samples just short of one", () => {
    const { cell } = drawCell(
      "idle",
      salientInit("idle", "queryDied", { text: "x" }, BigInt(NOW - 4920)),
    );
    expect(cell.querySelector("[data-age]")?.textContent).toBe(" · 5s ago");
  });

  it("re-reads the age on the shared tick", () => {
    const { cell } = drawCell(
      "idle",
      salientInit("idle", "queryDied", { text: "x" }, BigInt(NOW - 120_000)),
    );
    vi.advanceTimersByTime(60_000);
    expect(cell.querySelector("[data-age]")?.textContent).toBe(" · 3m ago");
  });
});

describe("the fault line", () => {
  it("draws the kind lowercase with spaces, never underscores", () => {
    const cell = salientCell(
      "fault",
      { kind: "watch_open_refused", detail: "handle 7" },
      "agentReplFault",
    );
    expect(cell.textContent).not.toContain("_");
  });

  it("draws the kind alone when the fault carries no detail", () => {
    const cell = salientCell(
      "fault",
      { kind: "session_absent", detail: "" },
      "agentReplFault",
    );
    expect(cell.querySelector(".footer-activity-fault")?.textContent).toBe(
      "session absent",
    );
  });

  // A NON-ESCALATING fault is a TRANSIENT (footer.proto, THE FAULT
  // PARTITION): the session is serving, so it is announced, never pinned.
  it("draws a non-escalating fault as a transient", () => {
    const cell = transientCell("fault", {
      kind: "deploy_failed",
      detail: "build webapp: error TS2322",
    });
    expect(cell.querySelector(".footer-activity-fault")?.textContent).toBe(
      "deploy failed · build webapp: error TS2322",
    );
  });

  it.each([
    ["the turn named no answering response"],
    ["the named answer has no drawn row"],
  ])("draws the unresolved final answer with its detail %s", (detail) => {
    const cell = transientCell("fault", {
      kind: "final_answer_unresolved",
      detail,
    });
    expect(cell.querySelector(".footer-activity-fault")?.textContent).toBe(
      `final answer unresolved · ${detail}`,
    );
  });
});

describe("the update line: a deploy's progress", () => {
  const updateText = (
    update: Record<string, unknown>,
  ): string | null | undefined =>
    salientCell("update", update).querySelector(".footer-activity-update")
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
    const cell = salientCell("update", {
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
    const cell = salientCell("update", {
      phase: { case: "installing", value: {} },
    });
    expect(
      cell.querySelector(".footer-activity-update")?.getAttribute("data-phase"),
    ).toBe("installing");
  });

  it("refuses an update line whose phase is unset", () => {
    expect(() => salientCell("update", {})).toThrow(MalformedView);
  });

  it("refuses a component whose arm is unset", () => {
    expect(() =>
      salientCell("update", {
        phase: { case: "building", value: { components: [{}] } },
      }),
    ).toThrow(MalformedView);
  });

  it("refuses a note whose arm is unset", () => {
    expect(() =>
      salientCell("update", {
        phase: { case: "installing", value: {} },
        notes: [{}],
      }),
    ).toThrow(MalformedView);
  });

  it.each(FOOTER_STATUS_CASES.map((arm) => [arm]))(
    "stands under the %s arm",
    (arm) => {
      const cell = salientCell(
        "update",
        { phase: { case: "installing", value: {} } },
        arm,
      );
      expect(cell.querySelector(".footer-activity-update")?.textContent).toBe(
        "installing",
      );
    },
  );
});

// ---- the transient tier ---------------------------------------------------------

describe("the transient kinds", () => {
  it.each([
    [
      "task",
      { subject: "port the footer", completed: 3, total: 7 },
      ".footer-activity-task",
      "port the footer · 3/7",
    ],
    [
      "hook",
      { name: "protect-master" },
      ".footer-activity-hook",
      "protect-master",
    ],
    [
      "contextInjected",
      { text: "webapp/CLAUDE.md" },
      ".footer-activity-context-injected",
      "webapp/CLAUDE.md",
    ],
    [
      "daemonWarning",
      { operation: "feed.row-order-changed", message: "kept in place" },
      ".footer-activity-daemon-warning",
      "feed.row-order-changed · kept in place",
    ],
    [
      "daemonError",
      { operation: "store.write", message: "disk full" },
      ".footer-activity-daemon-error",
      "store.write · disk full",
    ],
    [
      "sessionChange",
      { text: "model → opus" },
      ".footer-activity-session-change",
      "model → opus",
    ],
    ["updated", {}, ".footer-activity-update", "agent-repl hot reloaded"],
    [
      "updated",
      { notes: [{ note: { case: "shimWhenIdle", value: {} } }] },
      ".footer-activity-update",
      "agent-repl hot reloaded · shim when idle",
    ],
    [
      "compactionConcluded",
      { text: "compacted and resumed (101.6k → 12.4k)" },
      ".footer-activity-compaction",
      "compacted and resumed (101.6k → 12.4k)",
    ],
    [
      "apiRestored",
      { failedAttempts: 8 },
      ".footer-activity-api-restored",
      "API answering again after 8 failed attempts",
    ],
    [
      "apiRestored",
      { failedAttempts: 1 },
      ".footer-activity-api-restored",
      "API answering again after 1 failed attempt",
    ],
    [
      "networkResume",
      { edge: { case: "resumed", value: {} } },
      ".footer-activity-network-resume",
      "network resume · resumed",
    ],
    [
      "networkResume",
      { edge: { case: "gaveUp", value: {} } },
      ".footer-activity-network-resume",
      "network resume · gave up",
    ],
    [
      "networkResume",
      { edge: { case: "abandoned", value: { reason: "the shim stood down" } } },
      ".footer-activity-network-resume",
      "network resume · abandoned · the shim stood down",
    ],
  ])("draws the %s transient %j", (kindCase, value, selector, expected) => {
    expect(
      transientCell(kindCase, value).querySelector(selector)?.textContent,
    ).toBe(expected);
  });

  it("names a concluded compaction's kind on the cell", () => {
    const cell = transientCell("compactionConcluded", { text: "compacted" });
    expect(cell.getAttribute("data-arm")).toBe("compactionConcluded");
  });

  it("colours the task tracker's progress as a figure", () => {
    const cell = transientCell("task", {
      subject: "port",
      completed: 3,
      total: 7,
    });
    expect(cell.querySelector('[data-datum="count"]')?.className).toBe(
      activityDatumClass("count"),
    );
  });

  it("stamps the finished deploy's line with the updated phase", () => {
    const cell = transientCell("updated", {});
    expect(
      cell.querySelector(".footer-activity-update")?.getAttribute("data-phase"),
    ).toBe("updated");
  });

  it("draws a wait's opening edge with its give-up countdown", () => {
    const cell = transientCell("networkResume", {
      edge: {
        case: "waiting",
        value: { givesUpAtMs: BigInt(NOW + 30 * 60_000) },
      },
    });
    expect(
      cell.querySelector(".footer-activity-network-resume")?.textContent,
    ).toBe("network resume · waiting · gives up in 30m");
  });

  it("ticks the give-up countdown down on the shared clock", () => {
    const cell = transientCell("networkResume", {
      edge: {
        case: "waiting",
        value: { givesUpAtMs: BigInt(NOW + 30 * 60_000) },
      },
    });
    vi.advanceTimersByTime(1000);
    expect(cell.querySelector("[data-countdown]")?.textContent).toBe(
      "gives up in 29m",
    );
  });

  it("stamps the wait's edge on the line", () => {
    const cell = transientCell("networkResume", {
      edge: { case: "gaveUp", value: {} },
    });
    expect(
      cell
        .querySelector(".footer-activity-network-resume")
        ?.getAttribute("data-edge"),
    ).toBe("gaveUp");
  });

  it("refuses a network-resume transient whose edge sets no arm", () => {
    expect(() => transientCell("networkResume", {})).toThrow(MalformedView);
  });

  it("refuses a transient KIND the bundle cannot name", () => {
    const activity = activityOf(
      "idle",
      unpinnedInit(transientInit("hook", { name: "fmt" })),
    );
    const pair = (
      activity as unknown as {
        tier: { value: { transient: { kind: unknown } } };
      }
    ).tier.value;
    pair.transient.kind = { case: "teleporting", value: {} };
    expect(() => draw(activity)).toThrow(MalformedView);
  });

  it("prefixes the subagent's label when the transient came from one", () => {
    const cell = transientCell(
      "hook",
      { name: "fmt" },
      { agent: "Explore" },
    );
    expect(cell.querySelector(".footer-activity-transient")?.textContent).toBe(
      "Explore · fmt",
    );
  });

  it("colours the subagent's label as an identity", () => {
    const cell = transientCell(
      "hook",
      { name: "fmt" },
      { agent: "Explore" },
    );
    expect(cell.querySelector('[data-datum="agent"]')?.className).toContain(
      activityDatumClass("agent"),
    );
  });

  it("draws no prefix for the main agent's work", () => {
    const cell = transientCell("hook", { name: "fmt" });
    expect(cell.querySelector('[data-datum="agent"]')).toBeNull();
  });

  it("draws a long line whole, leaving the cut to the stylesheet", () => {
    const name = "x".repeat(500);
    expect(
      transientCell("hook", { name }).querySelector(".footer-activity-hook")
        ?.textContent,
    ).toBe(name);
  });

  it("ticks the transient's relative age", () => {
    const cell = transientCell(
      "hook",
      { name: "fmt" },
      { atMs: BigInt(NOW - 3000) },
    );
    expect(cell.querySelector("[data-age]")?.textContent).toBe(" · 3s ago");
  });
});

// ---- the enduring tier ------------------------------------------------------------

describe("the enduring line", () => {
  // THE CELL IS NEVER EMPTY (owner ruling, 2026-10-06): the unobserved arm
  // once drew an empty line, and the ruling replaced that with words.
  it("draws words when nothing is known of the account's usage", () => {
    expect(
      enduringCell({}).querySelector(".footer-activity-enduring")?.textContent,
    ).toBe(ENDURING_UNOBSERVED_TEXT);
  });

  it.each(UNPINNED_ARMS)(
    "never draws an empty %s cell on an account never observed",
    (arm) => {
      expect(drawCell(arm, unpinnedInit()).cell.textContent).not.toBe("");
    },
  );

  it("draws an allowance whose reset has passed as reset since last seen", () => {
    const cell = enduringCell({
      usage: { overage: allowance(0.97, true, -60_000, "rejected") },
    });
    expect(cell.querySelector('[data-allowance="overage"]')?.textContent).toBe(
      "overage reset since last seen",
    );
  });

  it("draws no percentage for an allowance whose reset has passed", () => {
    const cell = enduringCell({
      usage: { overage: allowance(0.97, true, -60_000) },
    });
    expect(
      cell.querySelector('[data-allowance="overage"] [data-datum="percent"]'),
    ).toBeNull();
  });

  it("drops the verdict of an allowance whose reset has passed", () => {
    const cell = enduringCell({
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
    const cell = enduringCell({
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
    const cell = enduringCell({
      usage: {
        weekly: { overall: allowance(0.31, false, 259_200_000, "allowed") },
        overage: allowance(0.72, true, 3_900_000, "allowedWarning"),
      },
    });
    expect(cell.querySelector(".footer-activity-enduring")?.textContent).toBe(
      `weekly 31% · pace 0.54x · resets in 3d${FOOTER_RATE_SEPARATOR_GAP}|${FOOTER_RATE_SEPARATOR_GAP}overage 72% · resets in 1h 5m`,
    );
  });

  it("draws the overage window beside the weekly one when the vendor reported one", () => {
    const cell = enduringCell({
      usage: {
        weekly: { overall: allowance(0.3, false, 259_200_000) },
        overage: allowance(0.1, false, 7_200_000),
      },
    });
    expect(cell.querySelector('[data-allowance="overage"]')?.textContent).toBe(
      "overage 10% · resets in 2h",
    );
  });

  it("refuses an enduring line that sets no line", () => {
    const activity = activityOf("idle", unpinnedInit());
    const pair = (
      activity as unknown as {
        tier: { value: { enduring: { line: unknown } } };
      }
    ).tier.value;
    pair.enduring.line = { case: undefined };
    expect(() => draw(activity)).toThrow(MalformedView);
  });
  it("colours an allowance's percent by how full it is", () => {
    const cell = enduringCell({
      usage: { overage: allowance(0.85, true, 60_000) },
    });
    const percent = cell.querySelector<HTMLElement>(
      '[data-allowance="overage"] [data-datum="percent"]',
    );
    expect(percent?.textContent).toBe("85%");
    expect(percent?.style.color).toBe(paintedAs(85));
  });

  it("emphasizes the newsworthy allowance", () => {
    const cell = enduringCell({
      usage: { overage: allowance(0.85, true, 60_000) },
    });
    expect(
      cell
        .querySelector('[data-allowance="overage"]')
        ?.getAttribute("data-newsworthy"),
    ).toBe("true");
  });

  it("leaves an allowance that is not newsworthy unemphasized", () => {
    const cell = enduringCell({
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
    const cell = enduringCell({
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
    const cell = enduringCell({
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
    const cell = enduringCell({
      usage: { overage: allowance(0.31, false, 60_000) },
    });
    expect(cell.querySelector(".footer-rate-separator")).toBeNull();
  });

  it("keeps the gaps around the separator in the line's own color", () => {
    const cell = enduringCell({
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
    const cell = enduringCell({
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
    const cell = enduringCell({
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
    const cell = enduringCell({
      usage: { overage: allowance(0.2, false, 3_600_000) },
    });
    vi.advanceTimersByTime(60_000);
    expect(
      cell.querySelector('[data-allowance="overage"] [data-countdown]')
        ?.textContent,
    ).toBe(" · resets in 59m");
  });

  it.each([
    ["usage", { usage: { overage: allowance(0.2, false, 60_000) } }],
    ["unobserved", {}],
  ] as const)("stamps the %s line on the enduring line", (line, figures) => {
    expect(
      enduringCell(figures)
        .querySelector(".footer-activity-enduring")
        ?.getAttribute("data-line"),
    ).toBe(line);
  });

  it("draws no reading age beside the usage figures", () => {
    const cell = enduringCell({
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

  it("draws no age for the enduring line itself", () => {
    expect(enduringCell({}).querySelector(".footer-activity-age")).toBeNull();
  });

  /** An enduring line whose OVERAGE allowance stands at ARM. */
  const armCell = (arm: string): Element | null =>
    enduringCell({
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
    const cell = enduringCell({
      usage: { overage: allowance(0.5, true, 60_000) },
    });
    expect(cell.querySelector('[data-allowance="overage"]')?.className).toBe(
      "footer-allowance footer-allowance-newsworthy",
    );
  });

  it("marks no arm on an allowance with no vendor verdict yet", () => {
    const cell = enduringCell({
      usage: { overage: allowance(0.5, true, 60_000) },
    });
    expect(
      cell
        .querySelector('[data-allowance="overage"]')
        ?.hasAttribute("data-arm"),
    ).toBe(false);
  });
});

// ---- the readers of one tier ------------------------------------------------------

describe("salientKind", () => {
  it("names the salient kind of a pinned cell", () => {
    const activity = activityOf(
      "working",
      salientInit("working", "compaction", { text: "x" }),
    );
    expect(salientKind(activity, "p")?.case).toBe("compaction");
  });

  it("says nothing of an unpinned cell", () => {
    expect(
      salientKind(activityOf("working", unpinnedInit()), "p"),
    ).toBeUndefined();
  });
});

describe("enduringUsage", () => {
  it("hands over the usage an unpinned cell carries", () => {
    const activity = activityOf(
      "idle",
      unpinnedInit(undefined, {
        usage: { overage: allowance(0.1, false, 1000) },
      }),
    );
    expect(enduringUsage(activity, "p")?.overage?.utilization).toBe(0.1);
  });

  it("says nothing of a pinned cell", () => {
    expect(
      enduringUsage(
        activityOf("idle", salientInit("idle", "queryDied", { text: "x" })),
        "p",
      ),
    ).toBeUndefined();
  });
});

describe("drawFooterWeeklyAllowance", () => {
  const WEEK = 259_200_000;

  it("labels the overall figure and draws the per-model ones in parentheses", () => {
    // Arrange + Act
    const cell = enduringCell({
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
    const cell = enduringCell({ usage: { weekly: { overall: allowance(0.4, false, WEEK) } } });

    // Assert
    expect(cell.querySelector('[data-allowance="weekly"]')?.textContent).toBe(
      "weekly 40% · pace 0.70x · resets in 3d",
    );
  });

  it("draws only the model windows the vendor reported", () => {
    // Arrange + Act
    const cell = enduringCell({
      usage: { weekly: { overall: allowance(0.4, false, WEEK), models: { opus: allowance(0.12, false, WEEK) } } },
    });

    // Assert
    expect(cell.querySelector('[data-allowance="weekly"]')?.textContent).toBe(
      "weekly 40% (overall) (12% opus) · pace 0.70x · resets in 3d",
    );
  });

  it("draws the per-model windows alone, with no countdown, when no overall figure stands", () => {
    // Arrange + Act
    const cell = enduringCell({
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
    const cell = enduringCell({
      usage: { weekly: { overall: allowance(0.4, false, WEEK), models: { opus: allowance(0.95, true, WEEK) } } },
    });
    const percent = cell.querySelector<HTMLElement>('[data-weekly-model="opus"] [data-datum="percent"]');

    // Assert
    expect([percent?.textContent, percent?.style.color]).toEqual(["95%", paintedAs(95)]);
  });

  it("wears a model window's own verdict on its figure, not on the overall one", () => {
    // Arrange + Act
    const cell = enduringCell({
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
    const cell = enduringCell({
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
    const cell = enduringCell({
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
    expect(() => enduringCell({ usage: { weekly: {} } })).toThrow(MalformedView);
  });

  it("refuses a models element carrying no model window", () => {
    // Arrange + Act + Assert
    expect(() =>
      enduringCell({ usage: { weekly: { overall: allowance(0.4, false, WEEK), models: {} } } }),
    ).toThrow(MalformedView);
  });
});

// ---- the editor's composer notice ---------------------------------------------

describe("the editor's composer notice joins the transient tier", () => {
  it("draws the notice verbatim as a transient line", () => {
    // Arrange / Act
    const { cell } = drawCell("idle", unpinnedInit(), { text: "send: no daemon connection", atMs: NOW });

    // Assert
    expect(cell.getAttribute("data-tier")).toBe("transient");
    expect(cell.querySelector(".footer-activity-editor-notice")?.textContent).toBe("send: no daemon connection");
  });

  it("schedules the one re-render one transient window after the notice", () => {
    // Arrange / Act
    const { scheduled } = drawCell("idle", unpinnedInit(), { text: "n", atMs: NOW });

    // Assert
    expect(scheduled).toEqual([NOW + TRANSIENT_WINDOW_MS]);
  });

  it("draws the enduring line once the notice's window has passed", () => {
    // Arrange / Act
    const { cell } = drawCell("idle", unpinnedInit(), { text: "gone", atMs: NOW - TRANSIENT_WINDOW_MS });

    // Assert
    expect(cell.getAttribute("data-tier")).toBe("enduring");
  });

  it("gives way to a newer daemon transient", () => {
    // Arrange / Act
    const { cell } = drawCell(
      "idle",
      unpinnedInit(transientInit("hook", { name: "newer" }, { atMs: BigInt(NOW) })),
      { text: "older notice", atMs: NOW - 1 },
    );

    // Assert
    expect(cell.querySelector(".footer-activity-hook")?.textContent).toBe("newer");
  });

  it("is outranked by a standing salient line", () => {
    // Arrange / Act
    const { cell } = drawCell("idle", salientInit("idle", "queryDied", { text: "x" }), { text: "notice", atMs: NOW });

    // Assert
    expect(cell.getAttribute("data-tier")).toBe("salient");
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
    const activity = activityOf(
      "idle",
      unpinnedInit(undefined, {
        usage: {
          weekly: { overall: allowance(weekly ? 0.9 : 0.1, weekly, 1000) },
          overage: allowance(overage ? 0.9 : 0.1, overage, 1000),
        },
      }),
    );
    const usage = enduringUsage(activity, "p");
    if (usage === undefined) throw new Error("no usage");

    // Act
    const labels = orderedAllowances(usage).map((a) => a.label);

    // Assert
    expect(labels).toEqual(["weekly", "overage"]);
  });

  it("draws the monthly spend last", () => {
    // Arrange
    const activity = activityOf(
      "idle",
      unpinnedInit(undefined, {
        usage: {
          weekly: { overall: allowance(0.1, false, 1000) },
          overage: allowance(0.1, false, 1000),
          monthlySpend: cappedSpend(1n, 2n, 0.5),
        },
      }),
    );
    const usage = enduringUsage(activity, "p");
    if (usage === undefined) throw new Error("no usage");

    // Act
    const labels = orderedAllowances(usage).map((a) => a.label);

    // Assert
    expect(labels).toEqual(["weekly", "overage", "monthly_spend"]);
  });

  it("draws a monthly spend alone on the usage line", () => {
    // Act
    const cell = enduringCell({ usage: { monthlySpend: cappedSpend(199_396n, 1_200_000n, 0.166) } });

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
    const activity = activityOf(
      "idle",
      unpinnedInit(undefined, {
        usage: {
          weekly: { overall: allowance(0.5, false, 1000), models: { sonnet: allowance(0.2, false, 1000) } },
          overage: allowance(0.1, false, 1000, "allowed"),
          monthlySpend: cappedSpend(199_396n, 1_200_000n, 0.166),
        },
      }),
    );
    const usage = enduringUsage(activity, "p");
    if (usage === undefined) throw new Error("no usage");
    const { cell } = draw(activity);

    // Act
    const strip = [...cell.querySelectorAll(".footer-rate-figures > [data-allowance]")].map((e) => e.outerHTML);
    const shared = orderedAllowances(usage).map(
      (entry) => drawLabelledAllowance(entry, { ctx: harness().ctx }, "p").outerHTML,
    );

    // Assert
    expect(strip).toEqual(shared);
  });
});

describe("the cold gate's cost line", () => {
  const cost = {
    text: "the conversation is cold at 409,051 context tokens",
    lead: "the conversation is cold at ",
    figure: { text: "409,051", windowFill: 0.41 },
    tail: " context tokens",
  };

  /** The color PERCENT paints on the cold-gate gradient, as the DOM normalizes it. */
  function painted(percent: number): string {
    const probe = document.createElement("span");
    probe.style.color = coldGatePercentColor(percent);
    return probe.style.color;
  }

  it("draws the figure in its own span between the lead and the tail", () => {
    // Act
    const cell = salientCell("coldGateCost", cost, "waiting");
    // Assert
    expect(cell.querySelector(".footer-cold-gate-figure")?.textContent).toBe("409,051");
  });

  it("colors the figure by its window fill on the cold-gate gradient", () => {
    // Act
    const cell = salientCell("coldGateCost", cost, "waiting");
    // Assert
    expect(cell.querySelector<HTMLElement>(".footer-cold-gate-figure")?.style.color).toBe(painted(41));
  });

  it("refuses parts that do not make the composed line", () => {
    // Arrange
    const broken = { ...cost, tail: " tokens" };
    // Act / Assert
    expect(() => salientCell("coldGateCost", broken, "waiting")).toThrow(MalformedView);
  });
});

describe("the compaction line's summarizer spend", () => {
  const sentence = "compacted and resumed (101.6k → 12.4k) · claude-sonnet-5 spent 104.3k tokens";
  const parts = {
    lead: "compacted and resumed (101.6k → 12.4k) · claude-sonnet-5 spent ",
    figure: { text: "104.3k", windowFill: 0.41 },
    tail: " tokens",
  };

  /** The color PERCENT paints on the cold-gate gradient, as the DOM normalizes it. */
  function painted(percent: number): string {
    const probe = document.createElement("span");
    probe.style.color = coldGatePercentColor(percent);
    return probe.style.color;
  }

  it("colors a running line's spend on the cold-gate gradient", () => {
    // Act
    const cell = salientCell("compaction", { text: sentence, parts }, "working");
    // Assert
    expect(cell.querySelector<HTMLElement>(".footer-activity-compaction .footer-cold-gate-figure")?.style.color).toBe(
      painted(41),
    );
  });

  it("draws a running line with no spend verbatim, with no figure", () => {
    // Act
    const cell = salientCell("compaction", { text: "summarizing the conversation (101.6k)…" }, "working");
    // Assert
    expect([
      cell.querySelector(".footer-activity-compaction")?.textContent,
      cell.querySelector(".footer-cold-gate-figure"),
    ]).toEqual(["summarizing the conversation (101.6k)…", null]);
  });

  it("refuses a running line whose parts do not make its text", () => {
    // Act / Assert
    expect(() => salientCell("compaction", { text: sentence, parts: { ...parts, tail: " toks" } }, "working")).toThrow(
      MalformedView,
    );
  });

  it("colors a concluded compaction's spend on the cold-gate gradient", () => {
    // Act
    const cell = transientCell("compactionConcluded", { text: sentence, parts });
    // Assert
    expect(cell.querySelector<HTMLElement>(".footer-activity-compaction .footer-cold-gate-figure")?.style.color).toBe(
      painted(41),
    );
  });

  it("reads a concluded compaction with its spend exactly as its text", () => {
    // Act
    const cell = transientCell("compactionConcluded", { text: sentence, parts });
    // Assert
    expect(cell.querySelector(".footer-activity-compaction")?.textContent).toBe(sentence);
  });

  it("draws the spend's figure exactly as the cold gate's cost line draws its own", () => {
    // Arrange: one drawer serves every cold-gate figure, so a spend and a
    // gate cost of the same fill wear one figure shape and one color.
    const cost = { text: "cold at 409,051 tokens", lead: "cold at ", figure: { text: "409,051", windowFill: 0.41 }, tail: " tokens" };

    // Act
    const spend = salientCell("compaction", { text: sentence, parts }, "working").querySelector<HTMLElement>(
      ".footer-cold-gate-figure",
    );
    const gate = salientCell("coldGateCost", cost, "waiting").querySelector<HTMLElement>(".footer-cold-gate-figure");

    // Assert
    expect([spend?.tagName, spend?.style.color]).toEqual([gate?.tagName, gate?.style.color]);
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
    return drawCell(
      "working",
      salientInit("working", "vendorSilence", { response }, BigInt(NOW - silentMs)),
    ).cell;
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
});

describe("the weekly pace", () => {
  const DAY = 86_400_000;
  const paceOf = (utilization: number, remainingMs: number): Element | null =>
    enduringCell({ usage: { weekly: { overall: allowance(utilization, false, remainingMs) } } }).querySelector(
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
    const cell = enduringCell({ usage: { weekly: { overall: allowance(3 / 7, false, 4 * DAY) } } });

    // Assert
    expect(cell.querySelector('[data-allowance="weekly"]')?.textContent).toBe(
      "weekly 43% · pace 1.00x · resets in 4d",
    );
  });

  it("draws no pace on the overage allowance", () => {
    // Arrange + Act
    const cell = enduringCell({ usage: { overage: allowance(0.5, false, 3 * DAY) } });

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
