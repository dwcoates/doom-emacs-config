// @vitest-environment jsdom
// The merge queue as a space: a member's standing on its row, the queue's
// header, and the head's stages. See src/sidebar/queue-space.ts.
import { create, type MessageInitShape } from "@bufbuild/protobuf";
import { beforeEach, describe, expect, it } from "vitest";

// THE ONE DRAG GESTURE is the webapp's (`drag.ts`), tested on its own: the
// queue's drag is asked here only which press it hands it, through the
// press `installQueueDrag` takes (a module mock would not hold in a worker
// that already loaded `drag.ts`, since the unit suite shares its modules).
const pressed: string[] = [];
let pressedSpec: DragSpec | null = null;
const recordPress = (_arrange: unknown, spec: DragSpec): void => {
  pressed.push(spec.item.getAttribute("data-roster-row") ?? "");
  pressedSpec = spec;
};
import { DiscardMergeResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_discard_merge_pb";
import { RequeueMergeResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_requeue_merge_pb";
import { UpdateMergeQueueResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_merge_queue_pb";
import {
  RosterOpenRowSpaceMergeQueueCountSchema,
  RosterOpenRowSpaceMergeQueueSchema,
  RosterRowStatusMergingSchema,
  RosterRowDetailMergeStageSchema,
  RosterRowQueueSchema,
  type RosterOpenRowSpaceMergeQueue,
  type RosterRowQueue,
} from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { UpdateSidebarViewResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_sidebar_view_pb";
import { SelectInEditorResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_select_in_editor_pb";
import type { DragSpec } from "../../src/drag.js";
import { MERGE_GLYPH } from "../../src/merge-glyph.js";
import { MalformedView } from "../../src/rpc/malformed.js";
import {
  decorateQueueHeader,
  installQueueDrag,
  drawMergeStages,
  drawRosterRowQueue,
  queueGlyphTitle,
  queueMemberMarkOf,
  queuePausedValue,
  queueSwitchOf,
  renumberWaiting,
  QUEUE_LAST_MERGE_AGE_CLASS,
  QUEUE_LAST_MERGE_CLASS,
  QUEUE_MERGES_TODAY_CLASS,
  QUEUE_PAUSED_ATTRIBUTE,
  QUEUE_PLACE_CLASS,
  QUEUE_WAITING_ATTRIBUTE,
  QUEUE_WORD_ATTRIBUTE,
} from "../../src/sidebar/queue-space.js";
import { createArrangeHold } from "../../src/sidebar/arrange.js";
import { drawRosterRow } from "../../src/sidebar/row.js";
import { NO_MARKERS, rosterRowMark } from "../../src/sidebar/tones.js";
import { formatAge } from "../../src/duration.js";
import { cascadedValue, inRail } from "../stylesheet.js";
import { appContext, fakeTicker, roster, row, sidebarContext } from "./harness.js";

const MERGE = { id: "w-merge", dir: "/repos/one/w-merge" };

/** A row standing of ARM. */
function standing(arm: MessageInitShape<typeof RosterRowQueueSchema>["standing"]): RosterRowQueue {
  return create(RosterRowQueueSchema, { standing: arm });
}

const waiting = (number: number) => standing({ case: "waiting", value: { place: { number } } });
const active = (text: string) => standing({ case: "active", value: { word: { text } } });
const activeWithSession = (text: string, arm: string) => standing({ case: "active", value: { word: { text }, session: { arm } } });
const evicted = () =>
  standing({ case: "evicted", value: { word: { text: "evicted" }, requeue: { merge: MERGE }, discard: { merge: MERGE } } });
const github = () => standing({ case: "github", value: { place: { place: 3, total: 5 } } });

/** A merge queue header of RUN, whose last merge landed at LAST_MERGE_MS when given. */
function header(run: MessageInitShape<typeof RosterOpenRowSpaceMergeQueueSchema>["run"], lastMergeMs?: bigint): RosterOpenRowSpaceMergeQueue {
  return create(RosterOpenRowSpaceMergeQueueSchema, {
    key: { repository: { id: "repo-1", dir: "/repos/repo-1" } },
    count: { hidden: 6 },
    run,
    ...(lastMergeMs === undefined ? {} : { lastMerge: { mergedAtMs: lastMergeMs, workspace: { id: "w-merged" }, mergesToday: 3 } }),
  });
}

const running = header({ case: "running", value: {} });
const paused = (hard = false, by?: "user" | "deployCheck") =>
  header({
    case: "paused",
    value: {
      hard,
      pausedAtMs: 0n,
      ...(by === undefined ? {} : { by: { asker: by === "user" ? { case: "user", value: {} } : { case: "deployCheck", value: {} } } }),
    },
  });

/** A sidebar whose daemon records each queue call it is asked. */
function recording(): { calls: string[]; sc: ReturnType<typeof sidebarContext> } {
  const calls: string[] = [];
  const sc = sidebarContext(
    appContext({
      requeueMerge: (request) => {
        calls.push(`requeue ${request.workspace?.id ?? ""} ${request.placement?.place.case ?? ""}`);
        return create(RequeueMergeResponseSchema, { result: { case: "success", value: {} } });
      },
      discardMerge: (request) => {
        calls.push(`discard ${request.workspace?.id ?? ""}`);
        return create(DiscardMergeResponseSchema, { result: { case: "success", value: {} } });
      },
      selectInEditor: (request) => {
        calls.push(`select ${request.workspace?.id ?? ""}`);
        return create(SelectInEditorResponseSchema, { result: { case: "success", value: { route: { case: "relayed", value: {} } } } });
      },
      updateSidebarView: (request) => {
        const change = request.change;
        calls.push(`view ${change.case ?? ""} ${change.case === "showSection" ? (change.value.section?.section.case ?? "") : ""}`);
        return create(UpdateSidebarViewResponseSchema, { result: { case: "success", value: {} } });
      },
      updateMergeQueue: (request) => {
        calls.push(`queue ${request.action.case ?? ""}`);
        return create(UpdateMergeQueueResponseSchema, { result: { case: "success", value: {} } });
      },
    }),
  );
  return { calls, sc };
}

/** Workspace ID's row, standing QUEUE. */
function queued(id: string, queue: RosterRowQueue): ReturnType<typeof row> {
  const r = row({ id });
  r.queue = queue;
  return r;
}

/** Let the calls a click fired settle. */
const settle = () => new Promise((resolve) => setTimeout(resolve, 0));

describe("drawRosterRowQueue", () => {
  it.each([
    ["a waiting merge draws its place before its name", waiting(2), { place: "2", word: undefined, waiting: true }],
    ["an active merge draws its word", active("testing"), { place: undefined, word: "testing", waiting: false }],
    ["an evicted merge draws its word", evicted(), { place: undefined, word: "evicted", waiting: false }],
    ["a GitHub merge queue's place is drawn before the name", github(), { place: "#3 of 5", word: undefined, waiting: false }],
  ])("%s", (_name, u, want) => {
    // Act
    const parts = drawRosterRowQueue(u, "ready", sidebarContext(), () => undefined, "q");

    // Assert
    expect({ place: parts.place?.textContent ?? undefined, word: parts.word?.textContent ?? undefined, waiting: parts.waiting }).toEqual(want);
  });

  it("gives an evicted merge its re-enqueue control and its discard", () => {
    // Act
    const parts = drawRosterRowQueue(evicted(), "ready", sidebarContext(), () => undefined, "q");

    // Assert
    expect([parts.requeue?.getAttribute("data-verb"), parts.discard?.id]).toEqual(["requeue", MERGE.id]);
  });

  it("refuses a word that is not one word", () => {
    expect(() => drawRosterRowQueue(active("fixing tests"), "ready", sidebarContext(), () => undefined, "q")).toThrow(/one word/);
  });

  it("refuses a standing with no arm", () => {
    expect(() => drawRosterRowQueue(create(RosterRowQueueSchema, {}), "ready", sidebarContext(), () => undefined, "q")).toThrow(MalformedView);
  });

  it("requeues an evicted merge at the back on a click of its control", async () => {
    // Arrange
    const { calls, sc } = recording();
    const parts = drawRosterRowQueue(evicted(), "ready", sc, () => undefined, "q");
    document.body.appendChild(parts.requeue as HTMLElement);

    // Act
    parts.requeue?.click();
    await settle();

    // Assert
    expect(calls).toEqual([`requeue ${MERGE.id} back`]);
  });

  it("selects an evicted merge standing at its cold gate in place of requeueing it", async () => {
    // Arrange
    const { calls, sc } = recording();
    const selected: string[] = [];
    const parts = drawRosterRowQueue(evicted(), "coldGate", sc, () => selected.push("select"), "q");

    // Act
    parts.requeue?.click();
    await settle();

    // Assert
    expect([calls, selected]).toEqual([[], ["select"]]);
  });
});

describe("the standard row in the queue's space", () => {
  it("draws a waiting member's place before its name and marks it a grip", () => {
    // Act
    const ws = drawRosterRow(queued("w-merge", waiting(1)), sidebarContext(), "r");

    // Assert
    const line = ws.querySelector(".row") as HTMLElement;
    const classes = [...line.children].map((el) => el.className.split(" ")[0]);
    expect([classes.indexOf("sb-mq-place") < classes.indexOf("name"), ws.hasAttribute(QUEUE_WAITING_ATTRIBUTE)]).toEqual([true, true]);
  });

  it("draws an active member's word after its name", () => {
    // Act
    const ws = drawRosterRow(queued("w-merge", active("deploying")), sidebarContext(), "r");

    // Assert
    const name = ws.querySelector(".row > .name") as HTMLElement;
    expect([name.nextElementSibling?.className, name.nextElementSibling?.textContent]).toEqual(["sb-mq-label", "deploying"]);
  });

  it("offers an evicted member's discard in its row menu", async () => {
    // Arrange
    const { calls, sc } = recording();
    const ws = drawRosterRow(queued("w-merge", evicted()), sc, "r");
    document.body.appendChild(ws);

    // Act
    (ws.querySelector('[data-verb="discard-merge"]') as HTMLElement).click();
    await settle();

    // Assert
    expect(calls).toEqual([`discard ${MERGE.id}`]);
  });

  it("offers no discard on a row standing in no queue", () => {
    expect(drawRosterRow(row({ id: "w-other" }), sidebarContext(), "r").querySelector('[data-verb="discard-merge"]')).toBeNull();
  });
});

describe("the merge queue's header", () => {
  it.each([
    ["a running queue is paused", running, "pause"],
    ["a paused queue is resumed", paused(), "resume"],
    ["a queue held only for its deploy check is paused", paused(false, "deployCheck"), "pause"],
  ])("queueSwitchOf: %s", (_name, u, want) => {
    expect(queueSwitchOf(u, "h")).toBe(want);
  });

  it.each([
    ["running", running, null],
    ["paused", paused(), "pause"],
    ["stopped", paused(true), "hard"],
    ["held for its deploy check", paused(false, "deployCheck"), "check"],
  ])("queuePausedValue: %s", (_name, u, want) => {
    expect(queuePausedValue(u, "h")).toBe(want);
  });

  it.each([
    ["running", running, "Pause the merge queue."],
    ["paused by the user", paused(false, "user"), "Paused 1m ago by you. Click to resume."],
    ["stopped", paused(true), "Stopped 1m ago. Click to resume."],
    ["held for its deploy check", paused(false, "deployCheck"), "Held for a deploy check 1m ago; the merge queue lead's approval releases it. Click to pause the queue."],
  ])("queueGlyphTitle: %s", (_name, u, want) => {
    expect(queueGlyphTitle(u, 60_000, "h")).toBe(want);
  });

  it("draws the glyph before the label, the last merge's age after it, and the pause on the box", () => {
    // Arrange
    const box = document.createElement("div");
    const head = document.createElement("div");
    const label = document.createElement("span");
    label.className = "sb-subsection-label";
    head.appendChild(label);
    box.appendChild(head);

    // Act
    decorateQueueHeader(box, label, paused(false, "user"), sidebarContext(), "h");
    const word = header({ case: "running", value: {} }, 1_000n);
    const box2 = document.createElement("div");
    const label2 = document.createElement("span");
    box2.appendChild(label2);
    const sc = sidebarContext();
    decorateQueueHeader(box2, label2, word, sc, "h");

    // Assert
    expect([
      [...head.children].map((el) => el.className.split(" ")[0]),
      box.getAttribute(QUEUE_PAUSED_ATTRIBUTE),
      [...box2.children].map((el) => el.textContent),
      box2.hasAttribute(QUEUE_PAUSED_ATTRIBUTE),
    ]).toEqual([["sb-mq-glyph", "sb-subsection-label", "sb-space-count"], "pause", [MERGE_GLYPH, "", "(6)", `last merge ${formatAge(sc.ctx.ticker.now() - 1_000)} ago - 3 today`], false]);
  });

  it("draws no count on a queue that hides nothing, its last merge right after its name", () => {
    // Arrange
    const box = document.createElement("div");
    const label = document.createElement("span");
    box.appendChild(label);
    const sc = sidebarContext();
    const u = header({ case: "running", value: {} }, 1_000n);
    u.count = create(RosterOpenRowSpaceMergeQueueCountSchema, { hidden: 0 });

    // Act
    decorateQueueHeader(box, label, u, sc, "h");

    // Assert
    expect([...box.children].map((el) => el.textContent)).toEqual([MERGE_GLYPH, "", `last merge ${formatAge(sc.ctx.ticker.now() - 1_000)} ago - 3 today`]);
  });

  it("repaints the last merge's age on each tick and draws nothing when no merge landed", () => {
    // Arrange
    const ticker = fakeTicker(10_000);
    const sc = sidebarContext(appContext({}, ticker));
    const box = document.createElement("div");
    const label = document.createElement("span");
    box.appendChild(label);
    const none = document.createElement("div");
    const noneLabel = document.createElement("span");
    none.appendChild(noneLabel);

    // Act
    decorateQueueHeader(box, label, header({ case: "running", value: {} }, 0n), sc, "h");
    decorateQueueHeader(none, noneLabel, running, sc, "h");
    const before = box.querySelector(`.${QUEUE_LAST_MERGE_CLASS}`)?.textContent;
    ticker.tick(70_000);

    // Assert
    expect([before, box.querySelector(`.${QUEUE_LAST_MERGE_CLASS}`)?.textContent, none.querySelector(`.${QUEUE_LAST_MERGE_CLASS}`)]).toEqual([
      "last merge 10s ago - 3 today",
      "last merge 1m 10s ago - 3 today",
      null,
    ]);
  });

  it("draws the duration alone as the age within the last merge's words", () => {
    // Arrange
    const sc = sidebarContext(appContext({}, fakeTicker(331_000)));
    const box = document.createElement("div");
    const label = document.createElement("span");
    box.appendChild(label);

    // Act
    decorateQueueHeader(box, label, header({ case: "running", value: {} }, 1_000n), sc, "h");

    // Assert
    expect(box.querySelector(`.${QUEUE_LAST_MERGE_AGE_CLASS}`)?.textContent).toBe("5m 30s");
  });

  it.each([
    ["an escalated check", true, ["queue releaseEscalation"]],
    ["no escalation", false, []],
  ] as const)("releases %s from the header", async (_name, escalated, want) => {
    // Arrange
    const { calls, sc } = recording();
    const box = document.createElement("div");
    const label = document.createElement("span");
    box.appendChild(label);
    document.body.appendChild(box);
    const u = create(RosterOpenRowSpaceMergeQueueSchema, {
      key: { repository: { id: "repo-1", dir: "/repos/repo-1" } },
      count: { hidden: 6 },
      run: { case: "running", value: {} },
      ...(escalated ? { escalation: { release: {} } } : {}),
    });
    decorateQueueHeader(box, label, u, sc, "h");

    // Act
    box.querySelector<HTMLElement>('[data-verb="release-escalation"]')?.click();
    await settle();

    // Assert
    expect(calls).toEqual(want);
  });

  it("pauses a running queue on a click of its glyph", async () => {
    // Arrange
    const { calls, sc } = recording();
    const box = document.createElement("div");
    const label = document.createElement("span");
    box.appendChild(label);
    document.body.appendChild(box);
    decorateQueueHeader(box, label, running, sc, "h");

    // Act
    (box.querySelector(".sb-mq-glyph") as HTMLElement).click();
    await settle();

    // Assert
    expect(calls).toEqual(["queue pause"]);
  });
  it("switches to the workspace whose merge landed on a click of the last merge's duration", async () => {
    // Arrange
    const { calls, sc } = recording();
    const box = document.createElement("div");
    const label = document.createElement("span");
    box.appendChild(label);
    document.body.appendChild(box);
    let headerClicks = 0;
    box.addEventListener("click", () => headerClicks++);
    decorateQueueHeader(box, label, header({ case: "running", value: {} }, 0n), sc, "h");

    // Act
    box.querySelector<HTMLElement>(`.${QUEUE_LAST_MERGE_AGE_CLASS}`)?.click();
    await settle();

    // Assert
    expect([calls, headerClicks]).toEqual([["select w-merged"], 0]);
  });

  it("shows Recently Merged on a click of today's count, keeping the click from the header", async () => {
    // Arrange
    const { calls, sc } = recording();
    const box = document.createElement("div");
    const label = document.createElement("span");
    box.appendChild(label);
    document.body.appendChild(box);
    let headerClicks = 0;
    box.addEventListener("click", () => headerClicks++);
    decorateQueueHeader(box, label, header({ case: "running", value: {} }, 0n), sc, "h");

    // Act
    box.querySelector<HTMLElement>(`.${QUEUE_MERGES_TODAY_CLASS}`)?.click();
    await settle();

    // Assert
    expect([calls, headerClicks]).toEqual([["view showSection recentlyMerged"], 0]);
  });

  it("draws today's count alone as the clickable words", () => {
    // Arrange
    const sc = sidebarContext(appContext({}));
    const box = document.createElement("div");
    const label = document.createElement("span");
    box.appendChild(label);

    // Act
    decorateQueueHeader(box, label, header({ case: "running", value: {} }, 0n), sc, "h");

    // Assert
    expect(box.querySelector(`.${QUEUE_MERGES_TODAY_CLASS}`)?.textContent).toBe("3 today");
  });

  it("offers the pointer over today's count", () => {
    // Arrange
    const today = document.createElement("span");
    today.className = QUEUE_MERGES_TODAY_CLASS;

    // Act
    const cursor = inRail(today, () => cascadedValue(today, "cursor"));

    // Assert
    expect(cursor).toBe("pointer");
  });

  it("leaves a click on the last merge's other words to the header", async () => {
    // Arrange
    const { calls, sc } = recording();
    const box = document.createElement("div");
    const label = document.createElement("span");
    box.appendChild(label);
    document.body.appendChild(box);
    let headerClicks = 0;
    box.addEventListener("click", () => headerClicks++);
    decorateQueueHeader(box, label, header({ case: "running", value: {} }, 0n), sc, "h");

    // Act
    box.querySelector<HTMLElement>(`.${QUEUE_LAST_MERGE_CLASS}`)?.click();
    await settle();

    // Assert
    expect([calls, headerClicks]).toEqual([[], 1]);
  });

  it("refuses a last merge that names no workspace", () => {
    // Arrange
    const box = document.createElement("div");
    const label = document.createElement("span");
    box.appendChild(label);
    const u = create(RosterOpenRowSpaceMergeQueueSchema, {
      key: { repository: { id: "repo-1", dir: "/repos/repo-1" } },
      count: { hidden: 6 },
      run: { case: "running", value: {} },
      lastMerge: { mergedAtMs: 0n },
    });

    // Act
    const draw = () => decorateQueueHeader(box, label, u, sidebarContext(), "h");

    // Assert
    expect(draw).toThrow();
  });

  it("refuses a header that carries no count", () => {
    // Arrange
    const box = document.createElement("div");
    const label = document.createElement("span");
    box.appendChild(label);
    const u = create(RosterOpenRowSpaceMergeQueueSchema, {
      key: { repository: { id: "repo-1", dir: "/repos/repo-1" } },
      run: { case: "running", value: {} },
    });

    // Act and assert
    expect(() => decorateQueueHeader(box, label, u, sidebarContext(), "h")).toThrow(MalformedView);
  });

  it("pauses an empty queue on a click of its glyph", async () => {
    // Arrange
    const { calls, sc } = recording();
    const box = document.createElement("div");
    const label = document.createElement("span");
    box.appendChild(label);
    document.body.appendChild(box);
    const empty = create(RosterOpenRowSpaceMergeQueueSchema, {
      key: { repository: { id: "repo-1", dir: "/repos/repo-1" } },
      count: { hidden: 0 },
      run: { case: "running", value: {} },
    });
    decorateQueueHeader(box, label, empty, sc, "h");

    // Act
    (box.querySelector(".sb-mq-glyph") as HTMLElement).click();
    await settle();

    // Assert
    expect([box.querySelector(".sb-space-count"), calls]).toEqual([null, ["queue pause"]]);
  });
});

describe("a queue member's status mark", () => {
  it.each([
    ["a merge at work from a daemon naming no session draws the merge's tone on the dot, never the glyph", "merging", false, "dot"],
    ["a merge running a turn from a daemon naming no session draws the turn's own mark", "thinking", true, "dot"],
  ] as const)("%s", (_name, arm, mergeTurn, want) => {
    expect(rosterRowMark(arm, { ...NO_MARKERS, mergeTurn, queueMember: { case: "active", session: undefined } }).glyph).toBe(want);
  });

  // Every member's dot was purple (stage 10 recheck, 0.652.1).
  it.each([
    ["a waiting member is grey whatever its session does", "mergeQueued", { case: "waiting" }, { tone: "tone-none", glyph: "dot" }],
    ["a merge at work draws its session's own status", "merging", { case: "active", session: "ready" }, { tone: rosterRowMark("ready", NO_MARKERS).toneClass, glyph: "dot" }],
    ["a repair running a turn draws the turn's status through the same path", "thinking", { case: "active", session: "thinking" }, { tone: rosterRowMark("thinking", NO_MARKERS).toneClass, glyph: "dot" }],
    ["an active member from a daemon naming no session keeps the merging dot", "merging", { case: "active", session: undefined }, { tone: rosterRowMark("merging", NO_MARKERS).toneClass, glyph: "dot" }],
  ] as const)("%s", (_name, arm, queueMember, want) => {
    const mark = rosterRowMark(arm, { ...NO_MARKERS, queueMember });
    expect({ tone: mark.toneClass, glyph: mark.glyph }).toEqual(want);
  });

  it("draws an active member's session tone on its row and dot, not the merge's", () => {
    const r = row({ id: "w-1", status: { case: "merging", value: {} } });
    r.queue = activeWithSession("deploying", "ready");
    const drawn = drawRosterRow(r, sidebarContext(), "R");
    const want = rosterRowMark("ready", NO_MARKERS).toneClass;
    expect([drawn.classList.contains(want), drawn.querySelector(".st")?.classList.contains(want)]).toEqual([true, true]);
  });

  it("draws a waiting member's dot grey and its name in the viewed grey", () => {
    const r = row({ id: "w-1", status: { case: "mergeQueued", value: {} } });
    r.queue = waiting(1);
    const drawn = drawRosterRow(r, sidebarContext(), "R");
    expect([drawn.querySelector(".st")?.classList.contains("tone-none"), drawn.querySelector(".name")?.classList.contains("viewed")]).toEqual([true, true]);
  });

  it.each([
    ["a merge's own arm", "merging"],
    ["a waiting merge's arm", "merge_queued"],
    ["a name no vocabulary holds", "sleepy"],
  ])("refuses a session status naming %s", (_what, arm) => {
    expect(() => queueMemberMarkOf(activeWithSession("testing", arm), "q")).toThrow(MalformedView);
  });

  it.each([
    ["a waiting standing", waiting(1), { case: "waiting" }],
    ["an evicted standing", evicted(), { case: "evicted" }],
    ["a GitHub standing, no member of a space", github(), undefined],
    ["an active standing naming its session", activeWithSession("testing", "turn_failed"), { case: "active", session: "turnFailed" }],
  ] as const)("reads %s", (_what, standing, want) => {
    expect(queueMemberMarkOf(standing, "q")).toEqual(want);
  });

  it("leaves the merge glyph to a row outside the queue's space", () => {
    expect(rosterRowMark("merging", NO_MARKERS).glyph).not.toBe("dot");
  });

  it("draws a member's row with no merge glyph", () => {
    const r = queued("w-merge", active("testing"));
    r.status = { case: "merging", value: create(RosterRowStatusMergingSchema, {}) };
    const mark = drawRosterRow(r, sidebarContext(), "r").querySelector(".row > .st") as HTMLElement;
    expect(mark.getAttribute("data-glyph")).toBe("dot");
  });
});

describe("drawMergeStages", () => {
  it("draws each stage with its state and its round", () => {
    // Arrange
    const stages = [
      create(RosterRowDetailMergeStageSchema, { label: { text: "rebasing", round: 1 }, state: { case: "succeeded", value: { startedAtMs: 0n, endedAtMs: 61_000n } } }),
      create(RosterRowDetailMergeStageSchema, { label: { text: "committing", round: 2 }, state: { case: "live", value: { startedAtMs: 0n } } }),
      create(RosterRowDetailMergeStageSchema, { label: { text: "tests", round: 1 }, state: { case: "held", value: { startedAtMs: 0n } } }),
    ];

    // Act
    const strip = drawMergeStages(stages, "s");

    // Assert
    const drawn = [...strip.children].map((el) => [el.getAttribute("data-state"), el.querySelector(".sb-mq-stage-label")?.textContent]);
    expect([strip.className, drawn, (strip.children[0] as HTMLElement).title !== ""]).toEqual([
      "sb-mq-stages",
      [
        ["succeeded", "rebasing"],
        ["live", "committing (2)"],
        ["held", "tests"],
      ],
      true,
    ]);
  });

  it("refuses a stage with no state", () => {
    expect(() => drawMergeStages([create(RosterRowDetailMergeStageSchema, { label: { text: "tests", round: 1 } })], "s")).toThrow(MalformedView);
  });
});

describe("installQueueDrag", () => {
  beforeEach(() => {
    pressed.length = 0;
  });

  /** A queue space whose body holds a waiting member and an active one. */
  function space(sc: ReturnType<typeof sidebarContext>): { body: HTMLElement; waitingRow: HTMLElement; activeRow: HTMLElement } {
    const box = document.createElement("div");
    const body = document.createElement("div");
    box.appendChild(body);
    const waitingRow = drawRosterRow(queued("w-wait", waiting(1)), sc, "r");
    const activeRow = drawRosterRow(queued("w-work", active("testing")), sc, "r");
    body.append(activeRow, waitingRow);
    installQueueDrag(box, body, sc, recordPress);
    document.body.appendChild(box);
    return { body, waitingRow, activeRow };
  }

  const press = (el: Element) =>
    el.dispatchEvent(Object.assign(new MouseEvent("pointerdown", { bubbles: true, button: 0 }), { isPrimary: true }));

  it.each([
    ["a waiting member is a grip", "waiting", ["w-wait"]],
    ["an active member is no grip", "active", []],
  ] as const)("%s", (_name, which, want) => {
    // Arrange
    const drawn = space(sidebarContext());

    // Act
    press((which === "waiting" ? drawn.waitingRow : drawn.activeRow).querySelector(".row") as HTMLElement);

    // Assert
    expect(pressed).toEqual(want);
  });

  /** A queue whose third waiting member was dropped ahead of its first, the daemon answering RESULT; the roster revisions drawn since. */
  function dropThirdFirst(result: MessageInitShape<typeof UpdateMergeQueueResponseSchema>["result"]) {
    const sc = sidebarContext(appContext({ updateMergeQueue: () => create(UpdateMergeQueueResponseSchema, { result }) }));
    const drawn: number[] = [];
    sc.arrange.hold = createArrangeHold((streams) => drawn.push(Number(streams.revision)));
    sc.arrange.hold.offer(roster({ revision: 6n }));
    document.createElement("div").append(sc.arrange.status);
    const box = document.createElement("div");
    const body = document.createElement("div");
    box.append(body);
    const rows = [1, 2, 3].map((place) => drawRosterRow(queued(`w-${place}`, waiting(place)), sc, "r"));
    body.append(drawRosterRow(queued("w-head", active("testing")), sc, "r"), ...rows);
    installQueueDrag(box, body, sc, recordPress);
    press(rows[2].querySelector(".row") as HTMLElement);
    body.insertBefore(rows[2], rows[0]);
    pressedSpec?.dropped(body, rows[0]);
    return { sc, body, drawn };
  }

  /** Each member of BODY in order, with the place it draws. */
  const placesOf = (body: HTMLElement): (string | null | undefined)[][] =>
    [...body.children].map((el) => [el.getAttribute("data-roster-row"), el.querySelector(`.${QUEUE_PLACE_CLASS}`)?.textContent]);

  it("shows the new places the instant a merge is dropped, before the daemon answers", () => {
    // Act
    const { body } = dropThirdFirst({ case: "success", value: { rosterRevision: 7n } });

    // Assert
    expect(placesOf(body)).toEqual([["w-head", undefined], ["w-3", "1"], ["w-1", "2"], ["w-2", "3"]]);
  });

  it("holds the drawing past the answer until the roster it names arrives", async () => {
    // Arrange
    const { sc, drawn } = dropThirdFirst({ case: "success", value: { rosterRevision: 7n } });
    await settle();

    // Act
    const before = [...drawn];
    sc.arrange.hold.offer(roster({ revision: 7n }));

    // Assert
    expect([before, drawn]).toEqual([[6], [6, 7]]);
  });

  it("draws the daemon's own places again when the move is refused", async () => {
    // Arrange / Act
    const { sc, drawn } = dropThirdFirst({ case: "error", value: { cause: { case: "unknownWorkspace", value: {} } } });
    await settle();

    // Assert
    expect([drawn, sc.arrange.hold.holding()]).toEqual([[6, 6], false]);
  });
});

describe("renumberWaiting", () => {
  /** Rows drawing PLACES, in order. */
  const rowsOf = (places: number[]) => places.map((place) => drawRosterRow(queued(`w-${place}`, waiting(place)), sidebarContext(), "r"));
  const numbersOf = (rows: HTMLElement[]) => rows.map((el) => el.querySelector(`.${QUEUE_PLACE_CLASS}`)?.textContent);

  it.each([
    { name: "orders places by number, never as text", places: [10, 9, 11], want: ["9", "10", "11"] },
    { name: "keeps the places held, gaps included", places: [5, 2], want: ["2", "5"] },
    { name: "leaves a lone waiting member as it is", places: [3], want: ["3"] },
  ])("$name", ({ places, want }) => {
    // Arrange
    const rows = rowsOf(places);

    // Act
    renumberWaiting(rows);

    // Assert
    expect(numbersOf(rows)).toEqual(want);
  });

  it("refuses a row that draws no place", () => {
    const row = drawRosterRow(queued("w-1", active("testing")), sidebarContext(), "r");
    expect(() => renumberWaiting([row])).toThrow("invariant: a waiting member's row draws its place");
  });
});

// A PAUSED QUEUE INKS ITS HEADER AND ITS HEAD'S WORD ORANGE, and no other row
// changes (stage 10 recheck, 0.652.1: every member's word turned orange).
describe("a paused queue's ink", () => {
  const ORANGE = "var(--canonical-orange)";

  /** A paused queue's box (PAUSED its data-paused) with a header label and a member row drawing WORD; the ink of LABEL and of the word. */
  function inkOf(word: string, paused: string | null): { label: string; word: string } {
    const box = document.createElement("div");
    box.className = "sb-subsection";
    if (paused !== null) box.setAttribute(QUEUE_PAUSED_ATTRIBUTE, paused);
    const head = document.createElement("div");
    head.className = "sb-subsection-head";
    const label = document.createElement("span");
    label.className = "sb-subsection-label";
    head.append(label);
    const member = drawRosterRow(queued("w-1", word === "evicted" ? evicted() : active(word)), sidebarContext(), "R");
    const rows = document.createElement("div");
    rows.className = "rows";
    rows.append(member);
    box.append(head, rows);
    return inRail(box, () => ({
      label: cascadedValue(label, "color"),
      word: cascadedValue(member.querySelector(`[${QUEUE_WORD_ATTRIBUTE}]`) as Element, "color"),
    }));
  }

  it("names its word on every queue word", () => {
    expect(drawRosterRowQueue(active("testing"), "merging", sidebarContext(), () => {}, "q").word?.getAttribute(QUEUE_WORD_ATTRIBUTE)).toBe("testing");
  });

  it.each([
    ["the head's word", "paused", "pause", ORANGE],
    ["an active member's word", "testing", "pause", "var(--blocked)"],
    ["a repairing member's word", "fixing", "pause", "var(--blocked)"],
    ["an evicted member's word", "evicted", "pause", "var(--blocked)"],
    ["a deploy check's held word", "checking", "check", "var(--blocked)"],
  ])("inks %s in a paused queue %s", (_what, word, paused, want) => {
    expect(inkOf(word, paused)).toEqual({ label: ORANGE, word: want });
  });

  it("inks nothing orange in a running queue", () => {
    expect(inkOf("testing", null).word).toBe("var(--blocked)");
  });
});
