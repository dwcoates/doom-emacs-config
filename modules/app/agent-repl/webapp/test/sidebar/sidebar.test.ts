// @vitest-environment jsdom
import { createSidebarNotices } from "../../src/sidebar/notices.js";
import { createFocusLeft, type FocusLeftSource } from "../../src/focus-left.js";
import { afterEach, beforeEach, describe, expect, it, onTestFinished, vi } from "vitest";
import { SELECTION_ANIMATIONS, SELECTION_NUMBER_RISE } from "../../src/sidebar/selection-fade.js";
import { create } from "@bufbuild/protobuf";
import { RosterPushSchema } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { WatchWorkspaceRosterResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_workspace_roster_pb";
import { GetMemoryOverviewResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_get_memory_overview_pb";
import { AgentRepl } from "../../../proto/gen/ts/agentrepl/v1/service_pb";
import { Code, ConnectError, createRouterTransport } from "@connectrpc/connect";
import { createAgentReplClient } from "../../src/rpc/client.js";
import { type AppContext } from "../../src/rpc/context.js";
import { testAppContext } from "../rpc/app-context.js";
import { UpdateSidebarViewResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_sidebar_view_pb";
import type { ServiceImpl } from "@connectrpc/connect";
import {
  PREFS_KEY,
  drawRailHead,
  mountSidebar as mountSidebarNow,
  mountWebhostSidebar as mountWebhostSidebarNow,
  retireStoredPrefs,
  type SidebarDeps,
  type WebhostSidebarDeps,
} from "../../src/sidebar/sidebar.js";
import { RosterVersionSchema, type RosterPush } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import type { RosterStreams } from "../../src/sidebar/roster-streams.js";
import type {
  ListMergedWorkspacesRequest,
  ListMergedWorkspacesResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_list_merged_workspaces_pb";
import { createRailSearch } from "../../src/sidebar/search.js";
import { createAppSwitcher } from "../../src/sidebar/threads.js";
import { createDropdowns } from "../../src/sidebar/dropdowns.js";
import { HOVER_CLOSE_GRACE_MS, HOVER_OPEN_DELAY_MS } from "../../src/sidebar/row-hover.js";
import { HOVER_SUSPENDED_CLASS } from "../../src/sidebar/transients.js";
import { captureLogRecords, forwardedRecord, forwardedRecords, type LogCapture } from "../log-capture.js";
import type { PhasedAnimation } from "../../src/sidebar/wall-phase.js";
import type { UnseenEnv } from "../../src/sidebar/unseen.js";
import { createPageSeen } from "../../src/page-seen.js";
import { createPresence, pagePresence } from "../../src/presence.js";
import { visibilityDoc } from "../visibility-doc.js";
import { fireResize } from "../resize-observer.js";
import {
  NOW,
  SINK,
  WORKSPACE,
  appContext,
  fakeTicker,
  fakeTimers,
  listMergedFrom,
  mergedBand,
  mergedGroup,
  mergedPageAnswer,
  mergedRowsOf,
  mergedSection,
  mergeQueueBand,
  mergingHead,
  pushOf,
  primaryPointer,
  queueGroup,
  waitingMerge,
  settleOwedDragClick,
  repoSection,
  roster,
  rosterStream,
  row,
} from "./harness.js";
import { frameQueue, type FrameQueue } from "../frame-queue.js";
import type { FailureSink } from "../../src/failure/sink.js";
import { recordingFailures } from "../failure-sink.js";
import { boxRect } from "../dom-rect.js";
import { MERGE_QUEUE_SUBJECT_CLASS } from "../../src/sidebar/merge-queue-view.js";
import { QUEUE_CURRENT_CLASS } from "../../src/sidebar/queue-selection.js";
import { MID_DEPLOY_CLASS } from "../../src/sidebar/mid-deploy.js";

/** A storage a test can inspect, and one that throws on every access. */
function memoryStorage(seed: Record<string, string> = {}): Storage {
  const map = new Map(Object.entries(seed));
  return {
    get length() {
      return map.size;
    },
    clear: () => map.clear(),
    getItem: (key) => map.get(key) ?? null,
    key: (index) => [...map.keys()][index] ?? null,
    removeItem: (key) => void map.delete(key),
    setItem: (key, value) => void map.set(key, value),
  };
}

function throwingStorage(): Storage {
  return {
    get length(): number {
      throw new Error("site data is disabled");
    },
    clear: () => {
      throw new Error("site data is disabled");
    },
    getItem: () => {
      throw new Error("site data is disabled");
    },
    key: () => {
      throw new Error("site data is disabled");
    },
    removeItem: () => {
      throw new Error("site data is disabled");
    },
    setItem: () => {
      throw new Error("site data is disabled");
    },
  };
}

function ctxFor(
  rosters = [roster()],
  impl: Partial<ServiceImpl<typeof AgentRepl>> = {},
  failures: FailureSink = SINK,
): AppContext {
  const transport = createRouterTransport(({ service }) => {
    service(AgentRepl, {
      updateSidebarView: () => create(UpdateSidebarViewResponseSchema, { result: { case: "success", value: {} } }),
      ...rosterStream(rosters),
      ...listMergedFrom(rosters.map((r) => r.recentlyMerged)),
      ...impl,
    });
  });
  return testAppContext({
    client: createAgentReplClient(transport),
    workspace: WORKSPACE,
    ticker: fakeTicker(NOW),
    failures,
    composerEnabled: false,
  });
}

/** Type QUERY into HOST's rail search. */
function search(host: HTMLElement, query: string): void {
  (host.querySelector("[data-search-toggle]") as HTMLElement).click();
  const input = host.querySelector("[data-search-input]") as HTMLInputElement;
  input.value = query;
  input.dispatchEvent(new Event("input"));
}

/** The rail's frames, where it draws each push; run by `settle`. */
let frames: FrameQueue;

beforeEach(() => {
  frames = frameQueue();
});

/** Mount the rail drawing on the suite's frames. */
function mountSidebar(host: HTMLElement, ctx: AppContext, deps: SidebarDeps = {}): ReturnType<typeof mountSidebarNow> {
  return mountSidebarNow(host, ctx, { frame: frames.frame, ...deps });
}

/** Mount the webhost's sidebar drawing on the suite's frames. */
function mountWebhostSidebar(
  host: HTMLElement,
  ctx: Parameters<typeof mountWebhostSidebarNow>[1],
  deps: WebhostSidebarDeps = {},
): ReturnType<typeof mountWebhostSidebarNow> {
  return mountWebhostSidebarNow(host, ctx, { frame: frames.frame, ...deps });
}

/** Let the stream deliver its pushes, and the rail draw them. */
async function settle(): Promise<void> {
  await new Promise((resolve) => globalThis.setTimeout(resolve, 0));
  frames.drain();
}

async function click(control: Element): Promise<void> {
  (control as HTMLElement).dispatchEvent(new MouseEvent("click", { bubbles: true }));
  await settle();
}

describe("the preferences a page stored before the view was the daemon's", () => {
  let capture: LogCapture;
  beforeEach(() => {
    capture = captureLogRecords("debug");
  });

  /** The levels of every forwarded record under OPERATION's prefix. */
  async function levels(prefix: string): Promise<Array<string | undefined>> {
    capture.logger.flush();
    await Promise.resolve();
    return capture.sent.filter((r) => r.operation.startsWith(prefix)).map((r) => r.level.case);
  }

  it("are dropped", () => {
    const storage = memoryStorage({ [PREFS_KEY]: JSON.stringify({ grouping: "task", folded: { merged: false } }) });
    retireStoredPrefs(storage);
    expect(storage.getItem(PREFS_KEY)).toBeNull();
  });

  it("are said to be superseded once, at INFO", async () => {
    retireStoredPrefs(memoryStorage({ [PREFS_KEY]: JSON.stringify({ expanded: { "ws-1": true } }) }));
    expect(await levels("sidebar.prefs.superseded")).toEqual(["info"]);
  });

  it("say nothing when there were none", async () => {
    retireStoredPrefs(memoryStorage());
    expect(await levels("sidebar.prefs")).toEqual([]);
  });

  it("cost nothing but a warning when the storage throws", async () => {
    retireStoredPrefs(throwingStorage());
    expect(await levels("sidebar.prefs.retire-failed")).toEqual(["warn"]);
  });

  it("cost nothing at all with no storage available", async () => {
    retireStoredPrefs(null);
    expect(await levels("sidebar.prefs")).toEqual([]);
  });

  it("never reach the view: a page with stored folds draws the daemon's", async () => {
    const host = document.createElement("nav");
    const queue = mergeQueueBand([queueGroup({ id: "repo-1", queue: { head: mergingHead("w1") } })], true);
    mountSidebar(host, ctxFor([roster({ mergeQueue: queue })]), {
      storage: memoryStorage({ [PREFS_KEY]: JSON.stringify({ grouping: "task", folded: { "merge-queue": false } }) }),
      timers: fakeTimers(),
    });
    await settle();
    expect(host.querySelector(".merge-queue-section")?.classList.contains("folded")).toBe(true);
  });

});

describe("the rail's Recently Merged groups and section", () => {
  /** The page's focus-left signal, fired by hand through its own writer. */
  function manualFocus(): FocusLeftSource {
    return createFocusLeft(window, createPresence(document, true));
  }

  const group = (host: HTMLElement): HTMLElement => host.querySelector<HTMLElement>(".merged-group")!;
  const heading = (host: HTMLElement): HTMLElement => group(host).querySelector<HTMLElement>(".merged-group-head")!;

  it.each([
    { name: "draws a group open when the rail mounts", clicks: 0, leave: false, want: false },
    { name: "folds it when its header is clicked", clicks: 1, leave: false, want: true },
    { name: "opens it again once the focus leaves the page", clicks: 1, leave: true, want: false },
  ])("$name", async ({ clicks, leave, want }) => {
    // Arrange
    const host = document.createElement("nav");
    document.body.replaceChildren(host);
    const focus = manualFocus();
    mountSidebar(host, ctxFor([roster({ shown: "recentlyMerged", merged: mergedSection([row({ id: "ws-9", closed: true })], false) })]), {
      timers: fakeTimers(),
      focusLeft: focus,
    });
    await settle();
    // Act
    for (let i = 0; i < clicks; i += 1) await click(heading(host));
    if (leave) focus.left("the page lost focus");
    // Assert
    expect(group(host).classList.contains("folded")).toBe(want);
  });
  it.each([
    { name: "keeps the Recently Merged section shown and unfolded once the focus leaves the page", leave: true },
    { name: "keeps the Recently Merged section shown and unfolded while the focus stays", leave: false },
  ])("$name", async ({ leave }) => {
    // Arrange
    const host = document.createElement("nav");
    document.body.replaceChildren(host);
    const focus = manualFocus();
    mountSidebar(host, ctxFor([roster({ shown: "recentlyMerged", merged: mergedSection([row({ id: "ws-9", closed: true })], false) })]), {
      timers: fakeTimers(),
      focusLeft: focus,
    });
    await settle();
    // Act
    if (leave) focus.left("the page lost focus");
    // Assert: NOTHING RETURNS THE RAIL TO OPEN, OR FOLDS IT, ON ITS OWN (A14).
    const section = host.querySelector(".sb-pane > .merged-section");
    expect([section !== null, section?.classList.contains("folded"), host.querySelector(".sb-pane > .open-section")]).toEqual([true, false, null]);
  });

});

/** The rail's header, with a search no test here types into. */
function railHead(): ReturnType<typeof drawRailHead> {
  return drawRailHead(createRailSearch(() => {}), createAppSwitcher(appContext(), createDropdowns()));
}

describe("the rail's header", () => {
  it("draws the search toggle immediately left of the title", () => {
    const head = railHead();
    const anchor = head.element.querySelector(".sb-title-anchor") as Element;
    expect(anchor.previousElementSibling?.hasAttribute("data-search-toggle")).toBe(true);
  });

  it("hangs the apps menu from the title's anchor, so it centers under the title", () => {
    const head = railHead();
    const anchor = head.element.querySelector(".sb-title-anchor") as Element;
    expect(Array.from(anchor.children, (c) => c.className)).toEqual(["sb-title", "sb-apps-menu"]);
  });

  it("draws the version last, right of the title", () => {
    const head = railHead();
    head.showVersion(create(RosterVersionSchema, { text: "0.129.0" }));
    const version = head.element.lastElementChild as HTMLElement;
    expect(version.className).toBe("sb-version");
    expect(version.previousElementSibling?.className).toBe("sb-title-anchor");
  });

  it("hides the version until the daemon states one", () => {
    const head = railHead();
    const version = head.element.querySelector(".sb-version") as HTMLElement;
    expect(version.hidden).toBe(true);
    expect(version.textContent).toBe("");
  });

  it("states the version's text verbatim", () => {
    const head = railHead();
    head.showVersion(create(RosterVersionSchema, { text: "0.129.0" }));
    const version = head.element.querySelector(".sb-version") as HTMLElement;
    expect(version.hidden).toBe(false);
    expect(version.textContent).toBe("0.129.0");
  });

  it("hides a version the daemon withdrew", () => {
    const head = railHead();
    head.showVersion(create(RosterVersionSchema, { text: "0.129.0" }));
    head.showVersion(undefined);
    const version = head.element.querySelector(".sb-version") as HTMLElement;
    expect(version.hidden).toBe(true);
    expect(version.textContent).toBe("");
  });
});

describe("mounting the rail: the head's version", () => {
  it("draws the version each drawn roster states", async () => {
    const host = document.createElement("nav");
    mountSidebar(host, ctxFor([roster({ version: "0.129.0" })]), { timers: fakeTimers() });
    await settle();
    expect(host.querySelector(".sb-head .sb-version")?.textContent).toBe("0.129.0");
  });

  it("follows the newest roster's version", async () => {
    const host = document.createElement("nav");
    mountSidebar(host, ctxFor([roster({ version: "0.129.0" }), roster({ version: "0.130.0" })]), { timers: fakeTimers() });
    await settle();
    expect(host.querySelector(".sb-head .sb-version")?.textContent).toBe("0.130.0");
  });

  it("draws no version for a roster that states none", async () => {
    const host = document.createElement("nav");
    mountSidebar(host, ctxFor([roster()]), { timers: fakeTimers() });
    await settle();
    expect((host.querySelector(".sb-head .sb-version") as HTMLElement).hidden).toBe(true);
  });
});

describe("mounting the rail: the view is the daemon's", () => {
  it("draws two pages fed the same pushes identically", async () => {
    const pushes = [
      roster({
        repos: [repoSection({ id: "repo-1", collapsed: true, rows: [row({ id: "ws-1" })] })],
        merged: mergedSection([row({ id: "ws-9" })], false),
      }),
    ];
    const one = document.createElement("nav");
    const two = document.createElement("nav");
    mountSidebar(one, ctxFor(pushes), { timers: fakeTimers() });
    mountSidebar(two, ctxFor(pushes), { timers: fakeTimers() });
    await settle();
    expect(one.innerHTML).toBe(two.innerHTML);
  });

  it("draws in one page a fold another page asked for, once the push carries it", async () => {
    const host = document.createElement("nav");
    const band = (collapsed: boolean) => mergeQueueBand([queueGroup({ id: "repo-1", queue: { head: mergingHead("w1") } })], collapsed);
    mountSidebar(host, ctxFor([roster({ mergeQueue: band(true) }), roster({ mergeQueue: band(false) })]), { timers: fakeTimers() });
    await settle();
    expect(host.querySelector(".merge-queue-section")?.classList.contains("folded")).toBe(false);
  });

});

describe("mounting the rail: the search", () => {
  /** Open HOST's search and type QUERY into it. */
  const pushes = (): RosterStreams[] => [
    roster({
      repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1", name: "alpha" }), row({ id: "ws-2", name: "beta" })] })],
    }),
  ];

  it("hangs the bar between the head and the scroller, so it overlaps the rows", () => {
    const host = document.createElement("nav");
    mountSidebar(host, ctxFor([]), { storage: null, timers: fakeTimers() });
    expect([...host.children].map((el) => el.className)).toEqual(["sb-head", "sb-search", "sb-arrange-status", "sb-scroll", "sb-arrange-layer"]);
  });

  it("narrows the drawn rows as the query is typed", async () => {
    const host = document.createElement("nav");
    mountSidebar(host, ctxFor(pushes()), { storage: null, timers: fakeTimers() });
    await settle();
    search(host, "bet");
    expect(host.querySelector("[data-roster-row='ws-1']")?.classList.contains("sb-search-miss")).toBe(true);
  });

  it("narrows a roster pushed after the query was typed", async () => {
    const host = document.createElement("nav");
    mountSidebar(host, ctxFor(pushes()), { storage: null, timers: fakeTimers() });
    search(host, "bet");
    await settle();
    expect(host.querySelector("[data-roster-row='ws-1']")?.classList.contains("sb-search-miss")).toBe(true);
  });

  it("logs what each query kept and hid", async () => {
    const capture = captureLogRecords("debug");
    const host = document.createElement("nav");
    mountSidebar(host, ctxFor(pushes()), { storage: null, timers: fakeTimers() });
    await settle();
    search(host, "bet");
    const record = await forwardedRecord(capture, "sidebar.search");
    expect(record.context).toMatchObject({ query: "bet", kept: 1, missed: 1 });
  });
});

describe("mounting the rail: the Recently Merged fit", () => {
  it("watches the rail's scroller, so a resize re-fits the band", async () => {
    // Arrange
    const host = document.createElement("nav");
    mountSidebar(host, ctxFor([roster({ merged: mergedSection([row({ id: "ws-9" })], false) })]), {
      timers: fakeTimers(),
    });
    await settle();
    // Act / Assert — fireResize throws when nothing observes the element.
    expect(() => fireResize(host.querySelector(".sb-scroll") as Element)).not.toThrow();
  });

});

/** An endless loop of DURATION milliseconds, at no phase until sought. */
function loopAnimation(duration: number): PhasedAnimation {
  return {
    currentTime: null,
    effect: { getTiming: () => ({ duration, iterations: Infinity, delay: 0, direction: "normal" }) },
  };
}

describe("mounting the rail: its looping animations", () => {
  it("seeks the drawn rail's loops to the wall clock after every draw", async () => {
    // Arrange: each draw makes a fresh dot, whose animation starts at 0%, and
    // a frame per push draws each push on its own.
    const drawn: PhasedAnimation[] = [];
    const host = document.createElement("nav");

    // Act
    mountSidebar(host, ctxFor([roster({ current: "ws-other" }), roster({ current: WORKSPACE.id })]), {
      storage: null,
      timers: fakeTimers(),
      frame: (callback) => callback(),
      wallPhase: {
        animations: () => {
          const dot = loopAnimation(1300);
          drawn.push(dot);
          return [dot];
        },
        now: () => 2900,
      },
    });
    await settle();

    // Assert
    expect(drawn.map((dot) => dot.currentTime)).toEqual([300, 300]);
  });

  it("puts two workspaces' pages at one phase at the same instant", async () => {
    // Arrange: one webview per workspace, each drawing its own dot.
    const one = loopAnimation(1300);
    const two = loopAnimation(1300);
    const mount = (dot: PhasedAnimation): void => {
      mountSidebar(document.createElement("nav"), ctxFor([roster()]), {
        storage: null,
        timers: fakeTimers(),
        wallPhase: { animations: () => [dot], now: () => NOW },
      });
    };

    // Act
    mount(one);
    mount(two);
    await settle();

    // Assert
    expect(one.currentTime).toBe(two.currentTime);
  });

  it("stops re-seeking on a page shown again once disposed", async () => {
    // Arrange
    const frames = frameQueue();
    const handle = mountSidebar(document.createElement("nav"), ctxFor([]), {
      storage: null,
      timers: fakeTimers(),
      wallPhase: { animations: () => [], now: () => NOW, frame: frames.frame },
    });

    // Act
    handle?.dispose();
    document.dispatchEvent(new Event("visibilitychange"));

    // Assert
    expect(frames.pending()).toBe(0);
  });
});

describe("mounting the rail: a switch to this workspace", () => {
  it("tells the feed when current moves to this page's workspace", async () => {
    // Arrange
    let selected = 0;
    const host = document.createElement("nav");
    // Act
    mountSidebar(host, ctxFor([roster({ current: "ws-other" }), roster({ current: WORKSPACE.id })]), {
      storage: null,
      timers: fakeTimers(),
      workspaceSelected: () => {
        selected += 1;
      },
    });
    await settle();
    // Assert
    expect(selected).toBe(1);
  });

  it("tells the feed nothing when current only restates this workspace", async () => {
    // Arrange
    let selected = 0;
    const host = document.createElement("nav");
    // Act
    mountSidebar(host, ctxFor([roster({ current: WORKSPACE.id }), roster({ current: WORKSPACE.id })]), {
      storage: null,
      timers: fakeTimers(),
      workspaceSelected: () => {
        selected += 1;
      },
    });
    await settle();
    // Assert
    expect(selected).toBe(0);
  });

  it("treats a reopened run's first push as a baseline", async () => {
    // Arrange: one run says another workspace is current and ends; the next
    // run's first push names this one, which restates rather than switches.
    let selected = 0;
    let run = 0;
    const transport = createRouterTransport(({ service }) => {
      service(AgentRepl, {
        watchWorkspaceRoster: async function* () {
          run += 1;
          yield create(WatchWorkspaceRosterResponseSchema, {
            push: { case: "streams", value: pushOf(roster({ current: run === 1 ? "ws-other" : WORKSPACE.id })) },
          });
          if (run === 1) return;
          await new Promise<never>(() => undefined);
        },
      });
    });
    const ctx = testAppContext({
      client: createAgentReplClient(transport),
      workspace: WORKSPACE,
      ticker: fakeTicker(NOW),
      failures: SINK,
      composerEnabled: false,
    });
    vi.useFakeTimers();
    try {
      const host = document.createElement("nav");
      mountSidebar(host, ctx, {
        storage: null,
        timers: fakeTimers(),
        workspaceSelected: () => {
          selected += 1;
        },
      });
      // Act
      await vi.runAllTimersAsync();
    } finally {
      vi.useRealTimers();
    }
    // Assert
    expect([run >= 2, selected]).toEqual([true, 0]);
  });
});

describe("mounting the rail", () => {
  it("ships hidden until the daemon pushes a roster", () => {
    const host = document.createElement("nav");
    host.hidden = true;
    mountSidebar(host, ctxFor([]), { storage: null, timers: fakeTimers() });
    expect(host.hidden).toBe(true);
  });

  it("reveals itself on the first push", async () => {
    const host = document.createElement("nav");
    host.hidden = true;
    mountSidebar(host, ctxFor(), { storage: null, timers: fakeTimers() });
    await settle();
    expect(host.hidden).toBe(false);
  });

  it("draws the roster whole", async () => {
    const host = document.createElement("nav");
    mountSidebar(
      host,
      ctxFor([roster({ repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })] })]),
      { storage: null, timers: fakeTimers() },
    );
    await settle();
    expect(host.querySelector("[data-roster-row='ws-1']")).not.toBeNull();
  });

  it("replaces the previous drawing rather than accumulating rows", async () => {
    const host = document.createElement("nav");
    mountSidebar(
      host,
      ctxFor([
        roster({ repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })] }),
        roster({ repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-2" })] })] }),
      ]),
      { storage: null, timers: fakeTimers() },
    );
    await settle();
    expect([
      host.querySelector("[data-roster-row='ws-1']"),
      host.querySelector("[data-roster-row='ws-2']") === null,
    ]).toEqual([null, false]);
  });

  it("keeps a blink running across a re-push that keeps the marker", async () => {
    const host = document.createElement("nav");
    const timers = fakeTimers();
    mountSidebar(
      host,
      ctxFor([
        roster({
          repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1", attention: true })] })],
        }),
      ]),
      { storage: null, timers },
    );
    await settle();
    timers.run();
    expect(
      host.querySelector("[data-roster-row='ws-1'] .sb-attn")?.getAttribute("data-blink"),
    ).toBe("off");
  });

  it("mounts its header once, outside the redrawn body", async () => {
    const host = document.createElement("nav");
    mountSidebar(host, ctxFor([roster(), roster()]), { storage: null, timers: fakeTimers() });
    await settle();
    expect(host.querySelectorAll(".sb-head").length).toBe(1);
  });

  it("hides the rail again and empties it on dispose", async () => {
    const host = document.createElement("nav");
    const handle = mountSidebar(host, ctxFor(), { storage: null, timers: fakeTimers() });
    await settle();
    handle?.dispose();
    expect([host.hidden, host.childElementCount]).toEqual([true, 0]);
  });

  it("drops the ticker subscriptions its rows opened", async () => {
    const ticker = fakeTicker(NOW);
    const transport = createRouterTransport(({ service }) => {
      service(
        AgentRepl,
        rosterStream([
          roster({
            repos: [
              repoSection({
                id: "repo-1",
                rows: [
                  row({
                    id: "ws-1",
                    when: { case: "turnRunning", value: { startedAtMs: BigInt(NOW) } },
                  }),
                ],
              }),
            ],
          }),
        ]),
      );
    });
    const ctx = testAppContext({
      client: createAgentReplClient(transport),
      workspace: WORKSPACE,
      ticker,
      failures: SINK,
      composerEnabled: false,
    });
    const host = document.createElement("nav");
    const handle = mountSidebar(host, ctx, { storage: null, timers: fakeTimers() });
    await settle();
    handle?.dispose();
    expect(ticker.subscribers()).toBe(0);
  });

  it("opens the ONE global stream, with no workspace on it", async () => {
    let requests = 0;
    const transport = createRouterTransport(({ service }) => {
      service(AgentRepl, {
        watchWorkspaceRoster: async function* () {
          requests += 1;
          yield create(WatchWorkspaceRosterResponseSchema, { push: { case: "streams", value: pushOf(roster()) } });
          await new Promise<never>(() => undefined);
        },
      });
    });
    const ctx = testAppContext({
      client: createAgentReplClient(transport),
      workspace: WORKSPACE,
      ticker: fakeTicker(NOW),
      failures: SINK,
      composerEnabled: false,
    });
    mountSidebar(document.createElement("nav"), ctx, { storage: null, timers: fakeTimers() });
    await settle();
    expect(requests).toBe(1);
  });
});

describe("the roster stream's planned ending", () => {
  it("files no failure and reopens when the daemon ends the stream as planned", async () => {
    // ARRANGE: run 1 carries a roster, then the planned ending, then ends
    // cleanly; the reopened run 2 stands, as a live daemon's stream does.
    const failures = recordingFailures();
    let requests = 0;
    const transport = createRouterTransport(({ service }) => {
      service(AgentRepl, {
        watchWorkspaceRoster: async function* () {
          requests += 1;
          if (requests === 1) {
            yield create(WatchWorkspaceRosterResponseSchema, { push: { case: "streams", value: pushOf(roster()) } });
            yield create(WatchWorkspaceRosterResponseSchema, { push: { case: "ending", value: {} } });
            return;
          }
          await new Promise<never>(() => undefined);
        },
      });
    });
    const ctx = testAppContext({
      client: createAgentReplClient(transport),
      workspace: WORKSPACE,
      ticker: fakeTicker(NOW),
      failures,
      composerEnabled: false,
    });
    // ACT
    const handle = mountSidebar(document.createElement("nav"), ctx, { storage: null, timers: fakeTimers() });
    await settle();
    handle?.dispose();
    // ASSERT
    expect({ reported: failures.cases, requests }).toEqual({ reported: [], requests: 2 });
  });
});

/** Workspace ID's row box in HOST's repository sections. */
const rowOf = (host: HTMLElement, id: string): HTMLElement =>
  host.querySelector(`.sb-pane [data-roster-row='${id}']`) as HTMLElement;

/** Open ID's detail popover the way the keyboard does, at once. */
const openDetail = (host: HTMLElement, id: string): void => {
  (rowOf(host, id).querySelector(":scope > .row") as HTMLElement).dispatchEvent(
    new FocusEvent("focusin", { bubbles: true }),
  );
};

describe("a click in the rail closes its open dropdowns", () => {
  const mounted: Array<{ dispose(): void }> = [];
  const hosts: HTMLElement[] = [];
  afterEach(() => {
    for (const handle of mounted.splice(0)) handle.dispose();
    for (const host of hosts.splice(0)) host.remove();
  });

  /** A rail with two rows in a repository section, in the document. */
  async function mountRail(): Promise<HTMLElement> {
    const host = document.createElement("nav");
    document.body.appendChild(host);
    hosts.push(host);
    mounted.push(
      mountSidebar(
        host,
        ctxFor([
          roster({
            repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" }), row({ id: "ws-2" })] })],
          }),
        ]),
        { timers: fakeTimers() },
      ),
    );
    await settle();
    return host;
  }

  const rowMenu = (host: HTMLElement, id: string): HTMLElement =>
    rowOf(host, id).querySelector(":scope > .sb-menu") as HTMLElement;
  const emptySpace = (host: HTMLElement): HTMLElement => host.querySelector(".sb-head") as HTMLElement;


  it("closes a row's menu on a click in empty space", async () => {
    const host = await mountRail();
    await click(rowOf(host, "ws-1").querySelector(".sb-more") as Element);
    await click(emptySpace(host));
    expect(rowMenu(host, "ws-1").hidden).toBe(true);
  });

  it("closes a row's detail popover on a click in empty space", async () => {
    const host = await mountRail();
    openDetail(host, "ws-1");
    await click(emptySpace(host));
    expect(rowOf(host, "ws-1").classList.contains("open")).toBe(false);
  });

  it("keeps a row's menu open on a click inside it", async () => {
    const host = await mountRail();
    await click(rowOf(host, "ws-1").querySelector(".sb-more") as Element);
    await click(rowMenu(host, "ws-1"));
    expect(rowMenu(host, "ws-1").hidden).toBe(false);
  });

  it("keeps a row's detail popover open on a click inside it", async () => {
    const host = await mountRail();
    openDetail(host, "ws-1");
    await click(rowOf(host, "ws-1").querySelector(":scope > .detail") as Element);
    expect(rowOf(host, "ws-1").classList.contains("open")).toBe(true);
  });

  it("swaps one row's menu for another's when the other opener is clicked", async () => {
    const host = await mountRail();
    await click(rowOf(host, "ws-1").querySelector(".sb-more") as Element);
    await click(rowOf(host, "ws-2").querySelector(".sb-more") as Element);
    expect([rowMenu(host, "ws-1").hidden, rowMenu(host, "ws-2").hidden]).toEqual([true, false]);
  });

  it("closes a row's detail popover when a menu opens", async () => {
    const host = await mountRail();
    openDetail(host, "ws-1");
    await click(rowOf(host, "ws-2").querySelector(".sb-more") as Element);
    expect(rowOf(host, "ws-1").classList.contains("open")).toBe(false);
  });

  it("closes a menu with its own opener, as before", async () => {
    const host = await mountRail();
    const more = rowOf(host, "ws-1").querySelector(".sb-more") as Element;
    await click(more);
    await click(more);
    expect(rowMenu(host, "ws-1").hidden).toBe(true);
  });

  it("does nothing, and logs nothing, on a click with none open", async () => {
    const host = await mountRail();
    const capture = captureLogRecords("debug");
    await click(emptySpace(host));
    capture.logger.flush();
    await Promise.resolve();
    expect(capture.sent.filter((r) => r.operation.startsWith("sidebar.dropdowns"))).toEqual([]);
  });
});

describe("the page's own storage, when no storage was injected", () => {
  it("is where the retired preferences are dropped from", async () => {
    globalThis.localStorage.setItem(PREFS_KEY, JSON.stringify({ grouping: "task" }));
    const host = document.createElement("nav");
    mountSidebar(host, ctxFor(), { timers: fakeTimers() });
    await settle();
    expect(globalThis.localStorage.getItem(PREFS_KEY)).toBeNull();
  });
});

describe("a page whose storage cannot even be reached", () => {
  /** The real accessor, put back the moment the test that removed it ends. */
  const real = Object.getOwnPropertyDescriptor(globalThis, "localStorage");

  afterEach(() => {
    if (real === undefined) return;
    Object.defineProperty(globalThis, "localStorage", real);
  });

  it("still draws the rail", async () => {
    // Arrange: an embedding where touching `localStorage` throws outright.
    Object.defineProperty(globalThis, "localStorage", {
      configurable: true,
      get(): Storage {
        throw new Error("site data is disabled");
      },
    });
    const host = document.createElement("nav");
    // Act
    mountSidebar(host, ctxFor(), { timers: fakeTimers() });
    await settle();
    // Assert
    expect(host.hidden).toBe(false);
  });
});

describe("an open row's detail panel, placed by the rail", () => {
  // The panel is fixed-positioned, so where it lands is arithmetic over rects
  // jsdom reports as zeros; they are staged on the prototype exactly as the
  // topbar reveal suite stages its own.
  let original: typeof Element.prototype.getBoundingClientRect;
  const rects = new Map<Element, DOMRect>();

  const rect = boxRect;

  beforeEach(() => {
    rects.clear();
    // eslint-disable-next-line @typescript-eslint/unbound-method -- reassigned in afterEach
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

  /**
   * Mount a rail holding one row with its detail open, and stage its rects.
   *
   * The host is put IN the document, because a captured `scroll` reaches the
   * window only by propagating down to a target the window can see — which is
   * where the real rail always is.
   */
  async function mountExpanded(host: HTMLElement, lineRect: DOMRect): Promise<HTMLElement> {
    document.body.appendChild(host);
    hosts.push(host);
    const handle = mountSidebar(
      host,
      ctxFor([roster({ repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })] })]),
      { timers: fakeTimers() },
    );
    mounted.push(handle);
    await settle();
    const ws = host.querySelector("[data-roster-row='ws-1']") as HTMLElement;
    // Opened by keyboard focus.
    (ws.querySelector(":scope > .row") as HTMLElement).dispatchEvent(new FocusEvent("focusin", { bubbles: true }));
    rects.set(ws.querySelector(":scope > .row") as Element, lineRect);
    rects.set(
      ws.querySelector(":scope > .detail") as Element,
      rect({ left: 0, top: 0, width: 320, height: 90 }),
    );
    return ws;
  }

  const mounted: Array<{ dispose(): void }> = [];
  const hosts: HTMLElement[] = [];
  afterEach(() => {
    for (const handle of mounted.splice(0)) handle.dispose();
    for (const host of hosts.splice(0)) host.remove();
  });

  it("is placed by the draw, so a remembered expansion is not left at the window's origin", async () => {
    // ARRANGE: the rects are staged AFTER the first draw, so the draw's own
    // placement read zeros; the next push is what has real geometry to read.
    const host = document.createElement("nav");
    const ws = await mountExpanded(host, rect({ left: 8, top: 120, width: 190, height: 24 }));
    // ACT
    window.dispatchEvent(new Event("resize"));
    // ASSERT: on the row's own line.
    expect((ws.querySelector(":scope > .detail") as HTMLElement).style.top).toBe("120px");
  });

  it("follows the row when a scroller moves it, because a fixed panel does not", async () => {
    // ARRANGE
    const host = document.createElement("nav");
    const ws = await mountExpanded(host, rect({ left: 8, top: 120, width: 190, height: 24 }));
    window.dispatchEvent(new Event("resize"));
    // ACT: the rail scrolls the row up, and the scroll is captured at window.
    rects.set(
      ws.querySelector(":scope > .row") as Element,
      rect({ left: 8, top: 60, width: 190, height: 24 }),
    );
    (host.querySelector(".sb-scroll") as HTMLElement).dispatchEvent(
      new Event("scroll", { bubbles: false }),
    );
    // ASSERT
    expect((ws.querySelector(":scope > .detail") as HTMLElement).style.top).toBe("60px");
  });

  it("stops being placed once the rail is disposed", async () => {
    // ARRANGE
    const host = document.createElement("nav");
    const ws = await mountExpanded(host, rect({ left: 8, top: 120, width: 190, height: 24 }));
    const detail = ws.querySelector(":scope > .detail") as HTMLElement;
    window.dispatchEvent(new Event("resize"));
    // ACT
    for (const handle of mounted.splice(0)) handle.dispose();
    rects.set(
      ws.querySelector(":scope > .row") as Element,
      rect({ left: 8, top: 300, width: 190, height: 24 }),
    );
    window.dispatchEvent(new Event("resize"));
    // ASSERT: the panel the disposed rail drew is nobody's to move any more.
    expect(detail.style.top).toBe("120px");
  });
});

/** An unseen-gate environment whose visibility the test sets and changes. */
function unseenDoc(initial: DocumentVisibilityState): { env: UnseenEnv; show(): void } {
  const v = visibilityDoc(initial);
  return {
    env: { seen: createPageSeen(WORKSPACE.id, createPresence(v.doc, false)), now: () => 0 },
    show: () => v.set("visible"),
  };
}

describe("mounting the rail: a page no one can see", () => {
  it("leaves the rail undrawn while hidden and another workspace is current", async () => {
    // Arrange
    const host = document.createElement("nav");
    const unseen = unseenDoc("hidden");

    // Act
    mountSidebar(
      host,
      ctxFor([roster({ current: "ws-other", repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })] })]),
      { storage: null, timers: fakeTimers(), unseen: unseen.env },
    );
    await settle();

    // Assert
    expect(host.querySelector("[data-roster-row='ws-1']")).toBeNull();
  });

  it("draws the newest roster it held once the page turns visible", async () => {
    // Arrange
    const host = document.createElement("nav");
    const unseen = unseenDoc("hidden");
    mountSidebar(
      host,
      ctxFor([
        roster({ current: "ws-other", repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })] }),
        roster({ current: "ws-other", repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-2" })] })] }),
      ]),
      { storage: null, timers: fakeTimers(), unseen: unseen.env },
    );
    await settle();

    // Act
    unseen.show();
    await settle();

    // Assert
    expect([
      host.querySelector("[data-roster-row='ws-1']"),
      host.querySelector("[data-roster-row='ws-2']") === null,
    ]).toEqual([null, false]);
  });

  it("still returns the feed to its tail on the first switch of a page hidden since its first push", async () => {
    // Arrange
    const host = document.createElement("nav");
    const unseen = unseenDoc("hidden");
    let arrived = 0;

    // Act
    mountSidebar(host, ctxFor([roster({ current: "ws-other" }), roster({ current: WORKSPACE.id })]), {
      storage: null,
      timers: fakeTimers(),
      unseen: unseen.env,
      workspaceSelected: () => {
        arrived += 1;
      },
    });
    await settle();

    // Assert
    expect(arrived).toBe(1);
  });
});

/** A roster stream the test pushes into, one roster at a time. */
function pushedRosters(): { impl: Partial<ServiceImpl<typeof AgentRepl>>; push(roster: RosterStreams | RosterPush): void } {
  const queue: Array<RosterStreams | RosterPush> = [];
  let wake: (() => void) | null = null;
  return {
    impl: {
      watchWorkspaceRoster: async function* () {
        for (;;) {
          const next = queue.shift();
          if (next === undefined) {
            await new Promise<void>((resolve) => {
              wake = resolve;
            });
            continue;
          }
          yield create(WatchWorkspaceRosterResponseSchema, { push: { case: "streams", value: "$typeName" in next ? next : pushOf(next) } });
        }
      },
    },
    push(roster) {
      queue.push(roster);
      wake?.();
      wake = null;
    },
  };
}

/** The ids of HOST's highlighted rows. */
function highlighted(host: HTMLElement): string[] {
  return [...host.querySelectorAll("[data-roster-row].current")].map((el) => el.getAttribute("data-roster-row") ?? "");
}

/** A roster of rows ws-1 and ws-2, CURRENT the one the daemon names current. */
function twoRows(current: string): RosterStreams {
  return roster({
    current,
    repos: [
      repoSection({
        id: "repo-1",
        rows: [row({ id: "ws-1", current: current === "ws-1" }), row({ id: "ws-2", current: current === "ws-2" })],
      }),
    ],
  });
}

describe("the webhost's version tint", () => {
  it("tints the version by the notices it is handed", async () => {
    // Arrange
    const host = document.createElement("nav");
    const notices = createSidebarNotices();
    notices.record("warn", JSON.stringify({ timestamp: "t", operation: "op", message: "careful" }));

    // Act
    mountWebhostSidebar(host, ctxFor([twoRows("ws-1")]), {
      storage: null,
      timers: fakeTimers(),
      notices,
    });
    await settle();

    // Assert
    expect(host.querySelector(".sb-version")?.classList.contains("notices-warn")).toBe(true);
  });

  it("leaves the version untinted without notices", async () => {
    // Arrange
    const host = document.createElement("nav");

    // Act
    mountWebhostSidebar(host, ctxFor([twoRows("ws-1")]), { storage: null, timers: fakeTimers() });
    await settle();

    // Assert
    expect([...(host.querySelector(".sb-version")?.classList ?? [])].some((c) => c.startsWith("notices-"))).toBe(false);
  });
});

describe("the rail's version popup", () => {
  /** The page's focus-left signal, fired by hand through its own writer. */
  function manualFocus(): FocusLeftSource {
    return createFocusLeft(window, createPresence(document, true));
  }

  const memoryPanel = (host: HTMLElement): HTMLElement => host.querySelector<HTMLElement>(".detail.sb-memory")!;
  const version = (host: HTMLElement): HTMLElement => host.querySelector<HTMLElement>(".sb-version")!;

  /** A webhost rail mounted with its version popup opened by a click. */
  async function opened(): Promise<{ host: HTMLElement; focus: FocusLeftSource }> {
    const host = document.createElement("nav");
    document.body.replaceChildren(host);
    const focus = manualFocus();
    mountWebhostSidebar(
      host,
      ctxFor([twoRows("ws-1")], {
        getMemoryOverview: () =>
          create(GetMemoryOverviewResponseSchema, { result: { case: "success", value: { outcome: { case: "notYetMeasured", value: {} } } } }),
      }),
      { storage: null, timers: fakeTimers(), focusLeft: focus },
    );
    await settle();
    await click(version(host));
    return { host, focus };
  }

  it("opens on a click on the version", async () => {
    // Act
    const { host } = await opened();

    // Assert
    expect(memoryPanel(host).classList.contains("open")).toBe(true);
  });

  it("stays open for a click inside it", async () => {
    // Arrange
    const { host } = await opened();

    // Act
    await click(memoryPanel(host));

    // Assert
    expect(memoryPanel(host).classList.contains("open")).toBe(true);
  });

  it("closes on a click elsewhere in the rail", async () => {
    // Arrange
    const { host } = await opened();

    // Act
    await click(host);

    // Assert
    expect(memoryPanel(host).classList.contains("open")).toBe(false);
  });

  it("closes once the focus leaves the page, as a click in the feed or the composer takes it", async () => {
    // Arrange
    const { host, focus } = await opened();

    // Act
    focus.left("the page lost focus");

    // Assert
    expect(memoryPanel(host).classList.contains("open")).toBe(false);
  });
});

describe("the webhost's paint of a select's selection", () => {
  it("records the switch's sidebar latency once the drawn selection has painted", async () => {
    // Arrange
    const host = document.createElement("nav");
    const pushed = twoRows("ws-2");
    const pushedCurrent = pushed.workspaces.current;
    if (pushedCurrent === undefined) throw new Error("the roster names no current workspace");
    pushedCurrent.selectionId = "sel-1";
    pushedCurrent.switchStartedAtMs = 1_700_000_000_000n;
    const recorded: Array<[string, number]> = [];

    // Act
    mountWebhostSidebar(host, ctxFor([pushed]), {
      storage: null,
      timers: fakeTimers(),
      wallNow: () => 1_700_000_000_090,
      recordLatency: (workspace, _kind, seconds) => void recorded.push([workspace.id, seconds]),
    });
    await settle();

    // Assert
    expect(recorded).toEqual([["ws-2", 0.09]]);
  });
});

describe("the webhost's page on screen leads the roster", () => {
  it("moves the highlight to the shown page's row at once", async () => {
    // Arrange
    const host = document.createElement("nav");
    const sidebar = mountWebhostSidebar(host, ctxFor([twoRows("ws-1")]), { storage: null, timers: fakeTimers() });
    await settle();

    // Act
    sidebar.markShown("ws-2");

    // Assert
    expect([highlighted(host), host.querySelector("[data-roster-row='ws-1']")?.hasAttribute("data-current")]).toEqual([
      ["ws-2"],
      false,
    ]);
  });

  it("rises the shown row's number and greys the left row's at once, in place", async () => {
    // Arrange
    const host = document.createElement("nav");
    const sidebar = mountWebhostSidebar(host, ctxFor([twoRows("ws-1")]), { storage: null, timers: fakeTimers() });
    await settle();

    // Act
    sidebar.markShown("ws-2");

    // Assert
    const animating = (id: string): string[] =>
      SELECTION_ANIMATIONS.map((a) => a.className).filter((c) =>
        host.querySelector(`[data-roster-row='${id}']`)?.classList.contains(c),
      );
    expect([animating("ws-1"), animating("ws-2")]).toEqual([[], [SELECTION_NUMBER_RISE.className]]);
  });

  it("rises the number of the row a push names current", async () => {
    // Arrange
    const host = document.createElement("nav");
    const stream = pushedRosters();
    mountWebhostSidebar(host, ctxFor([], stream.impl), { storage: null, timers: fakeTimers() });
    stream.push(twoRows("ws-1"));
    await settle();

    // Act
    stream.push(twoRows("ws-2"));
    await settle();

    // Assert
    expect(host.querySelector("[data-roster-row='ws-2']")?.classList.contains(SELECTION_NUMBER_RISE.className)).toBe(true);
  });

  it("keeps the highlight on the shown row through a push from before the daemon took the select", async () => {
    // Arrange
    const host = document.createElement("nav");
    const stream = pushedRosters();
    const sidebar = mountWebhostSidebar(host, ctxFor([], stream.impl), { storage: null, timers: fakeTimers() });
    stream.push(twoRows("ws-1"));
    await settle();
    sidebar.markShown("ws-2");

    // Act
    stream.push(twoRows("ws-1"));
    await settle();

    // Assert
    expect(highlighted(host)).toEqual(["ws-2"]);
  });

  it("follows the roster again once a push names the shown workspace current", async () => {
    // Arrange
    const host = document.createElement("nav");
    const stream = pushedRosters();
    const sidebar = mountWebhostSidebar(host, ctxFor([], stream.impl), { storage: null, timers: fakeTimers() });
    stream.push(twoRows("ws-1"));
    await settle();
    sidebar.markShown("ws-2");
    stream.push(twoRows("ws-2"));
    await settle();

    // Act
    stream.push(twoRows("ws-1"));
    await settle();

    // Assert
    expect(highlighted(host)).toEqual(["ws-1"]);
  });
});

describe("the selected workspace's merges in the Merge Queue", () => {
  /** Rows ws-1 and ws-2, CURRENT the one named current, and a queue whose head is ws-2's merge and whose line holds ws-1's. */
  function queued(current: string): RosterStreams {
    return {
      ...twoRows(current),
      mergeQueue: mergeQueueBand([
        queueGroup({ id: "repo-1", queue: { head: mergingHead("ws-2"), waiting: [waitingMerge("ws-1")] } }),
      ]),
    };
  }

  /** The workspaces whose queue lines are highlighted. */
  function queueHighlighted(host: HTMLElement): string[] {
    return [...host.querySelectorAll(`.${MERGE_QUEUE_SUBJECT_CLASS}.${QUEUE_CURRENT_CLASS}`)].map((el) => el.getAttribute("data-workspace") ?? "");
  }

  it("highlights the current workspace's merge when a push draws the queue", async () => {
    // Arrange
    const host = document.createElement("nav");
    // Act
    mountWebhostSidebar(host, ctxFor([queued("ws-1")]), { storage: null, timers: fakeTimers() });
    await settle();
    // Assert
    expect(queueHighlighted(host)).toEqual(["ws-1"]);
  });

  it("moves the queue's highlight with a push that changes only the selection", async () => {
    // Arrange
    const host = document.createElement("nav");
    const stream = pushedRosters();
    mountWebhostSidebar(host, ctxFor([], stream.impl), { storage: null, timers: fakeTimers() });
    stream.push(queued("ws-1"));
    await settle();
    // Act
    stream.push(queued("ws-2"));
    await settle();
    // Assert
    expect(queueHighlighted(host)).toEqual(["ws-2"]);
  });

  it("moves the queue's highlight to the page the webhost shows at once", async () => {
    // Arrange
    const host = document.createElement("nav");
    const sidebar = mountWebhostSidebar(host, ctxFor([queued("ws-1")]), { storage: null, timers: fakeTimers() });
    await settle();
    // Act
    sidebar.markShown("ws-2");
    // Assert
    expect(queueHighlighted(host)).toEqual(["ws-2"]);
  });
});

describe("mounting the webhost's sidebar", () => {
  afterEach(() => {
    // The page's own presence is shared by every test in the file: put it back.
    pagePresence().setShown(true);
  });

  it("draws every push: there is no page of its own to be unseen", async () => {
    // Arrange
    const host = document.createElement("nav");
    host.hidden = true;

    // Act
    mountWebhostSidebar(
      host,
      ctxFor([
        roster({ current: "ws-other", repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })] }),
        roster({ current: "ws-other", repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-2" })] })] }),
      ]),
      { storage: null, timers: fakeTimers() },
    );
    await settle();

    // Assert
    expect(host.querySelector("[data-roster-row='ws-2']")).not.toBeNull();
  });

  it("is told once, when the first push reveals it", async () => {
    // Arrange
    const host = document.createElement("nav");
    host.hidden = true;
    let revealed = 0;

    // Act
    mountWebhostSidebar(host, ctxFor([roster(), roster()]), {
      storage: null,
      timers: fakeTimers(),
      revealed: () => {
        revealed += 1;
      },
    });
    await settle();

    // Assert
    expect([revealed, host.hidden]).toEqual([1, false]);
  });
});

describe("the rail reports where the pointer is to the row hover gesture", () => {
  const mounted: Array<{ dispose(): void }> = [];
  afterEach(() => {
    for (const handle of mounted.splice(0)) handle.dispose();
    vi.useRealTimers();
  });

  /** Mount a rail of one row, with the pointer resting on its line, which opened the panel. */
  async function mountHovered(): Promise<{ host: HTMLElement; ws: HTMLElement }> {
    const host = document.createElement("div");
    mounted.push(
      mountSidebar(host, ctxFor([roster({ repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })] })]), {
        timers: fakeTimers(),
      }),
    );
    await settle();
    vi.useFakeTimers();
    const ws = host.querySelector(".sb-pane [data-roster-row='ws-1']") as HTMLElement;
    (ws.querySelector(":scope > .row") as HTMLElement).dispatchEvent(new MouseEvent("mouseenter"));
    vi.advanceTimersByTime(HOVER_OPEN_DELAY_MS);
    return { host, ws };
  }

  it("closes the panel when the pointer leaves the rail without the line seeing it go", async () => {
    // ARRANGE
    const { host, ws } = await mountHovered();
    // ACT
    host.dispatchEvent(new MouseEvent("mouseleave"));
    vi.advanceTimersByTime(HOVER_CLOSE_GRACE_MS);
    // ASSERT
    expect(ws.classList.contains("open")).toBe(false);
  });

  it("closes the panel when the pointer moves elsewhere in the rail without the line seeing it go", async () => {
    // ARRANGE
    const { host, ws } = await mountHovered();
    // ACT
    (host.querySelector(".sb-head") as HTMLElement).dispatchEvent(new MouseEvent("mousemove", { bubbles: true }));
    vi.advanceTimersByTime(HOVER_CLOSE_GRACE_MS);
    // ASSERT
    expect(ws.classList.contains("open")).toBe(false);
  });

  it("keeps the panel open while the pointer moves over the line", async () => {
    // ARRANGE
    const { ws } = await mountHovered();
    // ACT
    (ws.querySelector(":scope > .row > [data-when]") as HTMLElement).dispatchEvent(
      new MouseEvent("mousemove", { bubbles: true }),
    );
    vi.advanceTimersByTime(HOVER_CLOSE_GRACE_MS * 10);
    // ASSERT
    expect(ws.classList.contains("open")).toBe(true);
  });
});

// A PAUSED QUEUE ON THE LIVE RAIL (owner ruling, 2026-10-14): each roster
// push is drawn as it stands, so the pause inks a repository's merges amber and
// the resume brings them back with no reload.
describe("the rail under a paused merge queue", () => {
  /** A roster whose repo-1 merges ws-1 and whose repo-2 merges ws-2; PAUSED names the paused repositories. */
  function mergingRoster(paused: ReadonlySet<string>) {
    return roster({
      repos: [
        repoSection({
          id: "repo-1",
          rows: [row({ id: "ws-1", status: { case: "merging", value: {} }, mergePaused: paused.has("repo-1") })],
        }),
        repoSection({
          id: "repo-2",
          rows: [row({ id: "ws-2", status: { case: "merging", value: {} }, mergePaused: paused.has("repo-2") })],
        }),
      ],
    });
  }
  const markOf = (host: Element, id: string): Element | null => host.querySelector(`[data-roster-row='${id}'] .st`);
  const nameOf = (host: Element, id: string): Element | null => host.querySelector(`[data-roster-row='${id}'] .name`);

  it("inks amber the paused repository's merge once the pause is pushed", async () => {
    const host = document.createElement("nav");
    mountSidebar(host, ctxFor([mergingRoster(new Set()), mergingRoster(new Set(["repo-1"]))]), { timers: fakeTimers() });
    await settle();
    expect([markOf(host, "ws-1")?.classList.contains("ink-amber"), nameOf(host, "ws-1")?.classList.contains("breathes")]).toEqual([
      true,
      false,
    ]);
  });

  it("leaves the other repository's merge purple and breathing", async () => {
    const host = document.createElement("nav");
    mountSidebar(host, ctxFor([mergingRoster(new Set(["repo-1"]))]), { timers: fakeTimers() });
    await settle();
    expect([markOf(host, "ws-2")?.classList.contains("ink-amber"), nameOf(host, "ws-2")?.classList.contains("breathes")]).toEqual([
      false,
      true,
    ]);
  });

  it("brings the merge back once the resume is pushed", async () => {
    const host = document.createElement("nav");
    mountSidebar(host, ctxFor([mergingRoster(new Set(["repo-1"])), mergingRoster(new Set())]), { timers: fakeTimers() });
    await settle();
    expect([markOf(host, "ws-1")?.classList.contains("ink-amber"), nameOf(host, "ws-1")?.classList.contains("breathes")]).toEqual([
      false,
      true,
    ]);
  });
});

describe("mounting the rail: one draw per frame", () => {
  /** Mount on a two-push stream, counting the rail's draws. */
  async function mountCounting(host: HTMLElement, deps: SidebarDeps = {}): Promise<{ draws: () => number; handle: ReturnType<typeof mountSidebarNow> }> {
    let draws = 0;
    const handle = mountSidebar(
      host,
      ctxFor([
        roster({ current: "ws-other", repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })] }),
        roster({ current: "ws-other", repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-2" })] })] }),
      ]),
      {
        storage: null,
        timers: fakeTimers(),
        wallPhase: {
          animations: () => {
            draws += 1;
            return [];
          },
          now: () => NOW,
        },
        ...deps,
      },
    );
    await new Promise((resolve) => globalThis.setTimeout(resolve, 0));
    return { draws: () => draws, handle };
  }

  it("draws nothing before the frame", async () => {
    // Arrange
    const host = document.createElement("nav");

    // Act
    const { draws } = await mountCounting(host);

    // Assert
    expect([draws(), host.querySelector("[data-roster-row]")]).toEqual([0, null]);
  });

  it("draws a burst of pushes once, at the frame", async () => {
    // Arrange
    const host = document.createElement("nav");
    const { draws } = await mountCounting(host);

    // Act
    frames.drain();

    // Assert
    expect(draws()).toBe(1);
  });

  it("draws the newest push of the burst", async () => {
    // Arrange
    const host = document.createElement("nav");
    await mountCounting(host);

    // Act
    frames.drain();

    // Assert
    expect([
      host.querySelector("[data-roster-row='ws-1']"),
      host.querySelector("[data-roster-row='ws-2']") === null,
    ]).toEqual([null, false]);
  });

  it("asks for one frame for the whole burst", async () => {
    // Act
    await mountCounting(document.createElement("nav"));

    // Assert
    expect(frames.asked()).toBe(1);
  });

  it("draws nothing at a frame that comes after the rail is disposed", async () => {
    // Arrange
    const host = document.createElement("nav");
    const { draws, handle } = await mountCounting(host);

    // Act
    handle?.dispose();
    frames.drain();

    // Assert
    expect([draws(), host.querySelector("[data-roster-row]")]).toEqual([0, null]);
  });
});

describe("mounting the rail: a push that changes nothing draws nothing", () => {
  /** The rail on pushed rosters, counting its after-draw passes, its draw records captured. */
  async function mountPushed(): Promise<{ passes: () => number; push: (next: RosterStreams) => Promise<void>; capture: LogCapture }> {
    const capture = captureLogRecords("debug");
    const stream = pushedRosters();
    let passes = 0;
    const handle = mountSidebar(document.createElement("nav"), ctxFor([], stream.impl), {
      storage: null,
      timers: fakeTimers(),
      drawTiming: { now: () => 0, frame: frames.frame },
      wallPhase: {
        animations: () => {
          passes += 1;
          return [];
        },
        now: () => NOW,
      },
    });
    onTestFinished(() => handle?.dispose());
    const push = async (next: RosterStreams): Promise<void> => {
      stream.push(next);
      await settle();
    };
    await push(twoRows("ws-1"));
    return { passes: () => passes, push, capture };
  }

  /** The draw records CAPTURE holds, each as its operation and the context named. */
  async function drawRecords(capture: LogCapture): Promise<Array<{ operation: string; context: Record<string, unknown> }>> {
    capture.logger.flush();
    await Promise.resolve();
    return capture.sent
      .filter((record) => record.operation === "sidebar.roster-draw" || record.operation === "sidebar.roster-draw-skipped")
      .map((record) => ({ operation: record.operation, context: record.context ?? {} }));
  }

  it("runs no after-draw pass for a push that restates the roster drawn", async () => {
    // Arrange
    const { passes, push } = await mountPushed();
    const before = passes();

    // Act
    await push(twoRows("ws-1"));

    // Assert
    expect(passes()).toBe(before);
  });

  it("records the skipped draw with its cause", async () => {
    // Arrange
    const { push, capture } = await mountPushed();
    await drawRecords(capture);
    capture.sent.length = 0;

    // Act
    await push(twoRows("ws-1"));

    // Assert
    expect(await drawRecords(capture)).toEqual([
      { operation: "sidebar.roster-draw-skipped", context: expect.objectContaining({ pushes: 1, local_causes: [] }) as unknown },
    ]);
  });

  it("writes a draw's record at the rail's own frame when it is given no draw timing", async () => {
    // Arrange: the page's animation frame counts every callback handed to it.
    const capture = captureLogRecords("debug");
    let pageFrames = 0;
    vi.stubGlobal("requestAnimationFrame", () => (pageFrames += 1));
    onTestFinished(() => void vi.unstubAllGlobals());
    const stream = pushedRosters();
    const handle = mountSidebarNow(document.createElement("nav"), ctxFor([], stream.impl), { frame: frames.frame, storage: null, timers: fakeTimers() });
    onTestFinished(() => handle?.dispose());

    // Act
    stream.push(twoRows("ws-1"));
    await settle();

    // Assert
    expect([(await drawRecords(capture)).map((record) => record.operation), pageFrames]).toEqual([["sidebar.roster-draw"], 0]);
  });

  it("draws a push that changed rows, naming its cause and the rows it drew", async () => {
    // Arrange
    const { passes, push, capture } = await mountPushed();
    const before = passes();
    await drawRecords(capture);
    capture.sent.length = 0;

    // Act
    await push(twoRows("ws-2"));

    // Assert
    expect([passes() - before, await drawRecords(capture)]).toEqual([
      1,
      [
        {
          operation: "sidebar.roster-draw",
          context: expect.objectContaining({
            pushes: 1,
            changed_streams: expect.arrayContaining(["workspaces"]) as unknown,
            rows_drawn: 2,
            sections_drawn: 0,
          }) as unknown,
        },
      ],
    ]);
  });
});

describe("mounting the rail: a roster its frame cannot draw", () => {
  /** Mount on PUSHES, its failures recorded. */
  function mountRecording(pushes: RosterStreams[]): { host: HTMLElement; reports: string[] } {
    const host = document.createElement("nav");
    const failures = recordingFailures();
    mountSidebar(host, ctxFor(pushes, {}, failures), { storage: null, timers: fakeTimers() });
    return { host, reports: failures.cases };
  }

  /** A roster whose repository's space names no repository. */
  const malformed = (): RosterStreams => {
    const bad = roster({ repos: [repoSection({ id: "repo-1" })] });
    const kind = bad.workspaces.repository?.spaces[0]?.space?.kind;
    if (kind?.case !== "repository") throw new Error("the fixture drew no repository's space");
    kind.value.key = undefined;
    return bad;
  };

  it("files the malformed roster as an undecodable frame", async () => {
    // Act
    const { reports } = mountRecording([malformed()]);
    await settle();

    // Assert
    expect(reports).toEqual(["frameUndecodable"]);
  });

  it("logs the malformed roster at error with the path that refused", async () => {
    // Arrange
    const capture = captureLogRecords("debug");

    // Act
    mountRecording([malformed()]);
    await settle();
    capture.logger.flush();
    await settle();

    // Assert
    const record = capture.sent.find((r) => r.operation === "sidebar.roster-draw-undecodable");
    expect([record?.level.case, record?.context]).toEqual([
      "error",
      expect.objectContaining({ path: "WorkspaceRoster.repository.spaces[0].space.kind.repository.key" }),
    ]);
  });

  it("draws the next roster after one it could not draw", async () => {
    // Arrange
    const pushes = [malformed(), roster({ repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })] })];
    const host = document.createElement("nav");
    mountSidebar(host, ctxFor(pushes), { storage: null, timers: fakeTimers(), frame: (callback) => callback() });

    // Act
    await settle();

    // Assert
    expect(host.querySelector("[data-roster-row='ws-1']")).not.toBeNull();
  });
});

describe("the rail holds its drawing while a row is dragged", () => {
  /** A roster with rows ws-1 and ws-2, ws-2 named NAME. */
  const named = (name: string): RosterStreams =>
    roster({ repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" }), row({ id: "ws-2", name })] })] });
  const nameOf = (host: HTMLElement): string | null | undefined =>
    host.querySelector("[data-roster-row='ws-2'] > .row .name")?.textContent;
  const pointer = primaryPointer;
  afterEach(settleOwedDragClick);

  it("draws no push while the drag stands, and the newest once it is cancelled", async () => {
    // Arrange: a drag lifts ws-1, and a push renames ws-2 meanwhile.
    const host = document.createElement("nav");
    document.body.append(host);
    const stream = pushedRosters();
    const sidebar = mountWebhostSidebar(host, ctxFor([], stream.impl), { storage: null, timers: fakeTimers() });
    stream.push(named("before"));
    await settle();
    pointer("pointerdown", host.querySelector("[data-roster-row='ws-1'] > .row") as Element, 10);
    pointer("pointermove", window, 40);
    stream.push(named("after"));
    await settle();
    const whileHeld = nameOf(host);

    // Act
    window.dispatchEvent(new KeyboardEvent("keydown", { key: "Escape" }));
    await settle();

    // Assert
    expect([whileHeld, nameOf(host)]).toEqual(["before", "after"]);
    sidebar.dispose();
    host.remove();
  });
});

/** A roster of rows ws-0..ws-5 in one repository, CURRENT the one the daemon names current. */
function sixRows(current: string, openCount?: number): RosterStreams {
  return roster({
    current,
    openCount,
    repos: [
      repoSection({
        id: "repo-1",
        rows: Array.from({ length: 6 }, (_, i) => row({ id: `ws-${i}`, current: current === `ws-${i}` })),
      }),
    ],
  });
}

/**
 * Lay HOST's Open section out as the engine would: a viewport two lines
 * tall over lines of 20px, scrolling. jsdom lays nothing out and keeps no
 * scroll offset, so both are stated per element.
 */
function layOpenSection(host: HTMLElement): { scrollTop(): number } {
  const LINE = 20;
  const offsets = new WeakMap<Element, number>();
  const regionOf = (el: Element): HTMLElement | null => el.closest<HTMLElement>(".sb-sections");
  const rect = (top: number, height: number): DOMRect => boxRect({ top, height });
  vi.spyOn(HTMLElement.prototype, "getBoundingClientRect").mockImplementation(function (this: HTMLElement) {
    if (this.classList.contains("sb-sections")) return rect(0, 2 * LINE);
    const region = regionOf(this);
    if (!this.classList.contains("row") || region === null) return rect(0, 0);
    const index = [...region.querySelectorAll(".row")].indexOf(this);
    return rect(index * LINE - (offsets.get(region) ?? 0), LINE);
  });
  vi.spyOn(HTMLElement.prototype, "clientHeight", "get").mockImplementation(function (this: HTMLElement) {
    return this.classList.contains("sb-sections") ? 2 * LINE : 0;
  });
  // ONE ACCESSOR, removed when the test ends. `scrollTop` is jsdom's on
  // Element.prototype, so a getter spy here defines an own property on
  // HTMLElement.prototype, and a setter spy after it saves THAT property as
  // the original: restoring the two put the mocked getter back for every later
  // file in the worker (band-fit.test.ts read every scrollTop as 0, 2026-11-20).
  Object.defineProperty(HTMLElement.prototype, "scrollTop", {
    configurable: true,
    get(this: HTMLElement) {
      return offsets.get(this) ?? 0;
    },
    set(this: HTMLElement, v: number) {
      offsets.set(this, Math.max(0, Math.min(v, 4 * LINE)));
    },
  });
  onTestFinished(() => {
    delete (HTMLElement.prototype as { scrollTop?: number }).scrollTop;
  });
  return {
    scrollTop: () => {
      const region = host.querySelector(".sb-sections");
      if (region === null) throw new Error("the rail drew no Open section");
      return offsets.get(region) ?? 0;
    },
  };
}

describe("the rail scrolls the selected row into its section's view", () => {
  afterEach(() => {
    vi.restoreAllMocks();
  });

  it("scrolls the Open section to a row a push names current", async () => {
    // Arrange
    const host = document.createElement("nav");
    const stream = pushedRosters();
    const sidebar = mountWebhostSidebar(host, ctxFor([], stream.impl), { storage: null, timers: fakeTimers() });
    const laid = layOpenSection(host);
    stream.push(sixRows("ws-0"));
    await settle();

    // Act
    stream.push(sixRows("ws-5"));
    await settle();

    // Assert
    expect(laid.scrollTop()).toBe(80);
    sidebar.dispose();
  });

  it("scrolls the Open section to the row the webhost shows ahead of the roster", async () => {
    // Arrange
    const host = document.createElement("nav");
    const sidebar = mountWebhostSidebar(host, ctxFor([sixRows("ws-0")]), { storage: null, timers: fakeTimers() });
    const laid = layOpenSection(host);
    await settle();

    // Act
    sidebar.markShown("ws-4");

    // Assert
    expect(laid.scrollTop()).toBe(60);
    sidebar.dispose();
  });

  it("leaves the Open section where the reader scrolled it on a push restating the selection", async () => {
    // Arrange
    const host = document.createElement("nav");
    const stream = pushedRosters();
    const sidebar = mountWebhostSidebar(host, ctxFor([], stream.impl), { storage: null, timers: fakeTimers() });
    const laid = layOpenSection(host);
    stream.push(sixRows("ws-5"));
    await settle();
    (host.querySelector(".sb-sections") as HTMLElement).scrollTop = 0;

    // Act
    stream.push(sixRows("ws-5"));
    await settle();

    // Assert
    expect(laid.scrollTop()).toBe(0);
    sidebar.dispose();
  });

  it("keeps the Open section where the reader scrolled it on a push that draws the section anew", async () => {
    // Arrange
    const host = document.createElement("nav");
    const stream = pushedRosters();
    const sidebar = mountWebhostSidebar(host, ctxFor([], stream.impl), { storage: null, timers: fakeTimers() });
    const laid = layOpenSection(host);
    stream.push(sixRows("ws-0"));
    await settle();
    const before = host.querySelector(".sb-sections");
    (before as HTMLElement).scrollTop = 40;

    // Act: a changed heading draws the Open section anew.
    const relabeled = sixRows("ws-0");
    relabeled.workspaces.open!.label!.text = "Open now";
    stream.push(relabeled);
    await settle();

    // Assert
    expect([host.querySelector(".sb-sections") === before, laid.scrollTop()]).toEqual([false, 40]);
    sidebar.dispose();
  });

  it("keeps the Open section's own box, scrolled where it was, on a push that changes only the open count", async () => {
    // Arrange
    const host = document.createElement("nav");
    const stream = pushedRosters();
    const sidebar = mountWebhostSidebar(host, ctxFor([], stream.impl), { storage: null, timers: fakeTimers() });
    const laid = layOpenSection(host);
    stream.push(sixRows("ws-0"));
    await settle();
    const before = host.querySelector(".sb-sections");
    (before as HTMLElement).scrollTop = 40;

    // Act
    stream.push(sixRows("ws-0", 7));
    await settle();

    // Assert
    expect([host.querySelector(".sb-sections") === before, laid.scrollTop()]).toEqual([true, 40]);
    sidebar.dispose();
  });
});

describe("the rail lets go of what the pointer raised when the user leaves it", () => {
  const mounted: Array<{ dispose(): void }> = [];
  const hosts: HTMLElement[] = [];
  afterEach(() => {
    for (const handle of mounted.splice(0)) handle.dispose();
    for (const host of hosts.splice(0)) host.remove();
  });

  /** The webhost's rail, in the document, drawing ws-1 current; and its pushes. */
  async function mountRail(): Promise<{
    host: HTMLElement;
    sidebar: ReturnType<typeof mountWebhostSidebar>;
    push: (roster: RosterStreams) => Promise<void>;
  }> {
    const host = document.createElement("nav");
    document.body.appendChild(host);
    hosts.push(host);
    const stream = pushedRosters();
    const sidebar = mountWebhostSidebar(host, ctxFor([], stream.impl), { storage: null, timers: fakeTimers() });
    mounted.push(sidebar);
    const push = async (next: RosterStreams): Promise<void> => {
      stream.push(next);
      await settle();
    };
    await push(twoRows("ws-1"));
    return { host, sidebar, push };
  }


  const detailOpen = (host: HTMLElement, id: string): boolean => rowOf(host, id).classList.contains("open");
  const menuOpen = (host: HTMLElement, id: string): boolean =>
    !(rowOf(host, id).querySelector(":scope > .sb-menu") as HTMLElement).hidden;

  it("closes a row's detail popover when the webhost shows another workspace", async () => {
    const { host, sidebar } = await mountRail();
    openDetail(host, "ws-1");
    sidebar.markShown("ws-2");
    expect(detailOpen(host, "ws-1")).toBe(false);
  });

  it("closes a row's menu when a push names another workspace current", async () => {
    const { host, push } = await mountRail();
    await click(rowOf(host, "ws-1").querySelector(".sb-more") as Element);
    await push(twoRows("ws-2"));
    expect(menuOpen(host, "ws-1")).toBe(false);
  });

  it("suspends the hover highlight when the selection moves", async () => {
    const { host, sidebar } = await mountRail();
    sidebar.markShown("ws-2");
    expect(host.classList.contains(HOVER_SUSPENDED_CLASS)).toBe(true);
  });

  it("keeps a menu opened after the switch through a push from before the daemon took the select", async () => {
    const { host, sidebar, push } = await mountRail();
    sidebar.markShown("ws-2");
    await click(rowOf(host, "ws-1").querySelector(".sb-more") as Element);
    await push(twoRows("ws-1"));
    expect(menuOpen(host, "ws-1")).toBe(true);
  });

  it("keeps a menu open through a push that restates the selection", async () => {
    const { host, push } = await mountRail();
    await click(rowOf(host, "ws-1").querySelector(".sb-more") as Element);
    await push(twoRows("ws-1"));
    expect(menuOpen(host, "ws-1")).toBe(true);
  });

  it("closes a row's detail popover when the page loses focus", async () => {
    const { host } = await mountRail();
    openDetail(host, "ws-1");
    window.dispatchEvent(new FocusEvent("blur"));
    expect(detailOpen(host, "ws-1")).toBe(false);
  });

  it("stops dismissing once the rail is disposed", async () => {
    const { host, sidebar } = await mountRail();
    sidebar.dispose();
    window.dispatchEvent(new FocusEvent("blur"));
    expect(host.classList.contains(HOVER_SUSPENDED_CLASS)).toBe(false);
  });
});

describe("mounting the rail: the roster's four streams", () => {
  afterEach(settleOwedDragClick);
  /** The rail mounted on a stream the test pushes into, over a daemon also answering IMPL. */
  function mountStreams(impl: Partial<ServiceImpl<typeof AgentRepl>> = {}, failures: FailureSink = SINK) {
    const host = document.createElement("nav");
    document.body.append(host);
    const stream = pushedRosters();
    const sidebar = mountWebhostSidebar(host, ctxFor([], { ...stream.impl, ...impl }, failures), { storage: null, timers: fakeTimers() });
    return {
      host,
      push: async (next: RosterStreams | RosterPush): Promise<void> => {
        stream.push(next);
        await settle();
      },
      dispose: () => {
        sidebar.dispose();
        host.remove();
      },
    };
  }
  /** Every stream drawn: a repository's row named NAME, a queue, a merged group. */
  const every = (name: string, revision = 1n): RosterStreams =>
    roster({
      revision,
      repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1", name })] })],
      mergeQueue: mergeQueueBand([queueGroup({ id: "repo-1", queue: { head: mergingHead("w1") } })]),
    });
  const nameOf = (host: HTMLElement): string | null | undefined => host.querySelector("[data-roster-row='ws-1'] > .row .name")?.textContent;

  it("refuses a whole push missing a stream, drawing nothing of it", async () => {
    // Arrange
    const failures = recordingFailures();
    const rail = mountStreams({}, failures);
    // Act
    await rail.push(create(RosterPushSchema, { ...pushOf(every("first")), recentlyMerged: undefined }));
    // Assert
    expect([rail.host.querySelector("[data-roster-row]"), failures.cases]).toEqual([null, ["frameUndecodable"]]);
    rail.dispose();
  });

  it("logs a whole push missing a stream at error, naming what it lacks", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const rail = mountStreams();
    // Act
    await rail.push(create(RosterPushSchema, { ...pushOf(every("first")), mergeQueue: undefined, recentlyMerged: undefined, closed: undefined }));
    // Assert
    const record = await forwardedRecord(capture, "rpc.stream-frame-undecodable");
    expect([record.level.case, record.context?.path, record.context?.cause]).toEqual([
      "error",
      "WatchWorkspaceRosterResponse.streams",
      "a whole push carries every stream; revision 1 lacks merge_queue, recently_merged, closed",
    ]);
    rail.dispose();
  });

  it("draws a later push's stream over the snapshots of the streams it leaves out", async () => {
    // Arrange
    const rail = mountStreams();
    await rail.push(every("before"));
    // Act: the workspaces stream alone, its row renamed.
    await rail.push(pushOf(every("after", 2n), ["workspaces"]));
    // Assert: the queue, which the push left out, is still drawn.
    expect([nameOf(rail.host), rail.host.querySelector(".merge-queue-section .sb-mq-head") !== null]).toEqual(["after", true]);
    rail.dispose();
  });

  it("keeps the sections of every stream a push leaves out, uncompared", async () => {
    // Arrange
    const rail = mountStreams();
    await rail.push(every("before"));
    const open = rail.host.querySelector(".open-section");
    // Act: the merge queue stream alone.
    await rail.push(pushOf(roster({ revision: 2n, mergeQueue: mergeQueueBand() }), ["merge_queue"]));
    // Assert
    expect([rail.host.querySelector(".open-section") === open, rail.host.querySelector(".merge-queue-section .sb-mq-head")]).toEqual([true, null]);
    rail.dispose();
  });

  it("draws two pushes of different streams arriving in one frame once, with both applied", async () => {
    // Arrange
    const rail = mountStreams();
    await rail.push(every("before"));
    const capture = captureLogRecords("debug");
    // Act: two pushes, one frame.
    rail.push(pushOf(every("after", 2n), ["workspaces"])).catch(() => undefined);
    await rail.push(pushOf(roster({ revision: 3n, mergeQueue: mergeQueueBand() }), ["merge_queue"]));
    // Assert
    const draws = (await forwardedRecords(capture)).filter((r) => r.operation === "sidebar.roster");
    expect([draws.map((r) => r.context?.changed_streams), nameOf(rail.host), rail.host.querySelector(".merge-queue-section .sb-mq-head")]).toEqual([
      [["workspaces", "merge_queue"]],
      "after",
      null,
    ]);
    rail.dispose();
  });

  /** A daemon whose ListMergedWorkspaces waits for the test's answer. */
  function deferredPages() {
    const asks: Array<{ page: number; answer: (r: ListMergedWorkspacesResponse) => void; fail: (e: Error) => void }> = [];
    let woken: (() => void) | null = null;
    return {
      impl: {
        listMergedWorkspaces: (request: ListMergedWorkspacesRequest) =>
          new Promise<ListMergedWorkspacesResponse>((answer, fail) => {
            asks.push({ page: request.page, answer, fail });
            woken?.();
            woken = null;
          }),
      },
      /** The next ask the rail makes. */
      async next() {
        while (asks.length === 0) await new Promise<void>((resolve) => (woken = resolve));
        return asks.shift()!;
      },
    };
  }
  const merged = (id: string) => row({ id, closed: true, status: { case: "merged", value: {} } });
  /** The roster before ws-1 merges (token 1), and after (token 2): ws-1 leaves the open section for the band. */
  const beforeMerge = (): RosterStreams =>
    roster({
      revision: 1n,
      shown: "recentlyMerged",
      repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })],
      merged: mergedBand([mergedGroup({ id: "repo-1", rows: [merged("ws-old")] })], false, null, 1n),
    });
  const afterMerge = (): RosterStreams =>
    roster({
      revision: 2n,
      shown: "recentlyMerged",
      repos: [repoSection({ id: "repo-1", rows: [] })],
      merged: mergedBand([mergedGroup({ id: "repo-1", rows: [merged("ws-1"), merged("ws-old")] })], false, null, 2n),
    });
  /** Where ws-1 is drawn: in the open section, the merged band, both or neither. */
  const whereIs = (host: HTMLElement): [boolean, boolean] => [
    host.querySelector(".open-section [data-roster-row='ws-1']") !== null,
    host.querySelector(".merged-section [data-roster-row='ws-1']") !== null,
  ];

  /** The rail drawing BEFORE_MERGE with its band's page loaded, then pushed AFTER_MERGE, its refetch asked. */
  async function heldMerge(failures: FailureSink = SINK) {
    const pages = deferredPages();
    const rail = mountStreams(pages.impl, failures);
    await rail.push(beforeMerge());
    const first = await pages.next();
    first.answer(mergedPageAnswer(mergedRowsOf(beforeMerge().recentlyMerged.groups[0]), 0, 1n));
    await settle();
    const after = afterMerge();
    await rail.push(after);
    const refetch = await pages.next();
    return { rail, after, refetch };
  }

  it("holds a push that moves the merged set while pages are loaded, every stream of it", async () => {
    // Arrange / Act
    const { rail } = await heldMerge();
    // Assert: ws-1 is not yet drawn merged; Recently Merged is the section
    // shown, so the Open section is not drawn at all.
    expect(whereIs(rail.host)).toEqual([false, false]);
    rail.dispose();
  });

  it("draws the held push and its refetched pages together once they agree", async () => {
    // Arrange
    const { rail, after, refetch } = await heldMerge();
    // Act
    refetch.answer(mergedPageAnswer(mergedRowsOf(after.recentlyMerged.groups[0]), 0, 2n));
    await settle();
    // Assert: ws-1 has moved to the band, and only there.
    expect([refetch.page, whereIs(rail.host)]).toEqual([0, [false, true]]);
    rail.dispose();
  });

  it("draws the held push without the merged pages when their refetch fails, the band showing its count", async () => {
    // Arrange
    const { rail, refetch } = await heldMerge();
    // Act
    refetch.fail(new ConnectError("the daemon went away", Code.Unavailable));
    await settle();
    // Assert
    const band = rail.host.querySelector(".merged-section");
    expect([whereIs(rail.host), band?.querySelectorAll(".ws").length, band?.hasAttribute("data-partly-loaded")]).toEqual([
      [false, false],
      0,
      true,
    ]);
    rail.dispose();
  });

  it("logs the failed refetch with its repository and the summary's token", async () => {
    // Arrange
    const { rail, refetch } = await heldMerge();
    const capture = captureLogRecords("error");
    // Act
    refetch.fail(new ConnectError("the daemon went away", Code.Unavailable));
    await settle();
    // Assert
    const record = await forwardedRecord(capture, "sidebar.merged-pages.fetch-failed");
    expect(record.context).toMatchObject({ repository: "repo-1", page: 0, kind: "transport", summary_token: "2", held: true });
    rail.dispose();
  });
});

describe("a page of this build booting against an incumbent mid-deploy", () => {
  /** A roster as the incumbent of an earlier build sends it: spaces, but no section menu. */
  function incumbent(): ReturnType<typeof roster> {
    const made = roster({ repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })] });
    made.workspaces.sectionMenu = undefined;
    return made;
  }

  it("draws the mid-deploy line in the Open section", async () => {
    // Arrange
    const host = document.createElement("nav");
    document.body.replaceChildren(host);
    // Act
    mountSidebar(host, ctxFor([incumbent()]));
    await settle();
    // Assert
    expect(host.querySelector(`.sb-pane > .open-section .${MID_DEPLOY_CLASS}`) !== null).toBe(true);
  });

  it("records no failure", async () => {
    // Arrange
    const host = document.createElement("nav");
    document.body.replaceChildren(host);
    const failures = recordingFailures();
    // Act
    mountSidebar(host, ctxFor([incumbent()], {}, failures));
    await settle();
    // Assert
    expect(failures.cases).toEqual([]);
  });
});
