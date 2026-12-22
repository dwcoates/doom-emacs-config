// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { captureLogRecords, forwardedRecord, type LogCapture } from "../log-capture.js";
import { INTERRUPT_OUTCOME_MS } from "../../src/feed/stop-control.js";
import { create } from "@bufbuild/protobuf";
import { WatchFooterResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_footer_pb";
import {
  FooterExpandedFocusSchema,
  FooterStripSchema,
  type FooterView,
} from "../../../proto/gen/ts/frontend/v1/footer_pb";
import { TICKING_ATTRIBUTE } from "../../src/feed/ticking.js";
import type { HoverStamp } from "../../src/feed/hover-stamp.js";
import { compactionProgress } from "../../src/footer/progress.js";
import { TOOLTIP_DELAY_MS } from "../../src/tooltip.js";
import {
  buildWatchFooterRequest,
  mountFooter,
  type FooterHandle,
  panelStorageKey,
  readSelection,
  writeSelection,
} from "../../src/footer/footer.js";
import { EDITOR_NOTICE_WINDOW_MS, createEditorNotices, type EditorNotices } from "../../src/footer/editor-notice.js";
import { createWorkspaceMove, type WorkspaceMove } from "../../src/footer/moved.js";
import { createRestartStanding, type RestartLine, type RestartStanding } from "../../src/footer/restart-line.js";
import {
  AGENT_ROW,
  CRON_ROW,
  FOOTER_TEST_NOW,
  MONITOR_ROW,
  SHELL_ROW,
  WORKSPACE,
  expanded,
  footerView,
  harness,
  interruptSuccess,
  pushView,
  quietActivity,
  strip,
  type Harness,
} from "./harness.js";
import {
  clearClientFailures,
  reportClientFailure,
} from "../../src/rpc/link.js";
import { cascadedValue, installStylesheet } from "../stylesheet.js";
import { createPresence, pagePresence, type Presence, type PresenceSource } from "../../src/presence.js";

const NOW = FOOTER_TEST_NOW;

beforeEach(() => {
  vi.useFakeTimers();
  vi.setSystemTime(NOW);
  window.localStorage.clear();
});
afterEach(() => {
  // EVERY MOUNT IS DISPOSED, because a footer subscribes to the page-wide
  // client verdict (`src/rpc/link.ts`) and an undisposed one from an earlier
  // test would still be redrawing -- off whatever view it last held, malformed
  // ones included -- when a later test reports a failure. Production disposes
  // its one footer; the suite does the same.
  while (mounted.length > 0) mounted.pop()?.dispose();
  // Before the real clock is back: a spy on a timer put back later puts the fake one back.
  vi.restoreAllMocks();
  vi.useRealTimers();
});

/** Every footer this file mounted, disposed after the test that mounted it. */
const mounted: FooterHandle[] = [];

async function settle(): Promise<void> {
  for (let i = 0; i < 40; i += 1) await vi.advanceTimersByTimeAsync(0);
}

/** Mount the footer into a fresh host. */
function mount(
  h: Harness = harness(),
  selectDetachedWork: () => Promise<boolean> = async () => true,
  presence: Pick<Presence, "shown" | "onChange" | "embedded"> = pagePresence(),
  editorNotices: EditorNotices = createEditorNotices(),
  workspaceMove: WorkspaceMove = createWorkspaceMove(),
  restart: RestartStanding = createRestartStanding(),
) {
  const host = document.createElement("div");
  document.body.replaceChildren(host);
  const footer = mountFooter(host, h.ctx, {
    selectDetachedWork,
    presence,
    editorNotices,
    workspaceMove,
    restart,
  });
  mounted.push(footer);
  return { host, h, footer };
}

/** A view whose shells chip and expanded panel both carry one live shell. */
function withShells(): ReturnType<typeof footerView> {
  return footerView({
    strip: strip({ liveWork: { shells: { count: 1 } } }),
    expanded: expanded({ shells: [SHELL_ROW] }),
  });
}

/** A view whose agents chip and expanded panel both carry `count` live agents. */
function withAgents(count = 1): ReturnType<typeof footerView> {
  const rows = Array.from({ length: count }, (_unused, i) => ({
    ...AGENT_ROW,
    work: { value: `work-${i + 1}` },
    jump: {
      target: { case: "entry" as const, value: { value: `bubble-${i + 1}` } },
    },
  }));
  return footerView({
    strip: strip({ liveWork: { agents: { count } } }),
    expanded: expanded({ agents: rows }),
  });
}

describe("buildWatchFooterRequest", () => {
  it("addresses the stream to this page's workspace", () => {
    expect(buildWatchFooterRequest(harness().ctx).workspace).toEqual(WORKSPACE);
  });
});

// THE COMPACTION LINE IS PUBLISHED PAGE-WIDE (owner's report, 2026-09-14): the
// cold-gate card waits on the compaction its own click started, and the daemon
// composes the only sentence there is for it on THIS stream.
describe("mountFooter: the compaction line it publishes", () => {
  it("publishes nothing before any push", async () => {
    // Arrange / Act
    mount();
    await settle();
    // Assert
    expect(compactionProgress()).toBeNull();
  });

  it("publishes the compaction line a push carried", async () => {
    // Arrange
    const { h } = mount();
    await settle();
    // Act
    h.tail.push(pushView(footerView({ compactionProgress: "compacting · 412 of 900" })));
    await settle();
    // Assert
    expect(compactionProgress()).toBe("compacting · 412 of 900");
  });

  it("drops the line on a push that carries no compaction", async () => {
    // Arrange
    const { h } = mount();
    await settle();
    h.tail.push(pushView(footerView({ compactionProgress: "compacting · 412 of 900" })));
    await settle();
    // Act
    h.tail.push(pushView(footerView()));
    await settle();
    // Assert
    expect(compactionProgress()).toBeNull();
  });

  it("drops the line when the footer is disposed", async () => {
    // Arrange
    const { h, footer } = mount();
    await settle();
    h.tail.push(pushView(footerView({ compactionProgress: "compacting · 412 of 900" })));
    await settle();
    // Act
    footer.dispose();
    // Assert
    expect(compactionProgress()).toBeNull();
  });
});

describe("mountFooter: the standing stream", () => {
  it("marks the host so the integration suite can find the component", () => {
    const { host } = mount();
    expect(host.getAttribute("data-component")).toBe("footer");
  });

  it("opens WatchFooter on the page's workspace", async () => {
    const { h } = mount();
    await settle();
    expect(h.calls.watchFooter[0]?.workspace?.id).toBe("ws-1");
  });

  it("draws the strip on the first push", async () => {
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    expect(host.querySelector(".footer-strip")).not.toBeNull();
  });

  it("draws every push while the webhost hides its page, so a switch to it shows the current strip", async () => {
    pagePresence().setShown(false);
    try {
      const { host, h } = mount();
      await settle();
      h.tail.push(pushView(footerView()));
      await settle();
      expect(host.querySelector(".footer-strip")).not.toBeNull();
    } finally {
      pagePresence().setShown(true);
    }
  });

  it("REPLACES the view whole on a later push", async () => {
    const { host, h } = mount();
    await settle();
    h.tail.push(
      pushView(
        footerView({ strip: strip({ liveWork: { agents: { count: 2 } } }) }),
      ),
    );
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    expect(host.querySelectorAll(".footer-chip")).toHaveLength(0);
  });

  it("keeps a chip's hover tooltip across a push that redraws the chip", async () => {
    // Arrange
    const { host, h, footer } = mount();
    await settle();
    h.tail.push(pushView(withAgents()));
    await settle();
    host.querySelector('[data-chip="agents"]')?.dispatchEvent(new MouseEvent("mouseover", { bubbles: true }));
    await vi.advanceTimersByTimeAsync(TOOLTIP_DELAY_MS);
    // Act
    h.tail.push(pushView(withAgents(2)));
    await settle();
    // Assert
    const tips = [...document.body.querySelectorAll(".app-tooltip")].map((tip) => tip.textContent);
    footer.dispose();
    expect(tips).toEqual(["Background subagents"]);
  });

  it("removes a shown chip tooltip when the footer is disposed", async () => {
    // Arrange
    const { host, h, footer } = mount();
    await settle();
    h.tail.push(pushView(withAgents()));
    await settle();
    host.querySelector('[data-chip="agents"]')?.dispatchEvent(new MouseEvent("mouseover", { bubbles: true }));
    await vi.advanceTimersByTimeAsync(TOOLTIP_DELAY_MS);
    // Act
    footer.dispose();
    // Assert
    expect(document.body.querySelector(".app-tooltip")).toBeNull();
  });

  it("draws no expanded section while nothing is selected", async () => {
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    expect(host.querySelector(".footer-expanded")).toBeNull();
  });

  it("skips a push whose status sets no arm and files it as undecodable", async () => {
    const { h } = mount();
    await settle();
    h.tail.push(
      create(WatchFooterResponseSchema, {
        footer: {
          strip: create(FooterStripSchema, {
            status: {},
            clock: {},
            tokens: { input: { text: "0 in" } },
            liveWork: {},
          }),
          expanded: expanded(),
        },
      }),
    );
    await settle();
    expect(h.sink.reported).toContain("frameUndecodable");
  });

  it("keeps the stream open after an unreadable push", async () => {
    const { host, h } = mount();
    await settle();
    h.tail.push(
      create(WatchFooterResponseSchema, {
        footer: {
          strip: create(FooterStripSchema, {
            status: {},
            clock: {},
            tokens: {},
            liveWork: {},
          }),
          expanded: expanded(),
        },
      }),
    );
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    expect(host.querySelector(".footer-strip")).not.toBeNull();
  });
});

describe("mountFooter: the panel selection", () => {
  it("opens a panel on a chip click, with NO round trip", async () => {
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(withAgents()));
    await settle();
    host
      .querySelector<HTMLElement>('[data-chip="agents"]')
      ?.dispatchEvent(new MouseEvent("click"));
    expect(
      host.querySelector('.footer-expanded[data-panel="agents"]'),
    ).not.toBeNull();
    expect(h.calls.watchFooter).toHaveLength(1);
  });

  it("closes the open panel when its chip is clicked again", async () => {
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(withAgents()));
    await settle();
    const click = (): void =>
      host
        .querySelector<HTMLElement>('[data-chip="agents"]')
        ?.dispatchEvent(new MouseEvent("click")) as never;
    click();
    expect(
      host.querySelector('.footer-expanded[data-panel="agents"]'),
    ).not.toBeNull();
    click();
    expect(host.querySelector(".footer-expanded")).toBeNull();
  });

  it("folds the agents panel away when the last agent resolves", async () => {
    // Arrange: the agents panel is open with a live agent.
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(withAgents()));
    await settle();
    host
      .querySelector<HTMLElement>('[data-chip="agents"]')
      ?.dispatchEvent(new MouseEvent("click"));
    expect(
      host.querySelector('.footer-expanded[data-panel="agents"]'),
    ).not.toBeNull();

    // Act: every agent resolves — the chip is unset and the rows are empty.
    h.tail.push(pushView(footerView()));
    await settle();

    // Assert: the expanded region collapses whole; no "stop all" is left behind.
    expect(host.querySelector(".footer-expanded")).toBeNull();
    expect(host.querySelector(".footer-stop-all")).toBeNull();
    expect(host.querySelector(".footer-divider")).toBeNull();
  });

  it("SURVIVES a push: a redraw must not close what the reader opened", async () => {
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(withAgents()));
    await settle();
    host
      .querySelector<HTMLElement>('[data-chip="agents"]')
      ?.dispatchEvent(new MouseEvent("click"));
    h.tail.push(pushView(withAgents(2)));
    await settle();
    expect(
      host.querySelector('.footer-expanded[data-panel="agents"]'),
    ).not.toBeNull();
  });

  it("remembers the open panel per workspace", async () => {
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(withShells()));
    await settle();
    host
      .querySelector<HTMLElement>('[data-chip="shells"]')
      ?.dispatchEvent(new MouseEvent("click"));
    expect(window.localStorage.getItem(panelStorageKey("ws-1"))).toBe("shells");
  });

  it("forgets the panel when it is closed", async () => {
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(withShells()));
    await settle();
    const chip = host.querySelector<HTMLElement>('[data-chip="shells"]');
    chip?.dispatchEvent(new MouseEvent("click"));
    host
      .querySelector<HTMLElement>('[data-chip="shells"]')
      ?.dispatchEvent(new MouseEvent("click"));
    expect(window.localStorage.getItem(panelStorageKey("ws-1"))).toBeNull();
  });

  it("restores the remembered panel on the first push after a reload", async () => {
    window.localStorage.setItem(panelStorageKey("ws-1"), "crons");
    const { host, h } = mount();
    await settle();
    h.tail.push(
      pushView(
        footerView({
          strip: strip({ liveWork: { crons: { count: 1 } } }),
          expanded: expanded({ crons: [CRON_ROW] }),
        }),
      ),
    );
    await settle();
    expect(
      host.querySelector('.footer-expanded[data-panel="crons"]'),
    ).not.toBeNull();
  });
});

// THE EXPANDED SECTION IS NEVER DRAWN EMPTY (owner ruling, 2026-10-20): a
// wanted panel with no entries gives way to the first chip panel, in the
// strip's order, that has some, and with none the section is not expanded.
describe("mountFooter: the section is never drawn empty", () => {
  /** Mount, push VIEW, and click PANEL's chip open. */
  async function openOn(panel: string, view: FooterView, h: Harness = harness()) {
    const m = mount(h);
    await settle();
    m.h.tail.push(pushView(view));
    await settle();
    m.host
      .querySelector<HTMLElement>(`[data-chip="${panel}"]`)
      ?.dispatchEvent(new MouseEvent("click"));
    expect(openPanel(m.host), "the arrangement did not open the panel").toBe(panel);
    return m;
  }

  it("does not expand for a remembered panel with nothing in it", async () => {
    // Arrange
    window.localStorage.setItem(panelStorageKey("ws-1"), "crons");
    const { host, h } = mount();
    await settle();

    // Act
    h.tail.push(pushView(footerView()));
    await settle();

    // Assert
    expect([openPanel(host), host.querySelector("[data-empty]"), host.querySelector(".footer-divider")]).toEqual([null, null, null]);
  });

  it("shows the first live chip panel for a remembered panel with nothing in it", async () => {
    // Arrange
    window.localStorage.setItem(panelStorageKey("ws-1"), "crons");
    const { host, h } = mount();
    await settle();

    // Act
    h.tail.push(pushView(withShells()));
    await settle();

    // Assert
    expect(openPanel(host)).toBe("shells");
  });

  it("moves onto the next live chip panel when the open one empties", async () => {
    // Arrange: the agents panel is open beside a live shell.
    const both = withShells();
    both.strip = strip({ liveWork: { agents: { count: 1 }, shells: { count: 1 } } });
    both.expanded = expanded({ agents: [AGENT_ROW], shells: [SHELL_ROW] });
    const { host, h } = await openOn("agents", both);

    // Act: the agent resolves.
    h.tail.push(pushView(withShells()));
    await settle();

    // Assert
    expect(openPanel(host)).toBe("shells");
  });

  it("highlights the chip of the panel it moved onto", async () => {
    // Arrange
    const both = withShells();
    both.strip = strip({ liveWork: { agents: { count: 1 }, shells: { count: 1 } } });
    both.expanded = expanded({ agents: [AGENT_ROW], shells: [SHELL_ROW] });
    const { host, h } = await openOn("agents", both);

    // Act
    h.tail.push(pushView(withShells()));
    await settle();

    // Assert
    expect(host.querySelector('[data-chip="shells"]')?.getAttribute("data-selected")).toBe("true");
  });

  it("returns to the wanted panel once it has entries again", async () => {
    // Arrange: agents open, then emptied onto shells.
    const both = (): FooterView => {
      const view = withShells();
      view.strip = strip({ liveWork: { agents: { count: 1 }, shells: { count: 1 } } });
      view.expanded = expanded({ agents: [AGENT_ROW], shells: [SHELL_ROW] });
      return view;
    };
    const { host, h } = await openOn("agents", both());
    h.tail.push(pushView(withShells()));
    await settle();

    // Act: an agent is live again.
    h.tail.push(pushView(both()));
    await settle();

    // Assert
    expect(openPanel(host)).toBe("agents");
  });

  it("collapses when every panel empties", async () => {
    // Arrange
    const { host, h } = await openOn("shells", withShells());

    // Act
    h.tail.push(pushView(footerView()));
    await settle();

    // Assert
    expect([openPanel(host), host.querySelector(".footer-divider")]).toEqual([null, null]);
  });

  it("closes the section on a click of the chip it moved onto", async () => {
    // Arrange: agents emptied onto shells.
    const both = withShells();
    both.strip = strip({ liveWork: { agents: { count: 1 }, shells: { count: 1 } } });
    both.expanded = expanded({ agents: [AGENT_ROW], shells: [SHELL_ROW] });
    const { host, h } = await openOn("agents", both);
    h.tail.push(pushView(withShells()));
    await settle();

    // Act
    host
      .querySelector<HTMLElement>('[data-chip="shells"]')
      ?.dispatchEvent(new MouseEvent("click"));

    // Assert
    expect([openPanel(host), window.localStorage.getItem(panelStorageKey("ws-1"))]).toEqual([null, null]);
  });

  it("stays closed when the reader closed it, though panels have entries", async () => {
    // Arrange
    const { host, h } = await openOn("shells", withShells());
    host
      .querySelector<HTMLElement>('[data-chip="shells"]')
      ?.dispatchEvent(new MouseEvent("click"));

    // Act
    h.tail.push(pushView(withShells()));
    await settle();

    // Assert
    expect(openPanel(host)).toBeNull();
  });

  it("does not expand for a focus whose panel emptied before this page attached", async () => {
    // Arrange
    const { host, h } = mount();
    await settle();

    // Act: the standing focus names shells, but nothing is live any more.
    h.tail.push(pushView(focused(footerView(), "shells", 1n)));
    await settle();

    // Assert
    expect(openPanel(host)).toBeNull();
  });

  it("shows the first live chip panel for a focus whose panel emptied", async () => {
    // Arrange
    const { host, h } = mount();
    await settle();

    // Act
    h.tail.push(pushView(focused(withAgents(), "shells", 1n)));
    await settle();

    // Assert
    expect(openPanel(host)).toBe("agents");
  });

  it("records the panel it shows in place of the wanted one", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    window.localStorage.setItem(panelStorageKey("ws-1"), "crons");
    const { h } = mount();
    await settle();

    // Act
    h.tail.push(pushView(withShells()));
    await settle();

    // Assert
    const record = await forwardedRecord(capture, "footer.shown-panel");
    expect(record.context).toMatchObject({ wanted: "crons", shown: "shells" });
  });

  it("folds the emptied agents panel once the stop-all answer lapses, with no push", async () => {
    // Arrange: one live agent, the agents panel open, and "stop all" answered.
    const { host, h } = await openOn(
      "agents",
      withAgents(),
      harness({ interrupt: () => interruptSuccess("interruptedDetached", 1n) }),
    );
    host
      .querySelector<HTMLElement>(".footer-stop-all [data-interrupt]")
      ?.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    expect(
      host.querySelector(".footer-stop-all [data-stop-outcome]")?.textContent,
      "the arrangement did not keep the answered panel open",
    ).toBe("stopped 1 agent");

    // Act: the note lapses on the client's clock.
    await vi.advanceTimersByTimeAsync(INTERRUPT_OUTCOME_MS + 1_000);

    // Assert
    expect(openPanel(host)).toBeNull();
  });

  it("keeps the agents panel open for a stop-all answer that lands after its push", async () => {
    // Arrange: the answer is held until the emptying push has been drawn.
    let answer: () => void = () => undefined;
    const gate = new Promise<void>((resolve) => {
      answer = resolve;
    });
    const h = harness({
      interrupt: async () => {
        await gate;
        return interruptSuccess("interruptedDetached", 1n);
      },
    });
    const { host } = await openOn("agents", withAgents(), h);
    host
      .querySelector<HTMLElement>(".footer-stop-all [data-interrupt]")
      ?.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    h.tail.push(pushView(footerView()));
    await settle();

    // Act
    answer();
    await settle();

    // Assert
    expect(openPanel(host)).toBe("agents");
  });
});

/** VIEW carrying the daemon's focus on PANEL under GENERATION. */
function focused(
  view: FooterView,
  panel: "agents" | "shells" | "monitors",
  generation: bigint,
): FooterView {
  view.focus = create(FooterExpandedFocusSchema, {
    generation,
    panel: { case: panel, value: {} },
  });
  return view;
}

/** A view with a live agent, shell and monitor, so any focusable panel can be open. */
function withLiveWork(): FooterView {
  const view = withAgents();
  view.strip = strip({
    liveWork: {
      agents: { count: 1 },
      shells: { count: 1 },
      monitors: { count: 1 },
    },
  });
  view.expanded = expanded({
    agents: [AGENT_ROW],
    shells: [SHELL_ROW],
    monitors: [MONITOR_ROW],
  });
  return view;
}

/** Whichever panel the expanded section is drawing, or null when it is closed. */
function openPanel(host: HTMLElement): string | null {
  return (
    host
      .querySelector<HTMLElement>(".footer-expanded")
      ?.getAttribute("data-panel") ?? null
  );
}

// THE DAEMON'S FOCUS (owner's requirement): when detached work starts, the
// daemon names the panel to open, and the page applies each generation ONCE.
describe("mountFooter: the daemon's focus", () => {
  it.each(["agents", "shells", "monitors"] as const)(
    "opens the closed section on the %s panel for a generation it has not applied",
    async (panel) => {
      // Arrange
      const { host, h } = mount();
      await settle();

      // Act
      h.tail.push(pushView(focused(withLiveWork(), panel, 1n)));
      await settle();

      // Assert
      expect(openPanel(host)).toBe(panel);
    },
  );

  it("moves an open panel onto the focused one", async () => {
    // Arrange: the reader has the shells panel open.
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(withLiveWork()));
    await settle();
    host
      .querySelector<HTMLElement>('[data-chip="shells"]')
      ?.dispatchEvent(new MouseEvent("click"));

    // Act
    h.tail.push(pushView(focused(withLiveWork(), "agents", 1n)));
    await settle();

    // Assert
    expect(openPanel(host)).toBe("agents");
  });

  it("leaves a reader's click standing across a push of the SAME generation", async () => {
    // Arrange: generation 1 opened agents, then the reader picked shells.
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(focused(withLiveWork(), "agents", 1n)));
    await settle();
    expect(openPanel(host), "the arrangement did not apply the focus").toBe(
      "agents",
    );
    host
      .querySelector<HTMLElement>('[data-chip="shells"]')
      ?.dispatchEvent(new MouseEvent("click"));

    // Act
    h.tail.push(pushView(focused(withLiveWork(), "agents", 1n)));
    await settle();

    // Assert
    expect(openPanel(host)).toBe("shells");
  });

  it("leaves a reader's close standing across a push of the SAME generation", async () => {
    // Arrange: generation 1 opened agents, then the reader closed it.
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(focused(withLiveWork(), "agents", 1n)));
    await settle();
    expect(openPanel(host), "the arrangement did not apply the focus").toBe(
      "agents",
    );
    host
      .querySelector<HTMLElement>('[data-chip="agents"]')
      ?.dispatchEvent(new MouseEvent("click"));

    // Act
    h.tail.push(pushView(focused(withLiveWork(), "agents", 1n)));
    await settle();

    // Assert
    expect(openPanel(host)).toBeNull();
  });

  it("overrides a reader's click with a LATER generation", async () => {
    // Arrange: generation 1 opened agents, then the reader picked shells.
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(focused(withLiveWork(), "agents", 1n)));
    await settle();
    expect(openPanel(host), "the arrangement did not apply the focus").toBe(
      "agents",
    );
    host
      .querySelector<HTMLElement>('[data-chip="shells"]')
      ?.dispatchEvent(new MouseEvent("click"));

    // Act
    h.tail.push(pushView(focused(withLiveWork(), "agents", 2n)));
    await settle();

    // Assert
    expect(openPanel(host)).toBe("agents");
  });

  it("remembers the focused panel as a click's would be", async () => {
    // Arrange
    const { h } = mount();
    await settle();

    // Act
    h.tail.push(pushView(focused(withLiveWork(), "shells", 1n)));
    await settle();

    // Assert
    expect(window.localStorage.getItem(panelStorageKey("ws-1"))).toBe("shells");
  });

  it("skips a push whose focus names no panel and files it as undecodable", async () => {
    // Arrange
    const { h } = mount();
    await settle();
    const view = withLiveWork();
    view.focus = create(FooterExpandedFocusSchema, { generation: 1n });

    // Act
    h.tail.push(pushView(view));
    await settle();

    // Assert
    expect(h.sink.reported).toContain("frameUndecodable");
  });
});

// A SWITCH TO THE WORKSPACE (owner ruling, 2026-10-24): the host showing the
// page lands on an expanded footer exactly when a chip has entries.
describe("mountFooter: a switch to the workspace", () => {
  /** A page in the host, hidden behind another workspace's. */
  function hiddenInHost(): PresenceSource {
    const presence = createPresence(document, true);
    presences.push(presence);
    return presence;
  }
  const presences: PresenceSource[] = [];
  afterEach(() => {
    while (presences.length > 0) presences.pop()?.dispose();
  });

  /** Mount a hidden page in the host and push VIEW to it. */
  async function mountHidden(view: FooterView, presence = hiddenInHost()) {
    const m = mount(harness(), async () => true, presence);
    await settle();
    m.h.tail.push(pushView(view));
    await settle();
    return { ...m, presence };
  }

  it("opens a closed section on the first live chip panel", async () => {
    // Arrange
    const { host, presence } = await mountHidden(withShells());
    expect(openPanel(host), "the arrangement opened the section").toBeNull();

    // Act
    presence.setShown(true);
    await settle();

    // Assert
    expect(openPanel(host)).toBe("shells");
  });

  it("keeps the remembered chip panel it was left on", async () => {
    // Arrange
    window.localStorage.setItem(panelStorageKey("ws-1"), "shells");
    const both = withShells();
    both.strip = strip({ liveWork: { agents: { count: 1 }, shells: { count: 1 } } });
    both.expanded = expanded({ agents: [AGENT_ROW], shells: [SHELL_ROW] });
    const { host, presence } = await mountHidden(both);

    // Act
    presence.setShown(true);
    await settle();

    // Assert
    expect(openPanel(host)).toBe("shells");
  });

  it("collapses the open tokens sheet when no chip has entries", async () => {
    // Arrange
    window.localStorage.setItem(panelStorageKey("ws-1"), "tokens");
    const { host, presence } = await mountHidden(footerView());
    expect(openPanel(host), "the arrangement did not open the tokens sheet").toBe("tokens");

    // Act
    presence.setShown(true);
    await settle();

    // Assert
    expect([openPanel(host), host.querySelector(".footer-divider")]).toEqual([null, null]);
  });

  it("forgets the panel it collapsed, so a reload stays collapsed", async () => {
    // Arrange
    window.localStorage.setItem(panelStorageKey("ws-1"), "tokens");
    const { presence } = await mountHidden(footerView());

    // Act
    presence.setShown(true);
    await settle();

    // Assert
    expect(window.localStorage.getItem(panelStorageKey("ws-1"))).toBeNull();
  });

  it("remembers the panel it opened as a click's would be", async () => {
    // Arrange
    const { presence } = await mountHidden(withShells());

    // Act
    presence.setShown(true);
    await settle();

    // Assert
    expect(window.localStorage.getItem(panelStorageKey("ws-1"))).toBe("shells");
  });

  it("leaves a reader's close standing across the pushes after the switch", async () => {
    // Arrange
    const { host, h, presence } = await mountHidden(withShells());
    presence.setShown(true);
    await settle();
    host.querySelector<HTMLElement>('[data-chip="shells"]')?.dispatchEvent(new MouseEvent("click"));

    // Act
    h.tail.push(pushView(withShells()));
    await settle();

    // Assert
    expect(openPanel(host)).toBeNull();
  });

  it("applies again on the next switch after a hide", async () => {
    // Arrange
    const { host, presence } = await mountHidden(withShells());
    presence.setShown(true);
    await settle();
    host.querySelector<HTMLElement>('[data-chip="shells"]')?.dispatchEvent(new MouseEvent("click"));
    presence.setShown(false);
    await settle();
    expect(openPanel(host), "the hide reopened the section").toBeNull();

    // Act
    presence.setShown(true);
    await settle();

    // Assert
    expect(openPanel(host)).toBe("shells");
  });

  it("waits for the first push when the switch lands before any view", async () => {
    // Arrange
    const presence = hiddenInHost();
    const { host, h } = mount(harness(), async () => true, presence);
    await settle();
    presence.setShown(true);
    await settle();

    // Act
    h.tail.push(pushView(withShells()));
    await settle();

    // Assert
    expect(openPanel(host)).toBe("shells");
  });

  it("arrives on the first push of a page the host showed before the footer mounted", async () => {
    // Arrange
    const presence = hiddenInHost();
    presence.setShown(true);
    const { host, h } = mount(harness(), async () => true, presence);
    await settle();

    // Act
    h.tail.push(pushView(withShells()));
    await settle();

    // Assert
    expect(openPanel(host)).toBe("shells");
  });

  it("applies once per switch, so later pushes leave the section to the reader", async () => {
    // Arrange: switched to a quiet workspace, then a shell starts.
    const { host, h, presence } = await mountHidden(footerView());
    presence.setShown(true);
    await settle();

    // Act
    h.tail.push(pushView(withShells()));
    await settle();

    // Assert
    expect(openPanel(host)).toBeNull();
  });

  it("does not open the section of a page in no host, which is never switched to", async () => {
    // Arrange
    const { host, h } = mount();
    await settle();

    // Act
    h.tail.push(pushView(withShells()));
    await settle();

    // Assert
    expect(openPanel(host)).toBeNull();
  });

  it("ignores the document's own visibility, which is Emacs on screen and not a switch", async () => {
    // Arrange
    const { host, presence } = await mountHidden(withShells());

    // Act
    document.dispatchEvent(new Event("visibilitychange"));
    await settle();

    // Assert
    expect([presence.shown(), openPanel(host)]).toEqual([false, null]);
  });

  it("records the panel the switch wants", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const { presence } = await mountHidden(withShells());

    // Act
    presence.setShown(true);
    await settle();

    // Assert
    const record = await forwardedRecord(capture, "footer.arrival");
    expect(record.context).toMatchObject({ wanted: "shells", previous: null });
  });

  it("files an unreadable last view rather than throwing at the host's show", async () => {
    // Arrange: a push whose status sets no arm, skipped at the push and left
    // behind as the view the switch redraws.
    const capture = captureLogRecords();
    const presence = hiddenInHost();
    const { h } = mount(harness(), async () => true, presence);
    await settle();
    h.tail.push(
      create(WatchFooterResponseSchema, {
        footer: {
          strip: create(FooterStripSchema, {
            status: {},
            clock: {},
            tokens: { input: { text: "0 in" } },
            liveWork: {},
          }),
          expanded: expanded(),
        },
      }),
    );
    await settle();
    h.sink.reported.length = 0;

    // Act
    presence.setShown(true);
    await settle();

    // Assert
    const record = await forwardedRecord(capture, "footer.arrival-redraw-undecodable");
    expect([h.sink.reported, record.context]).toEqual([
      ["frameUndecodable"],
      expect.objectContaining({ path: expect.any(String) as unknown, cause: expect.any(String) as unknown }),
    ]);
  });

  it("stops listening for switches once disposed", async () => {
    // Arrange
    const { host, footer, presence } = await mountHidden(withShells());
    footer.dispose();

    // Act
    presence.setShown(true);
    await settle();

    // Assert
    expect([host.childElementCount, window.localStorage.getItem(panelStorageKey("ws-1"))]).toEqual([0, null]);
  });
});

describe("the persisted selection, read and written behind try/catch", () => {
  it("answers null when nothing was stored", () => {
    expect(readSelection(harness().ctx)).toBeNull();
  });

  it("round-trips a stored panel", () => {
    const { ctx } = harness();
    writeSelection(ctx, "tasks");
    expect(readSelection(ctx)).toBe("tasks");
  });

  it("forgets the retired merge tests panel", () => {
    // Arrange
    const { ctx } = harness();
    window.localStorage.setItem(panelStorageKey("ws-1"), "mergeTests");

    // Act
    const read = readSelection(ctx);

    // Assert
    expect(read).toBeNull();
    expect(window.localStorage.getItem(panelStorageKey("ws-1"))).toBeNull();
  });

  it("discards a stored value that is not a panel name", () => {
    const { ctx } = harness();
    window.localStorage.setItem(panelStorageKey("ws-1"), "workflow");
    expect(readSelection(ctx)).toBeNull();
  });

  it("survives a browser that throws on the storage accessor", () => {
    const { ctx } = harness();
    const getItem = vi
      .spyOn(Storage.prototype, "getItem")
      .mockImplementation(() => {
        throw new Error("site data is blocked");
      });
    expect(readSelection(ctx)).toBeNull();
    getItem.mockRestore();
  });

  it("survives a storage that throws on write", () => {
    const { ctx } = harness();
    const setItem = vi
      .spyOn(Storage.prototype, "setItem")
      .mockImplementation(() => {
        throw new Error("quota exceeded");
      });
    expect(() => writeSelection(ctx, "tokens")).not.toThrow();
    setItem.mockRestore();
  });
});

describe("mountFooter: onStatus", () => {
  it("announces the status arm on every push", async () => {
    const { footer, h } = mount();
    const seen: string[] = [];
    footer.onStatus((arm) => seen.push(arm));
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    h.tail.push(
      pushView(
        footerView({
          strip: strip({
            status: {
              case: "merging",
              value: {
                substatus: { case: "merge", value: {} },
                activity: quietActivity("merging"),
              },
            } as never,
          }),
        }),
      ),
    );
    await settle();
    expect(seen).toEqual(["idle", "merging"]);
  });

  it("announces the substatus arm the push drew beside the status", async () => {
    // Arrange
    const { footer, h } = mount();
    const seen: [string, string | undefined][] = [];
    footer.onStatus((arm, sub) => seen.push([arm, sub]));
    await settle();

    // Act
    h.tail.push(
      pushView(
        footerView({
          strip: strip({
            status: {
              case: "vendorFault",
              value: {
                substatus: { case: "apiRetrying", value: {} },
                activity: quietActivity("vendorFault"),
              },
            } as never,
          }),
        }),
      ),
    );
    await settle();

    // Assert
    expect(seen).toEqual([["vendorFault", "apiRetrying"]]);
  });

  it("tells a LATE subscriber the current arm immediately", async () => {
    const { footer, h } = mount();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    const seen: string[] = [];
    footer.onStatus((arm) => seen.push(arm));
    expect(seen).toEqual(["idle"]);
  });

  it("says nothing to a subscriber before the first push", async () => {
    const { footer } = mount();
    const seen: string[] = [];
    footer.onStatus((arm) => seen.push(arm));
    await settle();
    expect(seen).toEqual([]);
  });

  it("stops announcing to an unsubscribed listener", async () => {
    const { footer, h } = mount();
    const seen: string[] = [];
    const off = footer.onStatus((arm) => seen.push(arm));
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    off();
    h.tail.push(pushView(footerView()));
    await settle();
    expect(seen).toEqual(["idle"]);
  });
});

describe("mountFooter: dispose", () => {
  it("empties the host", async () => {
    const { host, footer, h } = mount();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    footer.dispose();
    expect(host.children).toHaveLength(0);
  });

  it("drops every clock the footer started", async () => {
    const { host, footer, h } = mount();
    await settle();
    h.tail.push(
      pushView(
        footerView({ strip: strip({ turnStartedAtMs: BigInt(NOW - 1000) }) }),
      ),
    );
    await settle();
    footer.dispose();
    expect(host.querySelectorAll(`[${TICKING_ATTRIBUTE}]`)).toHaveLength(0);
  });

  it("draws nothing more after disposal", async () => {
    const { host, footer, h } = mount();
    await settle();
    footer.dispose();
    h.tail.push(pushView(footerView()));
    await settle();
    expect(host.querySelector(".footer-strip")).toBeNull();
  });

  it("is idempotent", async () => {
    const { footer } = mount();
    await settle();
    footer.dispose();
    expect(() => footer.dispose()).not.toThrow();
  });
});

describe("mountFooter: a stop's own answer outlives the push it caused", () => {
  // THE VIEW IS DRAWN WHOLE ON EVERY PUSH, and a stop is the one thing on the
  // footer whose answer is NOT pushed: the note, the refusal and the confirm
  // challenge are the click's own, drawn at the control. A stop always causes
  // the next push -- the live set it just emptied is in the view -- so a
  // control rebuilt per draw loses its answer within milliseconds. Measured in
  // the G51 playbook: the daemon answered `interrupted_detached count=3` and
  // the footer that came back carried a bare "stop all", which is the only
  // place that count is ever stated.

  it("keeps the SAME turn-stop element across a redraw", async () => {
    // Arrange: a live turn, so the strip mounts the stop.
    const { host, h } = mount();
    await settle();
    h.tail.push(
      pushView(
        footerView({ strip: strip({ turnStartedAtMs: BigInt(NOW - 1000) }) }),
      ),
    );
    await settle();
    const before = host.querySelector(".footer-stop-turn");
    // Act: another push, which redraws the whole view.
    h.tail.push(
      pushView(
        footerView({ strip: strip({ turnStartedAtMs: BigInt(NOW - 2000) }) }),
      ),
    );
    await settle();
    // Assert
    expect(host.querySelector(".footer-stop-turn")).toBe(before);
  });

  it("carries whatever the stop drew at the control through that redraw", async () => {
    // Arrange
    const { host, h } = mount();
    await settle();
    h.tail.push(
      pushView(
        footerView({ strip: strip({ turnStartedAtMs: BigInt(NOW - 1000) }) }),
      ),
    );
    await settle();
    const note = document.createElement("span");
    note.className = "footer-stop-note";
    note.setAttribute("data-stop-outcome", "interruptedDetached");
    note.textContent = "stopped 3 agents";
    host.querySelector(".footer-stop-turn")?.appendChild(note);
    // Act
    h.tail.push(
      pushView(
        footerView({ strip: strip({ turnStartedAtMs: BigInt(NOW - 2000) }) }),
      ),
    );
    await settle();
    // Assert
    expect(host.querySelector(".footer-stop-note")?.textContent).toBe(
      "stopped 3 agents",
    );
  });

  it("drops the controls with the footer, so nothing outlives the mount", async () => {
    // Arrange
    const { host, footer, h } = mount();
    await settle();
    h.tail.push(
      pushView(
        footerView({ strip: strip({ turnStartedAtMs: BigInt(NOW - 1000) }) }),
      ),
    );
    await settle();
    // Act
    footer.dispose();
    // Assert
    expect(host.querySelector(".footer-stop-turn")).toBeNull();
  });
});

/**
 * THE DOCK'S ORDER (owner ruling, 2026-09-13): the strip on top, one divider,
 * the expanded section under it. These pin the ORDER and the PARTITION, which
 * is what the ruling settles; every panel's own content is `expanded.test.ts`.
 */
describe("mountFooter: the strip on top, the expanded section under it", () => {
  /** Mount, push a view with an agent, and open the agents panel. */
  async function openPanel(): Promise<HTMLElement> {
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(withAgents()));
    await settle();
    host
      .querySelector<HTMLElement>('[data-chip="agents"]')
      ?.dispatchEvent(new MouseEvent("click"));
    return host;
  }

  it("draws the expanded panel as a FOLLOWING sibling of the strip", async () => {
    // Arrange / Act
    const host = await openPanel();
    // Assert
    const dock = host.querySelector(".pfooter");
    const children = [...(dock?.children ?? [])];
    expect(
      children.indexOf(host.querySelector(".footer-expanded") as Element),
    ).toBeGreaterThan(
      children.indexOf(host.querySelector(".footer-strip") as Element),
    );
  });

  it("puts the divider BETWEEN the strip and the expanded panel", async () => {
    // Arrange / Act
    const host = await openPanel();
    // Assert
    const dock = host.querySelector(".pfooter");
    const named = [".footer-strip", ".footer-divider", ".footer-expanded"];
    expect(
      [...(dock?.children ?? [])].map(
        (el) => named.find((sel) => el.matches(sel)) ?? el.className,
      ),
    ).toEqual(named);
  });

  it("draws NO divider while the footer is closed: one section needs no partition", async () => {
    // Arrange
    const { host, h } = mount();
    await settle();
    // Act
    h.tail.push(pushView(footerView()));
    await settle();
    // Assert
    expect(host.querySelector(".footer-divider")).toBeNull();
  });

  it("hangs the divider off the DOCK, not off the padded expanded section", async () => {
    // Arrange / Act
    const host = await openPanel();
    // Assert
    expect(
      host.querySelector(".footer-divider")?.parentElement?.className,
    ).toBe("pfooter");
  });

  it("paints the divider one step darker than the rows' own delimiter", async () => {
    // Arrange
    const teardown = installStylesheet();
    // Act
    const host = await openPanel();
    // Assert
    try {
      expect(
        cascadedValue(
          host.querySelector(".footer-divider") as Element,
          "border-top-color",
        ),
      ).toBe("var(--border-strong)");
    } finally {
      teardown();
    }
  });

  it("insets the divider on NEITHER side, so it spans the dock edge to edge", async () => {
    // Arrange
    const teardown = installStylesheet();
    // Act
    const host = await openPanel();
    // Assert
    const divider = host.querySelector(".footer-divider") as Element;
    try {
      expect(
        ["margin-left", "margin-right", "padding-left", "padding-right"].map(
          (p) => cascadedValue(divider, p),
        ),
      ).toEqual(["0px", "0px", "0px", "0px"]);
    } finally {
      teardown();
    }
  });

  it("measures the divider at the dock's own full width", async () => {
    // Arrange: jsdom lays nothing out, so the dock's width is stubbed and the
    // divider -- a plain in-flow block with no inset -- is measured against it.
    const teardown = installStylesheet();
    const host = await openPanel();
    const dock = host.querySelector(".pfooter") as HTMLElement;
    const divider = host.querySelector(".footer-divider") as HTMLElement;
    const DOCK_WIDTH = 640;
    Object.defineProperty(dock, "clientWidth", {
      value: DOCK_WIDTH,
      configurable: true,
    });
    // Act: the width a no-inset in-flow block takes is its container's, less
    // whatever the cascade insets it by -- which the rule pins at zero.
    const inset = [
      "margin-left",
      "margin-right",
      "padding-left",
      "padding-right",
    ]
      .map((p) => Number.parseFloat(cascadedValue(divider, p)))
      .reduce((a, b) => a + b, 0);
    // Assert
    try {
      expect(dock.clientWidth - inset).toBe(DOCK_WIDTH);
    } finally {
      teardown();
    }
  });
});

describe("mountFooter: the client's own verdict overlays the daemon's view", () => {
  afterEach(() => {
    clearClientFailures();
  });

  it("marks the status disconnected under a unary transport failure", async () => {
    const { host } = mount();
    await settle();
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    expect(host.querySelector(".footer-status")?.getAttribute("data-arm")).toBe(
      "disconnected",
    );
  });

  it("draws the status daemon unreachable under a unary transport failure", async () => {
    const { host } = mount();
    await settle();
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    expect(host.querySelector(".footer-status")?.textContent).toBe(
      "daemon unreachable",
    );
  });

  it("draws the failing call's own line as the activity", async () => {
    const { host } = mount();
    await settle();
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    expect(
      host.querySelector(".footer-activity-client-verdict")?.textContent,
    ).toBe("AnswerColdGate: unavailable");
  });

  it("draws a source_ended subscription's own line as the activity", async () => {
    const { host } = mount();
    await settle();
    reportClientFailure(
      "subscription_source_ended",
      "the footer-1 page subscription ended (source_ended)",
    );
    expect(
      host.querySelector(".footer-activity-client-verdict")?.textContent,
    ).toBe("the footer-1 page subscription ended (source_ended)");
  });

  it("names the reporting site on the dock, for the integration suite", async () => {
    const { host } = mount();
    await settle();
    reportClientFailure(
      "stream_ended",
      "WatchFooter stream ended (producer_ended)",
    );
    expect(
      host.querySelector(".pfooter")?.getAttribute("data-client-verdict"),
    ).toBe("stream_ended");
  });

  it("does NOT let a daemon push override a standing verdict", async () => {
    const { host, h } = mount();
    await settle();
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    h.tail.push(pushView(footerView()));
    await settle();
    expect(host.querySelector(".footer-status")?.getAttribute("data-arm")).toBe(
      "disconnected",
    );
  });

  it("restores the daemon's view on the next push once the verdict is cleared", async () => {
    const { host, h } = mount();
    await settle();
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    clearClientFailures();
    h.tail.push(pushView(footerView()));
    await settle();
    expect(host.querySelector(".footer-status")?.getAttribute("data-arm")).toBe("idle");
  });

  it("redraws the daemon's last view the moment the verdict is cleared", async () => {
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    clearClientFailures();
    expect(host.querySelector(".footer-status")?.getAttribute("data-arm")).toBe("idle");
  });

  it("does NOT close the composer gate, the retry being what lifts the verdict", async () => {
    const { footer, h } = mount();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    const seen: string[] = [];
    footer.onStatus((statusCase) => seen.push(statusCase));
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    expect(seen).toEqual(["idle"]);
  });

  it("keeps the daemon's last tokens cell beside the client's status cells", async () => {
    const { host, h } = mount();
    await settle();
    h.tail.push(
      pushView(
        footerView({
          strip: strip({ tokens: { input: { text: "9.9k in" } } }),
        }),
      ),
    );
    await settle();
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    expect(host.querySelector(".footer-tokens")?.textContent).toContain(
      "9.9k in",
    );
  });

  it("files an unreadable last view rather than throwing at whoever reported", async () => {
    // ARRANGE: a push whose status sets no arm. It is skipped at the push, and
    // the view it left behind cannot be redrawn either.
    const { h } = mount();
    await settle();
    h.tail.push(
      create(WatchFooterResponseSchema, {
        footer: {
          strip: create(FooterStripSchema, {
            status: {},
            clock: {},
            tokens: { input: { text: "0 in" } },
            liveWork: {},
          }),
          expanded: expanded(),
        },
      }),
    );
    await settle();
    h.sink.reported.length = 0;
    // ACT: clearing a verdict redraws, and the redraw hits the same view.
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    clearClientFailures();
    // ASSERT
    expect(h.sink.reported).toContain("frameUndecodable");
  });

  it("stops drawing verdicts once disposed", async () => {
    const { host, footer } = mount();
    await settle();
    footer.dispose();
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    expect(host.querySelector(".footer-status")).toBeNull();
  });
});

/**
 * THE DID-NOTHING PATH (owner report, 2026-09-23): a live subagent row whose
 * token count kept updating was clicked and showed neither a selection nor a
 * notice. The footer redraws whole on every push, and the notice used to be
 * appended to the ROW ELEMENT that was clicked -- after the reveal's round trip,
 * by which time a push had already replaced it. The notice is now the mount's
 * state, painted by every draw.
 */
describe("mountFooter: a row's click outcome outlives the pushes around it", () => {
  /** Mount with a selection the test answers by hand, and open the agents panel. */
  async function openWithPendingSelect() {
    let answer: (reached: boolean) => void = () => undefined;
    const pending = new Promise<boolean>((resolve) => {
      answer = resolve;
    });
    const { host, h } = mount(harness(), () => pending);
    await settle();
    h.tail.push(pushView(withAgents()));
    await settle();
    host
      .querySelector<HTMLElement>('[data-chip="agents"]')
      ?.dispatchEvent(new MouseEvent("click"));
    return { host, h, answer };
  }

  it("draws the notice on the LIVE row when a push landed while the reveal was in flight", async () => {
    // Arrange: the click is in flight.
    const { host, h, answer } = await openWithPendingSelect();
    host
      .querySelector<HTMLElement>(".footer-row-jump")
      ?.dispatchEvent(new MouseEvent("click"));
    // Act: a token update pushes the footer, then the reveal misses.
    h.tail.push(pushView(withAgents()));
    await settle();
    answer(false);
    await settle();
    // Assert
    expect(
      host.querySelector(".footer-row-jump .footer-row-unreachable")
        ?.textContent,
    ).toBe("not on screen");
  });

  it("keeps the notice standing across the next push", async () => {
    // Arrange
    const { host, h, answer } = await openWithPendingSelect();
    host
      .querySelector<HTMLElement>(".footer-row-jump")
      ?.dispatchEvent(new MouseEvent("click"));
    answer(false);
    await settle();
    // Act
    h.tail.push(pushView(withAgents()));
    await settle();
    // Assert
    expect(host.querySelector(".footer-row-unreachable")?.textContent).toBe(
      "not on screen",
    );
  });

  it("drops the notice once the row leaves the view", async () => {
    // Arrange
    const { host, h, answer } = await openWithPendingSelect();
    host
      .querySelector<HTMLElement>(".footer-row-jump")
      ?.dispatchEvent(new MouseEvent("click"));
    answer(false);
    await settle();
    // Act: the row goes, then comes back.
    h.tail.push(pushView(withAgents(0)));
    await settle();
    h.tail.push(pushView(withAgents()));
    await settle();
    host
      .querySelector<HTMLElement>('[data-chip="agents"]')
      ?.dispatchEvent(new MouseEvent("click"));
    // Assert
    expect(host.querySelector(".footer-row-unreachable")).toBeNull();
  });
});

describe("mountFooter: the expanded section's scroll is the reader's", () => {
  /** Mount, push a view with SIX agents (past the cap), and open the panel. */
  async function openBusyPanel() {
    const { host, h } = mount();
    await settle();
    h.tail.push(pushView(withAgents(6)));
    await settle();
    host
      .querySelector<HTMLElement>('[data-chip="agents"]')
      ?.dispatchEvent(new MouseEvent("click"));
    return { host, h };
  }

  it("keeps the SAME section element across a push", async () => {
    // Arrange
    const { host, h } = await openBusyPanel();
    const before = host.querySelector(".footer-expanded");
    // Act
    h.tail.push(pushView(withAgents(6)));
    await settle();
    // Assert
    expect(host.querySelector(".footer-expanded")).toBe(before);
  });

  it("never detaches the section or the dock on a push", async () => {
    // Arrange
    const { host, h } = await openBusyPanel();
    const section = host.querySelector(".footer-expanded");
    const dock = host.querySelector(".pfooter");
    const removed: Node[] = [];
    const observer = new MutationObserver((records) => {
      for (const record of records) removed.push(...record.removedNodes);
    });
    observer.observe(host, { childList: true, subtree: true });
    // Act
    h.tail.push(pushView(withAgents(6)));
    await settle();
    observer.disconnect();
    // Assert
    expect(removed).not.toContain(section);
    expect(removed).not.toContain(dock);
  });

  it("keeps the reader's scroll position across a push", async () => {
    // Arrange
    const { host, h } = await openBusyPanel();
    const section = host.querySelector<HTMLElement>(".footer-expanded");
    if (section === null) throw new Error("no section");
    section.scrollTop = 35;
    // Act
    h.tail.push(pushView(withAgents(6)));
    await settle();
    // Assert
    expect(section.scrollTop).toBe(35);
  });

  it("scrolls past four rows under the real stylesheet", async () => {
    // Arrange
    const uninstall = installStylesheet();
    const { host } = await openBusyPanel();
    const section = host.querySelector(".footer-expanded");
    if (section === null) throw new Error("no section");
    // Act
    const overflow = cascadedValue(section, "overflow-y");
    const rows = (section as HTMLElement).style.getPropertyValue(
      "--pfooter-sheet-rows",
    );
    uninstall();
    // Assert
    expect({ overflow, rows }).toEqual({ overflow: "auto", rows: "4" });
  });
});

// ---- the page's own lines -----------------------------------------------------

/** The kind of line the drawn activity cell holds. */
function armOf(host: HTMLElement): string | null | undefined {
  return host.querySelector(".footer-activity")?.getAttribute("data-arm");
}

/** Mount a footer with the page's own lines on hand, one push drawn. */
async function mountWithLines() {
  const notices = createEditorNotices();
  const move = createWorkspaceMove();
  const restart = createRestartStanding();
  const drawn = mount(harness(), async () => true, pagePresence(), notices, move, restart);
  await settle();
  drawn.h.tail.push(pushView(footerView()));
  await settle();
  return { ...drawn, notices, move, restart };
}

/** A maintenance restart scheduled a minute out. */
const SCHEDULED: RestartLine = {
  arm: "restartScheduled",
  cause: "maintenance",
  words: "maintenance",
  atMs: NOW + 60_000,
};

describe("mountFooter: the editor's notice", () => {
  it("is drawn over the daemon's line with no push after it", async () => {
    // Arrange
    const { host, notices } = await mountWithLines();
    // Act
    notices.raise("send refused: merging", NOW);
    // Assert
    expect(host.querySelector(".footer-activity-editor-notice")?.textContent).toBe("send refused: merging");
  });

  it("gives the cell back to the daemon's line after five seconds with no push", async () => {
    // Arrange
    const { host, notices } = await mountWithLines();
    notices.raise("n", NOW);
    // Act
    await vi.advanceTimersByTimeAsync(5_000);
    // Assert
    expect(armOf(host)).toBe("usage");
  });

  it("stays drawn until its window ends, across a push", async () => {
    // Arrange
    const { host, h, notices } = await mountWithLines();
    notices.raise("n", NOW);
    // Act
    h.tail.push(pushView(footerView()));
    await vi.advanceTimersByTimeAsync(4_000);
    // Assert
    expect(armOf(host)).toBe("editorNotice");
  });

  it("starts a new window at a newer notice", async () => {
    // Arrange
    const { host, notices } = await mountWithLines();
    notices.raise("first", NOW);
    await vi.advanceTimersByTimeAsync(3_000);
    // Act
    notices.raise("second", NOW + 3_000);
    await vi.advanceTimersByTimeAsync(3_000);
    // Assert: the first one's end passed and the newer one still stands.
    expect(host.querySelector(".footer-activity-editor-notice")?.textContent).toBe("second");
  });

  it("covers a deploy's progress", async () => {
    // Arrange
    const { host, h, notices } = await mountWithLines();
    h.tail.push(pushView(footerView({ strip: strip({ deploy: { phase: { case: "installing", value: {} } } }) })));
    await settle();
    // Act
    notices.raise("n", NOW);
    // Assert
    expect(armOf(host)).toBe("editorNotice");
  });

  it("covers the hovered bubble's stamp", async () => {
    // Arrange
    const { host, footer, notices } = await mountWithLines();
    footer.showHoverStamp(hoveredUsage("2.1k"));
    // Act
    notices.raise("n", NOW);
    // Assert
    expect(armOf(host)).toBe("editorNotice");
  });

  it("covers a daemon restart", async () => {
    // Arrange
    const { host, notices, restart } = await mountWithLines();
    restart.stand(SCHEDULED);
    // Act
    notices.raise("n", NOW);
    // Assert
    expect(armOf(host)).toBe("editorNotice");
  });

  it("leaves no pending re-render on dispose", async () => {
    // Arrange
    const { footer, notices } = await mountWithLines();
    const set = vi.spyOn(globalThis, "setTimeout");
    const cleared = vi.spyOn(globalThis, "clearTimeout");
    notices.raise("n", NOW);
    // The re-render is the one timer set for the notice's own window.
    const pending: unknown = set.mock.results[set.mock.calls.findIndex(([, ms]) => ms === EDITOR_NOTICE_WINDOW_MS)]?.value;
    // Act
    footer.dispose();
    // Assert
    expect(pending).toBeDefined();
    expect(cleared).toHaveBeenCalledWith(pending);
  });

  it("files a daemon line that cannot be drawn at the notice's end, rather than throwing", async () => {
    // Arrange: the push's activity names no source, which only the redraw
    // under no notice reaches.
    const { h, notices } = await mountWithLines();
    notices.raise("n", NOW);
    h.tail.push(
      pushView(footerView({ strip: strip({ status: { case: "idle", value: { activity: {} } } as never }) })),
    );
    await settle();
    h.sink.reported.length = 0;
    // Act
    await vi.advanceTimersByTimeAsync(5_000);
    // Assert
    expect(h.sink.reported).toContain("frameUndecodable");
  });
});

describe("mountFooter: a daemon restart", () => {
  afterEach(() => {
    clearClientFailures();
  });

  it("is drawn over the status's line with no push after it", async () => {
    // Arrange
    const { host, restart } = await mountWithLines();
    // Act
    restart.stand(SCHEDULED);
    // Assert
    expect(host.querySelector(".footer-activity")?.textContent).toBe(
      "daemon restart scheduled · maintenance · in 1m",
    );
  });

  it("stands across pushes until the restart is over", async () => {
    // Arrange
    const { host, h, restart } = await mountWithLines();
    restart.stand(SCHEDULED);
    // Act
    h.tail.push(pushView(footerView()));
    await vi.advanceTimersByTimeAsync(120_000);
    // Assert
    expect(armOf(host)).toBe("restartScheduled");
  });

  it("gives the cell back once the restart is over", async () => {
    // Arrange
    const { host, restart } = await mountWithLines();
    restart.stand(SCHEDULED);
    // Act
    restart.stand(null);
    // Assert
    expect(armOf(host)).toBe("usage");
  });

  it("covers a deploy's progress", async () => {
    // Arrange
    const { host, h, restart } = await mountWithLines();
    h.tail.push(pushView(footerView({ strip: strip({ deploy: { phase: { case: "installing", value: {} } } }) })));
    await settle();
    // Act
    restart.stand(SCHEDULED);
    // Assert
    expect(armOf(host)).toBe("restartScheduled");
  });

  it("stands over the client's own verdict's line, keeping its status", async () => {
    // Arrange
    const { host, restart } = await mountWithLines();
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    // Act
    restart.stand(SCHEDULED);
    // Assert
    expect([host.querySelector(".footer-status")?.getAttribute("data-arm"), armOf(host)]).toEqual([
      "disconnected",
      "restartScheduled",
    ]);
  });

  it("gives way to the hovered bubble's stamp", async () => {
    // Arrange
    const { host, footer, restart } = await mountWithLines();
    restart.stand(SCHEDULED);
    // Act
    footer.showHoverStamp(hoveredUsage("2.1k"));
    // Assert
    expect(armOf(host)).toBe("hover-stamp");
  });

  it("is drawn alone before the first push", async () => {
    // Arrange
    const restart = createRestartStanding();
    const { host } = mount(harness(), async () => true, pagePresence(), createEditorNotices(), createWorkspaceMove(), restart);
    await settle();
    // Act
    restart.stand(SCHEDULED);
    // Assert
    expect([host.querySelectorAll(".footer-strip > *").length, armOf(host)]).toEqual([1, "restartScheduled"]);
  });

  it("stops redrawing for a restart once disposed", async () => {
    // Arrange
    const { host, footer, restart } = await mountWithLines();
    footer.dispose();
    // Act
    restart.stand(SCHEDULED);
    // Assert
    expect(host.childElementCount).toBe(0);
  });
});

describe("mountFooter: the status the strip draws is recorded", () => {
  afterEach(() => {
    clearClientFailures();
  });

  /** The footer.drawn-status records a capture holds, in order. */
  async function drawnStatuses(capture: LogCapture) {
    capture.logger.flush();
    await Promise.resolve();
    return capture.sent
      .filter((record) => record.operation === "footer.drawn-status")
      .map((record) => record.context as Record<string, unknown>);
  }

  it("records the daemon's arm the strip draws", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { host, h } = mount();
    await settle();
    // Act
    h.tail.push(pushView(footerView()));
    await settle();
    // Assert
    const drawnArm = host.querySelector<HTMLElement>(".footer-status")?.dataset.arm;
    expect(await drawnStatuses(capture)).toEqual([
      expect.objectContaining({ arm: drawnArm, source: "daemon" }),
    ]);
  });

  it("records the client's verdict when it stands over the daemon's view", async () => {
    // Arrange
    const capture = captureLogRecords();
    mount();
    await settle();
    // Act
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    // Assert
    const records = await drawnStatuses(capture);
    expect(records.at(-1)).toEqual(
      expect.objectContaining({ arm: "disconnected", substatus: "unary_transport", source: "client_verdict" }),
    );
  });
});

/** A read response stamp with figure TEXT, settled 30 seconds ago. */
function hoveredUsage(text: string): HoverStamp {
  return { label: "Response", tokens: { text, color: "rgb(1, 2, 3)" }, atMs: NOW - 30_000, startedAtMs: NOW - 120_000 };
}

describe("mountFooter: the hovered bubble's stamp stands in for the activity line", () => {
  afterEach(() => {
    clearClientFailures();
  });

  it("draws the usage in the activity cell", async () => {
    // Arrange
    const { host, h, footer } = mount();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    // Act
    footer.showHoverStamp(hoveredUsage("2.1k"));
    // Assert
    expect([armOf(host), host.querySelector(".footer-activity")?.textContent]).toEqual(["hover-stamp", "Response 2.1k tokens, 1m 30s"]);
  });

  it("gives the cell back to the daemon's line once the usage is withdrawn", async () => {
    // Arrange
    const { host, h, footer } = mount();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    const daemon = armOf(host);
    footer.showHoverStamp(hoveredUsage("2.1k"));
    // Act
    footer.showHoverStamp(null);
    // Assert
    expect([daemon !== "hover-stamp", armOf(host)]).toEqual([true, daemon]);
  });

  it("keeps the usage across a push, until it is withdrawn", async () => {
    // Arrange
    const { host, h, footer } = mount();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    footer.showHoverStamp(hoveredUsage("2.1k"));
    // Act
    h.tail.push(pushView(footerView()));
    await settle();
    // Assert
    expect(armOf(host)).toBe("hover-stamp");
  });

  it("draws one activity cell, never the daemon's line beside the usage", async () => {
    // Arrange
    const { host, h, footer } = mount();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    // Act
    footer.showHoverStamp(hoveredUsage("2.1k"));
    // Assert
    expect(host.querySelectorAll(".footer-activity")).toHaveLength(1);
  });

  it("stands in for the client's own verdict's line too", async () => {
    // Arrange
    const { host, h, footer } = mount();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    // Act
    footer.showHoverStamp(hoveredUsage("2.1k"));
    // Assert
    expect([host.querySelector(".footer-status")?.getAttribute("data-arm"), armOf(host)]).toEqual(["disconnected", "hover-stamp"]);
  });

  it("draws the stamp alone before the first push", async () => {
    // Arrange
    const { host, footer } = mount();
    await settle();
    // Act
    footer.showHoverStamp(hoveredUsage("2.1k"));
    // Assert
    expect([host.querySelectorAll(".footer-strip > *").length, armOf(host)]).toEqual([1, "hover-stamp"]);
  });
});

describe("mountFooter: the workspace's move stands over every activity line", () => {
  afterEach(() => {
    clearClientFailures();
  });

  /** Mount a footer whose page records its move on the returned MOVE. */
  function mountMoving() {
    const move = createWorkspaceMove();
    return { ...mount(harness(), async () => true, pagePresence(), createEditorNotices(), move), move };
  }

  it("draws the move in the activity cell, with no push after it", async () => {
    // Arrange
    const { host, h, move } = mountMoving();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    // Act
    move.moved("127.0.0.1:8123");
    // Assert
    expect([armOf(host), host.querySelector(".footer-activity")?.textContent]).toEqual(["workspace-moved", "workspace moved to 127.0.0.1:8123"]);
  });

  it("draws one activity cell, never the daemon's line beside the move", async () => {
    // Arrange
    const { host, h, move } = mountMoving();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    // Act
    move.moved("127.0.0.1:8123");
    // Assert
    expect(host.querySelectorAll(".footer-activity")).toHaveLength(1);
  });

  it("keeps the move across a push", async () => {
    // Arrange
    const { host, h, move } = mountMoving();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    move.moved("127.0.0.1:8123");
    // Act
    h.tail.push(pushView(footerView()));
    await settle();
    // Assert
    expect(armOf(host)).toBe("workspace-moved");
  });

  it("stands over the hovered bubble's stamp", async () => {
    // Arrange
    const { host, h, footer, move } = mountMoving();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    footer.showHoverStamp(hoveredUsage("2.1k"));
    // Act
    move.moved("127.0.0.1:8123");
    // Assert
    expect(armOf(host)).toBe("workspace-moved");
  });

  it("stands over a live editor notice and a daemon restart", async () => {
    // Arrange
    const { host, notices, move, restart } = await mountWithLines();
    notices.raise("n", NOW);
    restart.stand(SCHEDULED);
    // Act
    move.moved("127.0.0.1:8123");
    // Assert
    expect(armOf(host)).toBe("workspace-moved");
  });

  it("stands over the client's own verdict's line, keeping its status", async () => {
    // Arrange
    const { host, h, move } = mountMoving();
    await settle();
    h.tail.push(pushView(footerView()));
    await settle();
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    // Act
    move.moved("127.0.0.1:8123");
    // Assert
    expect([host.querySelector(".footer-status")?.getAttribute("data-arm"), armOf(host)]).toEqual(["disconnected", "workspace-moved"]);
  });

  it("draws the move alone before the first push", async () => {
    // Arrange
    const { host, move } = mountMoving();
    await settle();
    // Act
    move.moved("127.0.0.1:8123");
    // Assert
    expect([host.querySelectorAll(".footer-strip > *").length, armOf(host)]).toEqual([1, "workspace-moved"]);
  });

  it("draws the move over a verdict before the first push", async () => {
    // Arrange
    const { host, move } = mountMoving();
    await settle();
    reportClientFailure("unary_transport", "AnswerColdGate: unavailable");
    // Act
    move.moved("127.0.0.1:8123");
    // Assert
    expect([host.querySelector(".pfooter")?.getAttribute("data-client-verdict"), armOf(host)]).toEqual(["unary_transport", "workspace-moved"]);
  });

  it("stops redrawing for a move once disposed", async () => {
    // Arrange
    const { host, footer, move } = mountMoving();
    await settle();
    footer.dispose();
    // Act
    move.moved("127.0.0.1:8123");
    // Assert
    expect(host.childElementCount).toBe(0);
  });
});
