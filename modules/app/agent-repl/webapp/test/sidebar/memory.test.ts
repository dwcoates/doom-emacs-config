// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";
import { create } from "@bufbuild/protobuf";
import { timestampFromDate } from "@bufbuild/protobuf/wkt";
import { GetMemoryOverviewResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_get_memory_overview_pb";
import { factHome } from "../../src/sidebar/detail-more.js";
import {
  GetWorkspaceMemoryResponseSchema,
  type GetWorkspaceMemoryRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_get_workspace_memory_pb";
import {
  SidebarMemoryOverviewSchema,
  SidebarMemoryStrainSchema,
  SidebarMemoryWorkspacesSchema,
  SidebarWorkspaceMemoryPageSchema,
  SidebarWorkspaceMemorySchema,
  type SidebarMemoryOverview,
} from "../../../proto/gen/ts/frontend/v1/sidebar_memory_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import {
  addRowMemory,
  formatBlocked,
  formatBytes,
  formatReleaseDate,
  installVersionPopup,
  VERSION_POPUP_KEY,
  type VersionPopupOptions,
  overviewLines,
  pageLine,
  showRowMemory,
  workspaceLines,
  workspacesLines,
  workspacesSummary,
} from "../../src/sidebar/memory.js";
import type { SidebarContext } from "../../src/sidebar/context.js";
import { createDropdowns } from "../../src/sidebar/dropdowns.js";
import { recordingPopupMirror } from "../host/popup-transport.js";
import { appContext, fakeTicker } from "./harness.js";

const MIB = 1024 * 1024;
const GIB = 1024 * MIB;

beforeEach(() => {
  vi.stubGlobal("requestAnimationFrame", (fn: FrameRequestCallback) => {
    fn(0);
    return 0;
  });
});

afterEach(() => {
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
  document.body.replaceChildren();
});

/** Let every pending promise settle. */
const settle = () => new Promise((resolve) => globalThis.setTimeout(resolve, 0));

/** A whole overview, every line set, then EDIT applied to it. */
function overview(edit: (o: SidebarMemoryOverview) => void = () => undefined): SidebarMemoryOverview {
  const o = create(SidebarMemoryOverviewSchema, {
    workspaces: {
      visible: { visible: 50, open: 110 },
      shims: { up: 22, footprintBytes: BigInt(22 * 66 * MIB), averageBytes: BigInt(66 * MIB) },
      pages: { loaded: 21, footprintBytes: BigInt(Math.round(2.3 * GIB)) },
    },
    strain: { stalls: 31, blockedMs: 13_600n, windowSeconds: 600 },
    processes: [
      { label: "daemon", footprintBytes: BigInt(925 * MIB) },
      { label: "Emacs", footprintBytes: BigInt(505 * MIB) },
      { label: "store" },
      { label: "sidecar", footprintBytes: BigInt(40 * MIB) },
    ],
    total: { footprintBytes: BigInt(Math.round(5.6 * GIB)) },
  });
  edit(o);
  return o;
}

describe("formatting", () => {
  it.each([
    [98 * MIB, "98 MB"],
    [2.3 * GIB, "2.3 GB"],
    [GIB, "1.0 GB"],
  ])("states %d bytes as %s", (bytes, want) => {
    expect(formatBytes(bytes)).toBe(want);
  });

  it.each([
    [350, "350 ms"],
    [13_600, "13.6 s"],
  ])("states %d blocked milliseconds as %s", (ms, want) => {
    expect(formatBlocked(ms)).toBe(want);
  });
});

describe("the version popup's lines", () => {
  it("states every line below the workspaces entry in drawn order", () => {
    expect(overviewLines(overview(), "o")).toEqual([
      ["stalls", "31, 13.6 s blocked in the last 10 min"],
      ["daemon", "925 MB"],
      ["Emacs", "505 MB"],
      ["store", "not running"],
      ["sidecar", "40 MB"],
      ["total", "5.6 GB"],
    ]);
  });

  it("says no stalls when the window held none", () => {
    const lines = overviewLines(overview((o) => (o.strain = create(SidebarMemoryStrainSchema, { stalls: 0, blockedMs: 0n, windowSeconds: 600 }))), "o");
    expect(lines[0]).toEqual(["stalls", "none in the last 10 min"]);
  });
});

describe("the workspaces entry", () => {
  const workspaces = () => overview().workspaces!;

  it("states the three counts in short form, never calling visible workspaces loaded", () => {
    expect(workspacesSummary(workspaces(), "w")).toBe("workspaces · 50 visible · 22 shims · 21 webpages");
  });

  it("states the visible workspaces out of the open ones", () => {
    expect(workspacesLines(workspaces(), "w")[0]).toEqual(["workspaces visible", "50 of 110 open"]);
  });

  it("states the shims up with their footprint", () => {
    expect(workspacesLines(workspaces(), "w")[1]).toEqual(["workspace shims", "22 up · 1.4 GB (66 MB each)"]);
  });

  it("states the shims up with no figure when none was measured", () => {
    const w = create(SidebarMemoryWorkspacesSchema, { visible: { visible: 1, open: 2 }, shims: { up: 3 }, pages: { loaded: 0 } });
    expect(workspacesLines(w, "w")[1]).toEqual(["workspace shims", "3 up"]);
  });

  it("states the pages the web view holds with its footprint", () => {
    expect(workspacesLines(workspaces(), "w")[2]).toEqual(["workspace loaded webpages", "21 · 2.3 GB"]);
  });

  it("states the pages loaded with no web view open", () => {
    const w = create(SidebarMemoryWorkspacesSchema, { visible: { visible: 1, open: 2 }, shims: { up: 0 }, pages: { loaded: 0 } });
    expect(workspacesLines(w, "w")[2]).toEqual(["workspace loaded webpages", "0 · no web view"]);
  });

  it("refuses a workspaces entry with no shims line", () => {
    const w = create(SidebarMemoryWorkspacesSchema, { visible: { visible: 1, open: 2 }, pages: { loaded: 0 } });
    expect(() => workspacesLines(w, "w")).toThrow();
  });
});

describe("a workspace hover's lines", () => {
  const page = (when: Parameters<typeof create<typeof SidebarWorkspaceMemoryPageSchema>>[1]) => create(SidebarWorkspaceMemoryPageSchema, when);

  it.each([
    ["loaded", { state: { case: "loaded" as const, value: {} } }, "loaded"],
    ["not loaded", { state: { case: "notLoaded" as const, value: {} } }, "not loaded"],
  ])("states a page %s", (_name, init, want) => {
    expect(pageLine(page(init), "p")).toBe(want);
  });

  it("refuses a page with no state", () => {
    expect(() => pageLine(page({}), "p")).toThrow();
  });

  it("refuses a workspace memory with no page", () => {
    const memory = create(SidebarWorkspaceMemorySchema, { agent: { state: { case: "notRunning", value: {} } } });
    expect(() => workspaceLines(memory, "w")).toThrow();
  });

  it("states a running shim's footprint", () => {
    const memory = create(SidebarWorkspaceMemorySchema, {
      agent: { state: { case: "running", value: { footprintBytes: BigInt(98 * MIB) } } },
      page: { state: { case: "loaded", value: {} } },
    });
    expect(workspaceLines(memory, "w")).toEqual([
      ["agent", "98 MB"],
      ["page", "loaded"],
    ]);
  });

  it("states only lines classified as details", () => {
    const memory = create(SidebarWorkspaceMemorySchema, {
      agent: { state: { case: "running", value: { footprintBytes: BigInt(98 * MIB) } } },
      page: { state: { case: "notLoaded", value: {} } },
    });
    expect(workspaceLines(memory, "w").map(([label]) => factHome(label))).toEqual(["details", "details"]);
  });

  it("states a running shim not measured yet", () => {
    const memory = create(SidebarWorkspaceMemorySchema, {
      agent: { state: { case: "running", value: {} } },
      page: { state: { case: "notLoaded", value: {} } },
    });
    expect(workspaceLines(memory, "w")).toEqual([
      ["agent", "running, not measured yet"],
      ["page", "not loaded"],
    ]);
  });

  it("states a shim not running, and its page", () => {
    const memory = create(SidebarWorkspaceMemorySchema, {
      agent: { state: { case: "notRunning", value: {} } },
      page: { state: { case: "notLoaded", value: {} } },
    });
    expect(workspaceLines(memory, "w")).toEqual([
      ["agent", "not running"],
      ["page", "not loaded"],
    ]);
  });
});

describe("the version popup", () => {
  function mounted(
    answer: () => ReturnType<typeof create<typeof GetMemoryOverviewResponseSchema>>,
    options: VersionPopupOptions = {},
  ) {
    const ticker = fakeTicker();
    let asked = 0;
    const ctx = appContext(
      {
        getMemoryOverview: () => {
          asked += 1;
          return answer();
        },
      },
      ticker,
    );
    const head = document.createElement("div");
    const version = document.createElement("span");
    head.appendChild(version);
    document.body.appendChild(head);
    installVersionPopup(ctx, version, head, options);
    const panel = head.querySelector<HTMLElement>(".sb-memory")!;
    return { ticker, version, panel, asked: () => asked };
  }

  const measured = () =>
    create(GetMemoryOverviewResponseSchema, { result: { case: "success", value: { outcome: { case: "measured", value: overview() } } } });

  it("opens on a click and draws the overview", async () => {
    const { version, panel } = mounted(measured);

    version.click();
    await settle();

    expect([panel.classList.contains("open"), panel.querySelector(":scope > .lines dt")?.textContent]).toEqual([true, "stalls"]);
  });

  it("states the release date at the bottom of the panel, in human readable form", async () => {
    const releasedAt = timestampFromDate(new Date(2026, 11, 14, 12, 0, 0));
    const { version, panel } = mounted(measured, { releasedAt: () => releasedAt });

    version.click();
    await settle();

    const line = panel.querySelector<HTMLElement>(":scope > .release-date")!;
    expect([line.hidden, line.textContent, panel.lastElementChild === line]).toEqual([false, "released December 14, 2026", true]);
  });

  it("draws no date line while the roster states no version", async () => {
    const { version, panel } = mounted(measured, { releasedAt: () => undefined });

    version.click();
    await settle();

    const line = panel.querySelector<HTMLElement>(":scope > .release-date")!;
    expect([line.hidden, line.textContent]).toEqual([true, ""]);
  });

  it("opens nothing on hover", () => {
    const { version, panel, asked } = mounted(measured);

    version.dispatchEvent(new MouseEvent("mouseenter"));

    expect([panel.classList.contains("open"), asked()]).toEqual([false, 0]);
  });

  it("stays open, still asking, when the pointer leaves the version and the panel", async () => {
    const { version, panel, ticker } = mounted(measured);
    version.click();
    await settle();

    version.dispatchEvent(new MouseEvent("mouseleave"));
    panel.dispatchEvent(new MouseEvent("mouseleave"));

    expect([panel.classList.contains("open"), ticker.subscribers()]).toEqual([true, 1]);
  });

  it("stops asking and closes on a second click on the version", async () => {
    const { version, panel, ticker } = mounted(measured);
    version.click();
    await settle();

    version.click();

    expect([panel.classList.contains("open"), ticker.subscribers()]).toEqual([false, 0]);
  });

  it("stays open for a click inside the panel", async () => {
    const { version, panel } = mounted(measured);
    version.click();
    await settle();

    panel.click();

    expect(panel.classList.contains("open")).toBe(true);
  });

  it("draws the workspaces entry first, its counts in its child popup", async () => {
    const { version, panel } = mounted(measured);

    version.click();
    await settle();

    const entry = panel.firstElementChild as HTMLElement;
    expect([
      entry.classList.contains("detail-more"),
      entry.hidden,
      entry.querySelector(".detail-more-label")?.textContent,
      [...entry.querySelectorAll(".detail-sub dt")].map((dt) => dt.textContent),
    ]).toEqual([
      true,
      false,
      "workspaces · 50 visible · 22 shims · 21 webpages",
      ["workspaces visible", "workspace shims", "workspace loaded webpages"],
    ]);
  });

  it("opens the workspaces child popup on hover and shuts it as the pointer leaves", async () => {
    const { version, panel } = mounted(measured);
    version.click();
    await settle();
    const entry = panel.querySelector<HTMLElement>(":scope > .detail-more")!;

    entry.dispatchEvent(new MouseEvent("mouseover", { bubbles: true }));
    const opened = entry.classList.contains("open");
    entry.dispatchEvent(new MouseEvent("mouseout", { bubbles: true, relatedTarget: panel.querySelector(".lines") }));

    expect([opened, entry.classList.contains("open")]).toEqual([true, false]);
  });

  it("keeps the workspaces entry across a refresh", async () => {
    const { version, panel, ticker } = mounted(measured);
    version.click();
    await settle();

    ticker.tick(1);
    ticker.tick(2);
    await settle();

    expect(panel.querySelectorAll(":scope > .detail-more").length).toBe(1);
  });

  it("asks again every second tick while open", async () => {
    const { version, ticker, asked } = mounted(measured);
    version.click();
    await settle();

    ticker.tick(1);
    ticker.tick(2);
    await settle();

    expect(asked()).toBe(2);
  });

  describe("drawn over the feed by a popup mirror", () => {
    it("hands the mirror its panel beside the version's line when it opens", () => {
      // ARRANGE
      const told: string[] = [];
      const shown: HTMLElement[] = [];
      const { version, panel } = mounted(measured, { mirror: recordingPopupMirror(told, shown) });
      // ACT
      version.click();
      // ASSERT
      expect([told[0], shown]).toEqual([`show:${VERSION_POPUP_KEY}`, [panel, version]]);
    });

    it("has the mirror place the panel again once the overview is drawn", async () => {
      // ARRANGE
      const told: string[] = [];
      const { version } = mounted(measured, { mirror: recordingPopupMirror(told) });
      // ACT
      version.click();
      await settle();
      // ASSERT
      expect(told).toEqual([`show:${VERSION_POPUP_KEY}`, `show:${VERSION_POPUP_KEY}`]);
    });

    it("takes the panel off the feed on a second click on the version", async () => {
      // ARRANGE
      const told: string[] = [];
      const { version } = mounted(measured, { mirror: recordingPopupMirror(told) });
      version.click();
      await settle();
      // ACT
      version.click();
      // ASSERT
      expect(told.at(-1)).toBe(`hide:${VERSION_POPUP_KEY}`);
    });

    it("keeps the panel on the feed while the pointer leaves its copy", async () => {
      // ARRANGE
      const told: string[] = [];
      const { version, panel } = mounted(measured, { mirror: recordingPopupMirror(told) });
      version.click();
      await settle();
      // ACT
      panel.dispatchEvent(new MouseEvent("mouseleave"));
      // ASSERT
      expect(told.includes(`hide:${VERSION_POPUP_KEY}`)).toBe(false);
    });
  });

  describe("as one of the rail's dropdowns", () => {
    it.each([
      ["the user leaving the rail", (d: ReturnType<typeof createDropdowns>) => d.dismissAll("the page lost focus")],
      [
        "another dropdown opening",
        (d: ReturnType<typeof createDropdowns>) =>
          d.opened({ kind: "row-menu", element: document.createElement("div"), openers: [], close: () => undefined }),
      ],
      ["a click elsewhere in the rail", (d: ReturnType<typeof createDropdowns>) => d.dismissOutside(document.body)],
    ])("closes, stopping its fetches, on %s", async (_name, act) => {
      // ARRANGE
      const dropdowns = createDropdowns();
      const { version, panel, ticker } = mounted(measured, { dropdowns });
      version.click();
      await settle();
      // ACT
      act(dropdowns);
      // ASSERT
      expect([panel.classList.contains("open"), ticker.subscribers()]).toEqual([false, 0]);
    });

    it("takes the panel off the feed when the dropdowns close it", async () => {
      // ARRANGE
      const dropdowns = createDropdowns();
      const told: string[] = [];
      const { version } = mounted(measured, { dropdowns, mirror: recordingPopupMirror(told) });
      version.click();
      await settle();
      // ACT
      dropdowns.dismissAll("the page lost focus");
      // ASSERT
      expect(told.at(-1)).toBe(`hide:${VERSION_POPUP_KEY}`);
    });

    it("stays open for a click on the version itself", async () => {
      // ARRANGE
      const dropdowns = createDropdowns();
      const { version, panel } = mounted(measured, { dropdowns });
      version.click();
      await settle();
      // ACT
      dropdowns.dismissOutside(version);
      // ASSERT
      expect(panel.classList.contains("open")).toBe(true);
    });

    it("lets the dropdowns go of it when its own click closes it", async () => {
      // ARRANGE
      const dropdowns = createDropdowns();
      const released = vi.spyOn(dropdowns, "released");
      const { version, panel } = mounted(measured, { dropdowns });
      version.click();
      await settle();
      // ACT
      version.click();
      // ASSERT
      expect(released).toHaveBeenCalledWith(panel);
    });

    it("opens again on a click after the dropdowns closed it", async () => {
      // ARRANGE
      const dropdowns = createDropdowns();
      const { version, panel } = mounted(measured, { dropdowns });
      version.click();
      await settle();
      dropdowns.dismissAll("the page lost focus");
      // ACT
      version.click();
      // ASSERT
      expect(panel.classList.contains("open")).toBe(true);
    });
  });

  it("says not measured yet before the first sample", async () => {
    const { version, panel } = mounted(() =>
      create(GetMemoryOverviewResponseSchema, { result: { case: "success", value: { outcome: { case: "notYetMeasured", value: {} } } } }),
    );

    version.click();
    await settle();

    expect(panel.textContent).toBe("not measured yet");
  });

  it("states a failed measurement's reason", async () => {
    const { version, panel } = mounted(() =>
      create(GetMemoryOverviewResponseSchema, {
        result: { case: "error", value: { cause: { case: "measurementFailed", value: { reason: "the sample failed" } } } },
      }),
    );

    version.click();
    await settle();

    expect(panel.textContent).toBe("the sample failed");
  });
});

describe("an open row's memory", () => {
  function rowWith(
    answer: () => ReturnType<typeof create<typeof GetWorkspaceMemoryResponseSchema>>,
    incumbent?: () => ReturnType<typeof create<typeof GetWorkspaceMemoryResponseSchema>>,
  ) {
    const ticker = fakeTicker();
    const sent: GetWorkspaceMemoryRequest[] = [];
    const dialed: string[] = [];
    const own = appContext(
      {
        getWorkspaceMemory: (request) => {
          sent.push(request);
          return answer();
        },
      },
      ticker,
    );
    const ctx =
      incumbent === undefined
        ? own
        : {
            ...own,
            clientAt: (address: string) => {
              dialed.push(address);
              return appContext({ getWorkspaceMemory: incumbent }, ticker).client;
            },
          };
    const disposers: Array<() => void> = [];
    const sc = { ctx, onDispose: (fn: () => void) => disposers.push(fn) } as unknown as SidebarContext;
    const ws = document.createElement("div");
    const detail = document.createElement("div");
    ws.appendChild(detail);
    addRowMemory(sc, ws, detail, create(WorkspaceRefSchema, { id: "ws-1", dir: "/w" }));
    return { ws, detail, ticker, sent, dialed, dispose: () => disposers.forEach((fn) => fn()) };
  }

  const notRunning = () =>
    create(GetWorkspaceMemoryResponseSchema, {
      result: {
        case: "success",
        value: { memory: { agent: { state: { case: "notRunning", value: {} } }, page: { state: { case: "notLoaded", value: {} } } } },
      },
    });

  it("asks for the row's workspace when its panel opens, and draws the lines", async () => {
    const { ws, detail, sent } = rowWith(notRunning);

    showRowMemory(ws, true);
    await settle();

    expect([sent.map((r) => r.workspace?.id), detail.querySelector(".memory dd")?.textContent]).toEqual([["ws-1"], "not running"]);
  });

  it("draws the row's memory in the panel's details popup, not the panel itself", async () => {
    const { ws, detail } = rowWith(notRunning);

    showRowMemory(ws, true);
    await settle();

    expect([detail.querySelector(":scope > .memory"), detail.querySelector(":scope > .detail-more > .detail-sub > .memory dd")?.textContent]).toEqual([
      null,
      "not running",
    ]);
  });

  it("keeps the details entry hidden until the memory is answered", () => {
    const { ws, detail } = rowWith(notRunning);

    showRowMemory(ws, true);

    expect(detail.querySelector<HTMLElement>(".detail-more")?.hidden).toBe(true);
  });

  it("draws the details entry once the memory is answered", async () => {
    const { ws, detail } = rowWith(notRunning);

    showRowMemory(ws, true);
    await settle();

    expect(detail.querySelector<HTMLElement>(".detail-more")?.hidden).toBe(false);
  });

  it("asks nothing and draws nothing while the panel is closed", async () => {
    const { sent, detail } = rowWith(notRunning);

    await settle();

    expect([sent, detail.childElementCount]).toEqual([[], 0]);
  });

  it("stops asking when the panel closes", async () => {
    const { ws, ticker } = rowWith(notRunning);
    showRowMemory(ws, true);

    showRowMemory(ws, false);

    expect(ticker.subscribers()).toBe(0);
  });

  it("stops asking when its drawing is thrown away", async () => {
    const { ws, ticker, dispose } = rowWith(notRunning);
    showRowMemory(ws, true);

    dispose();

    expect(ticker.subscribers()).toBe(0);
  });

  it("states a refusal in the shared wording", async () => {
    const { ws, detail } = rowWith(() =>
      create(GetWorkspaceMemoryResponseSchema, { result: { case: "error", value: { cause: { case: "unknownWorkspace", value: {} } } } }),
    );

    showRowMemory(ws, true);
    await settle();

    expect(detail.querySelector(".memory")?.textContent).toBe("the daemon does not know this workspace");
  });

  const notYetAdopted = (address?: string) => () =>
    create(GetWorkspaceMemoryResponseSchema, {
      result: { case: "error", value: { cause: { case: "notYetAdopted", value: address === undefined ? {} : { address } } } },
    });

  it("says the workspace is moving when no daemon serves it meanwhile", async () => {
    const { ws, detail } = rowWith(notYetAdopted());

    showRowMemory(ws, true);
    await settle();

    expect(detail.querySelector(".memory")?.textContent).toBe("moving to the new daemon");
  });

  it("asks the daemon a handover refusal names", async () => {
    const { ws, dialed } = rowWith(notYetAdopted("127.0.0.1:6666"), notRunning);

    showRowMemory(ws, true);
    await settle();

    expect(dialed).toEqual(["127.0.0.1:6666"]);
  });

  it("draws the named daemon's answer", async () => {
    const { ws, detail } = rowWith(notYetAdopted("127.0.0.1:6666"), notRunning);

    showRowMemory(ws, true);
    await settle();

    expect(detail.querySelector(".memory dd")?.textContent).toBe("not running");
  });

  it("asks the named daemon once when it refuses the same way", async () => {
    const { ws, detail, dialed } = rowWith(notYetAdopted("127.0.0.1:6666"), notYetAdopted("127.0.0.1:5555"));

    showRowMemory(ws, true);
    await settle();

    expect([dialed, detail.querySelector(".memory")?.textContent]).toEqual([["127.0.0.1:6666"], "moving to the new daemon"]);
  });

  const transferringAway = (address: string) => () =>
    create(GetWorkspaceMemoryResponseSchema, {
      result: { case: "error", value: { cause: { case: "transferringAway", value: { address } } } },
    });

  it("asks the successor a transferring_away refusal names", async () => {
    // Arrange
    const { ws, dialed } = rowWith(transferringAway("127.0.0.1:61176"), notRunning);

    // Act
    showRowMemory(ws, true);
    await settle();

    // Assert
    expect(dialed).toEqual(["127.0.0.1:61176"]);
  });

  it("draws the successor's answer", async () => {
    // Arrange
    const { ws, detail } = rowWith(transferringAway("127.0.0.1:61176"), notRunning);

    // Act
    showRowMemory(ws, true);
    await settle();

    // Assert
    expect(detail.querySelector(".memory dd")?.textContent).toBe("not running");
  });

  it("records the successor it asked, with its arm, at INFO", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { ws } = rowWith(transferringAway("127.0.0.1:61176"), notRunning);

    // Act
    showRowMemory(ws, true);
    await settle();

    // Assert
    const record = await forwardedRecord(capture, "sidebar.memory.served-elsewhere");
    expect(record.level.case).toBe("info");
    expect(record.context).toMatchObject({ arm: "transferringAway", address: "127.0.0.1:61176" });
  });

  it("says the workspace is moving when the successor refuses the same way", async () => {
    // Arrange
    const { ws, detail, dialed } = rowWith(transferringAway("127.0.0.1:61176"), transferringAway("127.0.0.1:7777"));

    // Act
    showRowMemory(ws, true);
    await settle();

    // Assert
    expect([dialed, detail.querySelector(".memory")?.textContent]).toEqual([["127.0.0.1:61176"], "moving to the new daemon"]);
  });

  it("says the workspace is moving on a page that cannot dial another daemon", async () => {
    // Arrange
    const { ws, detail } = rowWith(transferringAway("127.0.0.1:61176"));

    // Act
    showRowMemory(ws, true);
    await settle();

    // Assert
    expect(detail.querySelector(".memory")?.textContent).toBe("moving to the new daemon");
  });
});

describe("formatReleaseDate", () => {
  it.each([
    ["a mid-month date", new Date(2026, 11, 14, 12, 0, 0), "released December 14, 2026"],
    ["a single-digit day is not padded", new Date(2027, 0, 3, 12, 0, 0), "released January 3, 2027"],
  ])("%s", (_name, date, want) => {
    expect(formatReleaseDate(timestampFromDate(date))).toBe(want);
  });
});
