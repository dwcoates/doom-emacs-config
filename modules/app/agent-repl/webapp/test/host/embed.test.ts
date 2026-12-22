// @vitest-environment jsdom
// A workspace page's side of the page protocol with Emacs. See src/host/embed.ts.
import { boxedOverlay, overlayDismissal } from "../../src/overlay/dismiss.js";
import { createQuiet, type QuietSource } from "../../src/quiet.js";
import { createEditorIngressView, type EditorIngressView } from "../../src/held/editor-ingress.js";
import { createEditorNotices, type EditorNotices } from "../../src/footer/editor-notice.js";
import { LevelWindow } from "../../../agent-shim/logging/ts/level-window.js";
import { afterEach, beforeEach, describe, expect, it } from "vitest";

import { CONVERSATION_DRAWN_ATTRIBUTE } from "../../src/feed/conversation-drawn.js";
import { FOCUS_LEFT_EMACS, connectToHost, type HostLink, type PendingPageCall } from "../../src/host/embed.js";
import { HOST_CHANNEL, type PageToHost } from "../../src/host/protocol.js";
import { createPresence, type PresenceSource } from "../../src/presence.js";
import { createFocusLeft, FOCUS_LEFT_COMPOSER, type FocusLeftSource } from "../../src/focus-left.js";
import { captureLogRecords, type LogCapture } from "../log-capture.js";
import { createWebhostPresses, type WebhostPressSource } from "../../src/webhost-pressed.js";
import { createSidebarOffset, type SidebarOffsetSource } from "../../src/host/sidebar-offset.js";
import { responseHighlightWords } from "../../src/feed/response-highlight.js";

let pageWin: Window;
let pageDoc: Document;
let presence: PresenceSource;
let quiet: QuietSource;
let levelWindow: LevelWindow;
let clock: number;
let editorIngress: EditorIngressView;
let editorNotices: EditorNotices;
let focusLeft: FocusLeftSource;
let slots: number[];
let admissions: boolean[] = [];
let sidebarOffset: SidebarOffsetSource;
let webhostPresses: WebhostPressSource;
let presses: number;
let leftFor: string[];
let link: HostLink | null;
let received: PageToHost[];
let capture: LogCapture;

/**
 * A stand-in for the page's own window in its Emacs web view: it carries the
 * `agentRepl` script message handler Emacs registers on every web view, which
 * records what the page posts. The page's DOCUMENT is the test's real one.
 */
function pageWindow(pending?: PendingPageCall[]): Window {
  const target = new EventTarget();
  return Object.assign(target, {
    getSelection: () => window.getSelection(),
    webkit: {
      messageHandlers: {
        agentRepl: {
          postMessage: (body: string) => {
            received.push(JSON.parse(body) as PageToHost);
          },
        },
      },
    },
    ...(pending === undefined ? {} : { __agentReplPagePending: pending }),
  }) as unknown as Window;
}

/** Posts are recorded synchronously by the stand-in handler. */
async function delivered(): Promise<void> {
  await Promise.resolve();
}

/** Hand the page DATA as Emacs's script does; answers the page's answer, parsed. */
function fromHost(data: unknown): { op: string; outcome: string; kind?: string; notes: unknown[] } {
  const endpoint = pageWin.agentReplPage;
  if (endpoint === undefined) throw new Error("the page handed Emacs no endpoint");
  return JSON.parse(endpoint.post(data)) as { op: string; outcome: string; kind?: string; notes: unknown[] };
}

/** Connect a page over WIN with the suite's sources. */
function connect(win: Window): HostLink | null {
  return connectToHost({
    doc: pageDoc,
    win,
    presence,
    quiet,
    levelWindow,
    editorIngress,
    editorNotices,
    focusLeft,
    webhostPresses,
    gateSlot: (pixels) => slots.push(pixels),
    gateAdmitted: (admitted) => admissions.push(admitted),
    sidebarOffset,
  });
}

async function operations(): Promise<string[]> {
  capture.logger.flush();
  await Promise.resolve();
  return capture.sent.map((record) => record.operation);
}

beforeEach(() => {
  capture = captureLogRecords("debug");
  received = [];
  pageWin = pageWindow();
  pageDoc = document;
  quiet = createQuiet();
  presence = createPresence(pageDoc, true, quiet);
  editorIngress = createEditorIngressView();
  editorNotices = createEditorNotices();
  focusLeft = createFocusLeft(pageWin, presence);
  slots = [];
  admissions = [];
  sidebarOffset = createSidebarOffset();
  webhostPresses = createWebhostPresses();
  presses = 0;
  webhostPresses.onPressed(() => {
    presses += 1;
  });
  leftFor = [];
  focusLeft.onLeft((why) => leftFor.push(why));
  clock = 1_000_000;
  levelWindow = new LevelWindow({ level: "info", untilMs: null }, () => clock);
  link = connect(pageWin);
});

afterEach(() => {
  link?.dispose();
  focusLeft.dispose();
  presence.dispose();
  pageDoc.documentElement.removeAttribute(CONVERSATION_DRAWN_ATTRIBUTE);
  pageDoc.documentElement.removeAttribute("style");
  pageDoc.body.replaceChildren();
});

describe("joining", () => {
  it("answers no link for a page in no Emacs web view", () => {
    // Act
    const none = connect(window);

    // Assert
    expect([none, window.agentReplPage]).toEqual([null, undefined]);
  });

  it("hands Emacs its endpoint", () => {
    expect(typeof pageWin.agentReplPage?.post).toBe("function");
  });

  it("says hello to Emacs", async () => {
    // Act
    await delivered();

    // Assert
    expect(received).toContainEqual({ channel: HOST_CHANNEL, kind: "hello" });
  });

  it("runs the calls Emacs queued before it connected, in order, after its hello", async () => {
    // Arrange
    link?.dispose();
    received = [];
    const answers: unknown[] = [];
    const queued: PendingPageCall[] = [
      (page) => answers.push(page.post({ channel: HOST_CHANNEL, kind: "presence", shown: true })),
      (page) => answers.push(page.post({ channel: HOST_CHANNEL, kind: "quiet", quiet: true })),
    ];
    const win = pageWindow(queued);

    // Act
    link = connect(win);

    // Assert
    expect([presence.shown(), quiet.quiet(), answers.length, received[0]?.kind, win.__agentReplPagePending]).toEqual([
      true,
      true,
      2,
      "hello",
      undefined,
    ]);
  });

  it("takes its endpoint back once disposed", () => {
    // Act
    link?.dispose();
    link = null;

    // Assert
    expect(pageWin.agentReplPage).toBeUndefined();
  });

  it("records that it joined its host", async () => {
    expect(await operations()).toContain("page.host-joined");
  });
});

describe("presence", () => {
  it("takes the host showing it", () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "presence", shown: true });

    // Assert
    expect(presence.shown()).toBe(true);
  });

  it("hands the presence the start of the switch that showed it", () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "presence", shown: true, switchStartedAtMs: 1_700_000_000_123 });

    // Assert
    expect(presence.switchStartedAt()).toBe(1_700_000_000_123);
  });

  it("hands the presence the start of the reload that loaded it, shown or not", () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "presence", shown: false, reloadStartedAtMs: 1_700_000_000_500 });

    // Assert
    expect(presence.reloadStartedAt()).toBe(1_700_000_000_500);
  });

  it("hands the presence the start of the daemon change that preceded its load, shown or not", () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "presence", shown: false, downtimeStartedAtMs: 1_700_000_000_400 });

    // Assert
    expect(presence.downtimeStartedAt()).toBe(1_700_000_000_400);
  });

  it("records the host showing it at info", async () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "presence", shown: true });

    // Assert
    await operations();
    expect(capture.sent.find((r) => r.operation === "page.host-presence")?.level.case).toBe("info");
  });

  it("records nothing when the host repeats what it said", async () => {
    // Arrange
    fromHost({ channel: HOST_CHANNEL, kind: "presence", shown: false });

    // Act / Assert
    expect(await operations()).not.toContain("page.host-presence");
  });

  it("answers Emacs that it applied a message, naming its kind", () => {
    // Act
    const answer = fromHost({ channel: HOST_CHANNEL, kind: "presence", shown: true });

    // Assert
    expect([answer.op, answer.outcome, answer.kind]).toEqual(["post", "applied", "presence"]);
  });

  it("answers Emacs a message it cannot read as unreadable, with a note", () => {
    // Act
    const answer = fromHost({ channel: HOST_CHANNEL, kind: "teleport" });

    // Assert
    expect([answer.outcome, answer.notes.length]).toEqual(["unreadable", 1]);
  });

  it("records a host message from another build at info", async () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "teleport" });

    // Assert
    await operations();
    const record = capture.sent.find((r) => r.operation === "page.host-message-unreadable");
    expect(record?.level.case).toBe("info");
  });
});


describe("dismissing the overlays over the feed", () => {
  /** Register an overlay with the page's dismissal, recording each close's cause into CAUSES. */
  function standing(name: string, causes: string[], open = true): () => void {
    const box = pageDoc.createElement("div");
    pageDoc.body.append(box);
    let stands = open;
    return overlayDismissal(pageDoc).register(
      boxedOverlay(name, box, (cause) => {
        if (!stands) return false;
        stands = false;
        causes.push(cause);
        return true;
      }),
    );
  }

  it("closes every standing overlay when the host asks", () => {
    // Arrange
    const causes: string[] = [];
    const stops = [standing("news-digest", causes), standing("image-overlay", causes)];

    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "dismissOverlays" });

    // Assert
    expect(causes).toHaveLength(2);
    for (const stop of stops) stop();
  });

  it("records a request with no overlay standing at debug", async () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "dismissOverlays" });

    // Assert
    await operations();
    expect(capture.sent.find((r) => r.operation === "page.host-dismiss-overlays-none")?.level.case).toBe("debug");
  });
});

describe("Emacs moving its focus", () => {
  it("tells the page's focus-left signal that Emacs moved its focus", () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "focusMoved", cause: "window" });

    // Assert
    expect(leftFor).toEqual([FOCUS_LEFT_EMACS]);
  });

  it("tells the page's focus-left signal that the composer was used", () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "focusMoved", cause: "composer" });

    // Assert
    expect(leftFor).toEqual([FOCUS_LEFT_COMPOSER]);
  });
});

describe("the lid-closed quiet state", () => {
  it.each([true, false])("sets the page's quiet state to %s", (value) => {
    // Arrange
    if (!value) quiet.set(true);

    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "quiet", quiet: value });

    // Assert
    expect(quiet.quiet()).toBe(value);
  });
});

describe("its gate band's slot", () => {
  it("hands the slot Emacs told to the page's gate dock", () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "gateDock", pixels: 120 });

    // Assert
    expect(slots).toEqual([120]);
  });
});

describe("its gate's admission", () => {
  it("starts withdrawn, Emacs's composer being on screen until it says otherwise", () => {
    expect(admissions).toEqual([false]);
  });

  it.each([true, false])("hands %s from Emacs to the page's gate dock", (admitted) => {
    // Arrange
    admissions = [];

    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "gateAdmitted", admitted });

    // Assert
    expect(admissions).toEqual([admitted]);
  });
});

describe("the sidebar's offset", () => {
  it("hands the offset Emacs told to the page's sidebar offset", () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "sidebarOffset", pixels: -24 });

    // Assert
    expect(sidebarOffset.pixels()).toBe(-24);
  });
});

describe("the page's held response highlight", () => {
  it("tells the host the words the page holds highlighted", async () => {
    // Act
    responseHighlightWords(pageDoc, "entropy");
    await delivered();

    // Assert
    expect(received).toContainEqual({ channel: HOST_CHANNEL, kind: "responseHighlight", words: "entropy" });
  });

  it("tells the host once the page holds none", async () => {
    // Act
    responseHighlightWords(pageDoc, null);
    await delivered();

    // Assert
    expect(received).toContainEqual({ channel: HOST_CHANNEL, kind: "responseHighlight", words: null });
  });

  it("tells the host nothing once disposed", async () => {
    // Arrange
    link?.dispose();
    link = null;
    received.length = 0;

    // Act
    responseHighlightWords(pageDoc, "entropy");
    await delivered();

    // Assert
    expect(received).toEqual([]);
  });
});

describe("the reader pressing the webhost", () => {
  it("tells the page's webhost-press signal", () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "webhostPressed" });

    // Assert
    expect(presses).toBe(1);
  });
});

describe("reported facts", () => {
  it("reports a conversation drawn after it joined", async () => {
    // Act
    pageDoc.documentElement.setAttribute(CONVERSATION_DRAWN_ATTRIBUTE, "page");

    // Assert
    await delivered();
    expect(received).toContainEqual({ channel: HOST_CHANNEL, kind: "drawn", what: "page" });
  });

  it("reports a conversation already drawn when it joins", async () => {
    // Arrange
    link?.dispose();
    pageDoc.documentElement.setAttribute(CONVERSATION_DRAWN_ATTRIBUTE, "refused");
    received = [];

    // Act
    link = connect(pageWin);

    // Assert
    await delivered();
    expect(received).toContainEqual({ channel: HOST_CHANNEL, kind: "drawn", what: "refused" });
  });

  it("reports its selection when it changes", async () => {
    // Act
    pageDoc.dispatchEvent(new Event("selectionchange"));

    // Assert
    await delivered();
    expect(received.some((m) => m.kind === "selection")).toBe(true);
  });

  it("reports a text field taking the keyboard", async () => {
    // Arrange
    const input = pageDoc.createElement("input");
    pageDoc.body.append(input);

    // Act
    input.dispatchEvent(new FocusEvent("focusin", { bubbles: true }));

    // Assert
    await delivered();
    expect(received).toContainEqual({ channel: HOST_CHANNEL, kind: "editing", editing: true });
  });

  it("reports the keyboard leaving its text fields", async () => {
    // Arrange
    const input = pageDoc.createElement("input");
    const button = pageDoc.createElement("button");
    pageDoc.body.append(input, button);
    input.dispatchEvent(new FocusEvent("focusin", { bubbles: true }));

    // Act
    input.dispatchEvent(new FocusEvent("focusout", { bubbles: true, relatedTarget: button }));

    // Assert
    await delivered();
    expect(received).toContainEqual({ channel: HOST_CHANNEL, kind: "editing", editing: false });
  });

  it("reports nothing about the keyboard while it stays out of text fields", async () => {
    // Arrange
    const button = pageDoc.createElement("button");
    pageDoc.body.append(button);

    // Act
    button.dispatchEvent(new FocusEvent("focusin", { bubbles: true }));

    // Assert
    await delivered();
    expect(received.some((m) => m.kind === "editing")).toBe(false);
  });

  it("reports nothing once disposed", async () => {
    // Arrange
    await delivered();
    link?.dispose();
    link = null;
    received = [];

    // Act
    pageDoc.dispatchEvent(new Event("selectionchange"));

    // Assert
    await delivered();
    expect(received).toEqual([]);
  });
});

describe("the editor's composer notice", () => {
  it("hands the notice to the footer's notices, stamped with its arrival", () => {
    // Arrange
    const before = Date.now();

    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "editorNotice", text: "send: no daemon connection" });

    // Assert
    const notice = editorNotices.current();
    expect(notice?.text).toBe("send: no daemon connection");
    expect(notice?.atMs).toBeGreaterThanOrEqual(before);
    expect(notice?.atMs).toBeLessThanOrEqual(Date.now());
  });
});

describe("the editor's held-prompt ingress", () => {
  const said = { content: { blocks: [{ text: { text: "sent offline" } }] } };

  it("hands the editor's entries to the held section, decoded", () => {
    // Act
    fromHost({
      channel: HOST_CHANNEL,
      kind: "heldIngress",
      entries: [{ key: "k-1", queuedAt: "2026-10-20T15:18:02.227Z", said }],
    });

    // Assert
    const [entry] = editorIngress.entries();
    expect([entry?.key, entry?.queuedAtMs, entry?.said.content?.blocks[0]?.block.value]).toEqual([
      "k-1",
      Date.parse("2026-10-20T15:18:02.227Z"),
      expect.objectContaining({ text: "sent offline" }),
    ]);
  });

  it("leaves out an entry whose said is no UserSaid, as an error naming its key", async () => {
    // Act
    fromHost({
      channel: HOST_CHANNEL,
      kind: "heldIngress",
      entries: [
        { key: "k-bad", queuedAt: "2026-10-20T15:18:02Z", said: { words: "hi" } },
        { key: "k-1", queuedAt: "2026-10-20T15:18:03Z", said },
      ],
    });

    // Assert
    expect(editorIngress.entries().map((e) => e.key)).toEqual(["k-1"]);
    expect(await operations()).toContain("page.held-ingress-undecodable");
  });
});

describe("the host's log level", () => {
  it("opens the page's window until the end the host names", () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "logLevel", level: "debug", untilMs: clock + 60_000 });

    // Assert
    expect([levelWindow.level(), levelWindow.allows("debug").allowed]).toEqual(["debug", true]);
  });

  it("records the window it opened", async () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "logLevel", level: "debug", untilMs: clock + 60_000 });

    // Assert
    expect(await operations()).toContain("webapp.log.level-window");
  });

  it("closes the page's window on info", () => {
    // Arrange
    fromHost({ channel: HOST_CHANNEL, kind: "logLevel", level: "debug", untilMs: clock + 60_000 });

    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "logLevel", level: "info", untilMs: null });

    // Assert
    expect(levelWindow.level()).toBe("info");
  });

  it("leaves the page at info for a window that already ended", () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "logLevel", level: "debug", untilMs: clock - 1 });

    // Assert
    expect(levelWindow.level()).toBe("info");
  });

  it("refuses at error a window longer than a level may last, staying at info", async () => {
    // Act
    fromHost({ channel: HOST_CHANNEL, kind: "logLevel", level: "debug", untilMs: clock + 600_000 });

    // Assert
    capture.logger.flush();
    await Promise.resolve();
    const refused = capture.sent.find((record) => record.operation === "webapp.log.level-window" && record.level.case === "error");
    expect([levelWindow.level(), refused !== undefined]).toEqual(["info", true]);
  });
});
