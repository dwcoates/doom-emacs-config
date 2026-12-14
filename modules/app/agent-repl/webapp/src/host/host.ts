/**
 * host — THE ONE WEB VIEW EMACS SHOWS, holding every workspace's page.
 *
 * Emacs keeps exactly one WKWebView on screen, at this page, and asks it to
 * hold one iframe per open workspace (`ensure`), to show the one the user
 * stands in (`show`), and to drop one whose workspace finished (`remove`). Why
 * one web view instead of one per workspace is protocol.ts's account: an
 * iframe of a page on screen is never suspended, so every workspace page is
 * live and current before the user ever switches to it.
 *
 * EMACS OWNS THE DESIRED STATE; THIS PAGE APPLIES IT. Every call states an end
 * state (this workspace's page is at this URL; this one is shown; this one's
 * input window paints this color), so calling again is harmless, and a page
 * that reloads is handed the state it lost the moment it says hello.
 *
 * EVERY CALL ANSWERS. Emacs reads each answer back and records it, which is
 * how what this module does reaches the logs: an answer names the call, the
 * workspace, the outcome, and any notes the host made since the last answer
 * (a message it could not read, say). Answers are JSON strings because that
 * is what a script evaluation can hand Emacs. (The webhost's services have a
 * daemon connection and a logger of their own, host/services.ts; this module
 * applies Emacs's calls and uses neither.)
 *
 * THE SIDEBAR IS NOT HERE. It is a web view of its own, in an Emacs window
 * beside the host's (host/sidebar-page.ts). This module ends the pages above
 * the gate band of the page on screen.
 */
import { focusLeftReason, focusMovedCause, pageFocusLeft, type FocusLeftSource } from "../focus-left.js";
import { pageQuiet, type QuietSource } from "../quiet.js";
import { endPage } from "../page-teardown.js";
import {
  parseWindowLevel,
  type AppliedLevel,
  type LevelWindow,
  type WindowLevel,
} from "../../../agent-shim/logging/ts/level-window.js";
import { selectedText } from "../selection.js";
import {
  type HeldIngressWireEntry,
  HOST_CHANNEL,
  onHostChannel,
  parseHeldIngressEntry,
  parsePageToHost,
  type DrawnWhat,
  type HostToPage,
  type PageToHost,
} from "./protocol.js";
import { isDaemonOrigin, type DaemonOrigin } from "../rpc/daemon-origin.js";
import { createListeners } from "../listeners.js";
import { overlayDismissal } from "../overlay/dismiss.js";
import { createCallAnswers } from "./answers.js";
import { nextFrame } from "../frame.js";

/** What the host needs from its environment, injectable for tests. */
export interface HostEnv {
  readonly doc: Document;
  readonly win: Window;
  /** The webhost's lid-closed quiet state (`setQuiet`); the document's own when omitted. */
  readonly quiet?: QuietSource;
  /** Where the workspace iframes go; the document's body when omitted. */
  readonly frames?: HTMLElement;
  /** The webhost's own live log threshold, which `setLogLevel` raises. */
  readonly level: LevelWindow;
  /** Epoch ms now; the default is the document's clock. */
  readonly now?: () => number;
  /** An element's laid-out box; `getBoundingClientRect` when omitted. */
  readonly measure?: (element: Element) => { width: number; height: number };
  /** The daemon the webhost's own calls go to (`setDaemon` moves it). */
  readonly daemon: DaemonOrigin;
  /** Run FN at the next animation frame; `nextFrame` when omitted. */
  readonly frame?: (fn: () => void) => void;
  /**
   * The webhost document's own focus-left signal, which `focusMoved` fires as
   * well as telling every page, so the webhost's own layers let go of what
   * they raised; the document's own when omitted.
   */
  readonly focusLeft?: FocusLeftSource;
}

/** One workspace's page, and everything the host knows and holds for it. */
interface Frame {
  readonly id: string;
  url: string;
  readonly iframe: HTMLIFrameElement;
  /** The editor's held-prompt ingress entries for the workspace; null until stated. */
  heldIngress: readonly HeldIngressWireEntry[] | null;
  /** Facts the page pushed, which Emacs reads back. Reset when it reloads. */
  drawn: DrawnWhat | null;
  selection: { text: string | null; focused: boolean };
  /** The words of a final response the page holds highlighted, or null. */
  highlight: string | null;
  editing: boolean;
  /**
   * Whether the page now in the frame has said hello, so a message posted to
   * it is heard. False from a load or navigation until its hello.
   */
  attached: boolean;
  /**
   * The start of the user's switch to this page (switchStartedAtMs) while
   * the page that must measure it has not said hello yet: handed over with
   * the presence its hello replays, then forgotten.
   */
  pendingSwitchStartedAtMs: number | null;
  /**
   * When the reload that loads the page now in the frame began
   * (reloadStartedAtMs), while that page has not said hello yet: handed over
   * with the presence its hello replays, then forgotten. Null for a page no
   * reload loaded.
   */
  pendingReloadStartedAtMs: number | null;
  /**
   * When Emacs found the workspace's host stream taken by a daemon change
   * (downtimeStartedAtMs), while the page now in the frame has not said hello
   * yet: handed over with the presence its hello replays, then forgotten.
   */
  pendingDowntimeStartedAtMs: number | null;
}

/** A page held back until the user asks for it (`Host.holdBack`). */
export interface HeldBackPage {
  readonly id: string;
  readonly dir: string;
}

/** The host's API, as Emacs calls it through `window.agentReplHost`. */
export interface Host {
  /**
   * Hold workspace ID's page at URL: create it, re-point it, or leave it.
   * Given a LANE, a page created now loads only once every page loading
   * before it in that lane has drawn (see `createHost`'s pacing), or at once
   * if it is shown first. Without one it loads at once. A page re-pointed
   * at a new URL loads at once in a fresh frame, whatever LANE says.
   * RELOAD_STARTED_AT_MS is when the reload that asks for the page began
   * (the presence message's reloadStartedAtMs), null when no reload asks: it
   * is handed to a page this call loads, and to nothing else.
   */
  ensure(
    id: string,
    url: string,
    lane?: string | null,
    reloadStartedAtMs?: number | null,
    downtimeStartedAtMs?: number | null,
  ): string;
  /**
   * Show workspace ID's page and hide every other. SWITCH_STARTED_AT_MS is
   * when the user's switch that asked for it began (the presence message's
   * switchStartedAtMs), null when the show is not a switch the user made.
   */
  show(id: string, switchStartedAtMs?: number | null): string;
  /** Tell LISTENER the id of every page shown from now on; answers the stop. */
  onShown(listener: (id: string) => void): () => void;
  /**
   * Hold workspace ID's page back until the user asks for it: while ID is
   * shown with no page, the webhost draws a load button in its place
   * (host/load-button.ts), whose click asks Emacs for the page. DIR completes
   * the workspace ref the button's call names. `ensure` for ID, or its
   * `remove`, ends the hold. Answers `held-back`.
   */
  holdBack(id: string, dir: string): string;
  /**
   * Tell LISTENER the held-back page shown now, or null for none, at once and
   * at every change; answers the stop.
   */
  onHeldBackShown(listener: (shown: HeldBackPage | null) => void): () => void;
  /** Drop workspace ID's page. */
  remove(id: string): string;
  /**
   * Point the webhost's own daemon calls (its services') at ORIGIN, the
   * daemon its workspaces moved to: a handover no longer reloads the
   * webhost. Answers `retargeted`, `unchanged`, or `refused` for anything
   * that is not an http origin.
   */
  setDaemon(origin: string): string;
  /**
   * Load workspace ID's page again from its URL. RELOAD_STARTED_AT_MS is when
   * the reload began, handed to the page it loads.
   */
  reload(id: string, reloadStartedAtMs?: number | null, downtimeStartedAtMs?: number | null): string;
  /**
   * Record the slot workspace ID's gate takes: the input window's height. The
   * webhost draws the gate (host/gate.ts), so the slot is kept whether or not
   * ID's page is loaded, until ID's page is removed, and answers `kept`.
   */
  setGateDock(id: string, pixels: number): string;
  /** Tell LISTENER every slot recorded from now on; answers the stop. */
  onGateSlot(listener: (id: string, pixels: number) => void): () => void;
  /**
   * Record how far below the host's own top the sidebar's window starts, in
   * pixels (negative when it starts above): Emacs measures both windows. A row
   * at height Y in the sidebar stands at Y plus this in the host, where its
   * panel is drawn (sidebar-popups.ts). A value that is not a finite number is
   * refused. Answers `kept`.
   */
  setSidebarOffset(pixels: number): string;
  /** Tell LISTENER the sidebar's offset now and at every change; answers the stop. */
  onSidebarOffset(listener: (pixels: number) => void): () => void;
  /** Tell LISTENER every press the reader makes inside a workspace page; answers the stop. */
  onPagePressed(listener: (id: string) => void): () => void;
  /**
   * Ask the shown page to close every overlay over its feed, for a dismiss
   * key pressed outside it (the webhost's own document, the sidebar).
   * Answers `none` while no page is shown.
   */
  dismissShownOverlays(): string;
  /**
   * Tell ID's page the editor's held-prompt ingress entries for its
   * workspace, the whole list. An entry that is not one (host/protocol.ts
   * `parseHeldIngressEntry`) refuses the call whole, answered `refused`.
   */
  setHeldIngress(id: string, entries: unknown): string;
  /**
   * Hand ID's page a notice from the editor's composer, which its footer
   * draws as a transient line. An empty or non-string TEXT is refused.
   */
  showEditorNotice(id: string, text: unknown): string;
  /** Ask ID's page to close every overlay over its feed (overlay/dismiss.ts), its news digest among them. */
  dismissOverlays(id: string): string;
  /**
   * Tell every page Emacs moved its focus over CAUSE (`window`: the selected
   * window changed, or the frame lost the focus; `composer`: the user typed
   * or clicked in the composer), so each lets go of what the pointer raised.
   * A CAUSE that names none is refused; an absent one is `window`.
   */
  focusMoved(cause?: unknown): string;
  /**
   * Tell the webhost and every page whether persistent wifi's lid-closed
   * quiet state stands (quiet.ts). A QUIET that is not a boolean is refused.
   * Answers `quiet`, `unquiet`, or `refused`.
   */
  setQuiet(quiet: unknown): string;
  /** Whether ID's page has drawn its conversation. */
  drawn(id: string): string;
  /**
   * End every page and then the webhost's own, for the reload Emacs is about
   * to make: each page's frame is removed, which ends its document now (its
   * `pagehide` aborts its requests), so no stream of a page the reload tears
   * down is read as a cut link. Answers `retired` with how many pages ended.
   */
  retireAll(): string;
  /** The shown page's selection and focus. */
  selection(): string;
  /** Whether a text field of the shown page holds the keyboard. */
  editing(): boolean;
  /** Every workspace id the host holds a page for. */
  ids(): string;
  /**
   * Record at LEVEL, the webhost and every page, until UNTILMS (epoch ms): a
   * log level window, replayed to a page that loads before it ends. Info, with
   * no end, closes it. A profiling session calls it from Emacs.
   */
  setLogLevel(level: string, untilMs: number | null): string;
  /** Stop listening and drop every page. */
  dispose(): void;
}

/**
 * How long a page loading in turn may take to say it has drawn before the
 * next one in its lane starts anyway: a page that never says so is recorded
 * at warn, and the pages after it are not held behind it.
 */
export const IN_TURN_BOUND_MS = 10_000;

/**
 * How long a shown page's replacement may take to say it has drawn before it
 * is shown as it is. A replacement is a handover's re-pointed page, so it
 * draws only once the successor has adopted its workspace: what this bounds
 * is that adoption and the draw after it, never a page's boot alone, so it is
 * not `IN_TURN_BOUND_MS`. Emacs measured the adoption from each `reattach` to
 * its `adopted` over the twelve handovers of 2026-11-14 and 2026-11-15 (p90
 * 3.5 to 11.1s, the worst 13.6s; `agent-repl-host-adopt-timeout-seconds`),
 * and the draw after it took 1.0s on the 2026-11-16 01:20 deploy, where the
 * 10s in-turn bound fired on a shown page 1.1s before it drew (adopted after
 * 10.6s). 30s is a little over twice the worst adoption and its draw.
 */
export const REPLACEMENT_BOUND_MS = 30_000;

/** One lane of pages loaded in turn: its queue, oldest first, and the page in flight. */
interface Lane {
  readonly name: string;
  readonly waiting: string[];
  loading: string | null;
  /** The bound on `loading` (`IN_TURN_BOUND_MS`). */
  bound: number | null;
}

/** The class every workspace iframe wears; the stylesheet stacks them. */
const FRAME_CLASS = "workspace-frame";
/** The attribute naming the workspace an iframe holds. */
export const FRAME_WORKSPACE_ATTRIBUTE = "data-workspace-id";
/** The attribute an iframe wears while its page has a bubble expanded over the window. */
export const FRAME_OVERLAY_ATTRIBUTE = "data-bubble-overlay";
/** The attribute the shown iframe wears. */
export const FRAME_SHOWN_ATTRIBUTE = "data-shown";

/** The longest a run of notes grows before the oldest are dropped. */
const NOTE_LIMIT = 50;

/** Build the host over ENV and start listening to its pages. */
export function createHost(env: HostEnv): Host {
  const { doc, win } = env;
  const atNextFrame = env.frame ?? nextFrame;
  const focusLeft = env.focusLeft ?? pageFocusLeft();
  const quiet = env.quiet ?? pageQuiet(doc);
  const frames = new Map<string, Frame>();
  const frameParent = env.frames ?? doc.body;
  let shownId: string | null = null;
  const now = env.now ?? Date.now;
  /** The log level window every page is told, while one stands. */
  let logLevel: { level: WindowLevel; untilMs: number } | null = null;
  /**
   * PAGES LOADED IN TURN load one after another in their LANE, each once the
   * one before it has drawn (owner rulings, 2026-10-17). Every page booting at
   * once after a host load stalled the web process for up to 1.8s; a fixed gap
   * between them is too slow on an idle machine and lets them pile up on a hot
   * one. Pacing on the page's own `drawn` is as fast as the machine allows.
   * The lanes run side by side, so as many pages load at once as there are
   * lanes: Emacs hands the pages after the current workspace to one and those
   * before it to another, each nearest first.
   */
  const lanes = new Map<string, Lane>();
  /**
   * THE SHOWN PAGE STAYS ON SCREEN UNTIL ITS REPLACEMENT HAS DRAWN. A page
   * re-pointed while it is shown (a handover moving its workspace to the
   * successor) loads in a hidden frame of its own, its replacement, and the
   * two change places when the replacement says it has drawn, so the person
   * looking at the page never sees it blank. Keyed by workspace id; the
   * bound is `REPLACEMENT_BOUND_MS`, after which the replacement is shown drawn
   * or not, so a replacement that never draws cannot hold a dead page on
   * screen.
   */
  const incoming = new Map<string, { fresh: Frame; bound: number }>();
  /** How far below the host's top the sidebar's window starts, as Emacs last measured it. */
  let sidebarOffset = 0;
  /** Who is told every sidebar offset Emacs records: the popup layer. */
  const sidebarOffsets = createListeners<[number]>();
  /** Who is told every press inside a page (`onPagePressed`): the popup layer. */
  const pagePresses = createListeners<[string]>();
  /**
   * A DISMISS KEY ANYWHERE CLOSES EVERY OVERLAY OVER THE FEED
   * (overlay/dismiss.ts): one pressed in a page closes this document's own
   * (the sidebar's popups, sidebar-popups.ts), and one pressed here asks the
   * shown page to close its (`dismissShownOverlays`).
   */
  const dismissal = overlayDismissal(doc);
  /** Who is told every page shown (`onShown`): the webhost's gate. */
  const shownListeners = createListeners<[string]>();
  /**
   * THE PAGES HELD BACK UNTIL THE USER ASKS (`holdBack`), each id's dir: a
   * cold-gated workspace's, which Emacs does not load on its show.
   */
  const heldBack = new Map<string, string>();
  /** Who is told the held-back page shown (`onHeldBackShown`): the load button. */
  const heldBackListeners = createListeners<[HeldBackPage | null]>();
  /** The held-back page shown now, last told; null for none. */
  let heldBackShown: HeldBackPage | null = null;
  /** Tell the load button the held-back page shown now, when it changed. */
  const syncHeldBackShown = (): void => {
    const dir = shownId === null || frames.has(shownId) ? undefined : heldBack.get(shownId);
    const next = shownId === null || dir === undefined ? null : { id: shownId, dir };
    if (next?.id === heldBackShown?.id && next?.dir === heldBackShown?.dir) return;
    heldBackShown = next;
    heldBackListeners.notify(next);
  };
  /** Who is told every gate slot Emacs records (`onGateSlot`): the webhost's gate. */
  const gateSlots = createListeners<[string, number]>();
  /** Every gate slot Emacs recorded, by workspace id. */
  const slots = new Map<string, number>();
  const { note, answer } = createCallAnswers(NOTE_LIMIT);

  const post = (frame: Frame, message: HostToPage): void => {
    const target = frame.iframe.contentWindow;
    // A page not yet attached has no window; it says hello once it boots and
    // is handed everything then.
    if (target === null) return;
    target.postMessage(message, "*");
  };

  const presenceOf = (
    frame: Frame,
    switchStartedAtMs: number | null = null,
    reloadStartedAtMs: number | null = null,
    downtimeStartedAtMs: number | null = null,
  ): HostToPage => ({
    channel: HOST_CHANNEL,
    kind: "presence",
    shown: frame.id === shownId,
    ...(switchStartedAtMs === null ? {} : { switchStartedAtMs }),
    ...(reloadStartedAtMs === null ? {} : { reloadStartedAtMs }),
    ...(downtimeStartedAtMs === null ? {} : { downtimeStartedAtMs }),
  });

  /** Tell every page MESSAGE. */
  const broadcast = (message: HostToPage): void => {
    for (const frame of frames.values()) post(frame, message);
  };

  const sendState = (frame: Frame): void => {
    // A SWITCH THE PAGE MISSED WHILE IT LOADED is handed over once, here.
    const switchStartedAtMs = frame.id === shownId ? frame.pendingSwitchStartedAtMs : null;
    frame.pendingSwitchStartedAtMs = null;
    // SO IS THE RELOAD THAT LOADED IT, shown or not: the page decides, once it
    // has drawn, whether anyone saw it blank.
    const reloadStartedAtMs = frame.pendingReloadStartedAtMs;
    frame.pendingReloadStartedAtMs = null;
    const downtimeStartedAtMs = frame.pendingDowntimeStartedAtMs;
    frame.pendingDowntimeStartedAtMs = null;
    post(frame, presenceOf(frame, switchStartedAtMs, reloadStartedAtMs, downtimeStartedAtMs));
    if (logLevel !== null && logLevel.untilMs > now()) {
      post(frame, { channel: HOST_CHANNEL, kind: "logLevel", level: logLevel.level, untilMs: logLevel.untilMs });
    }
    if (frame.heldIngress !== null) {
      post(frame, { channel: HOST_CHANNEL, kind: "heldIngress", entries: frame.heldIngress });
    }
    if (quiet.quiet()) post(frame, { channel: HOST_CHANNEL, kind: "quiet", quiet: true });
  };

  /** Start loading FRAME at its URL. */
  const load = (frame: Frame): void => {
    frame.iframe.src = frame.url;
  };

  /** The lane named NAME, made empty the first time it is named. */
  const laneNamed = (name: string): Lane => {
    const known = lanes.get(name);
    if (known !== undefined) return known;
    const lane: Lane = { name, waiting: [], loading: null, bound: null };
    lanes.set(name, lane);
    return lane;
  };

  /** Start LANE's next waiting page, when none of LANE's is loading. */
  const advance = (lane: Lane): void => {
    if (lane.loading !== null) return;
    const next = lane.waiting.shift();
    if (next === undefined) return;
    const frame = frames.get(next);
    if (frame === undefined) {
      advance(lane);
      return;
    }
    lane.loading = next;
    load(frame);
    lane.bound = win.setTimeout(() => {
      note(
        "warn",
        `page ${next} loading in turn in lane ${lane.name} did not say it had drawn within ${IN_TURN_BOUND_MS}ms; the next page starts`,
      );
      finishTurn(next);
    }, IN_TURN_BOUND_MS);
  };

  /** ID's turn is over (it drew, or it is gone): its lane starts the next. */
  const finishTurn = (id: string): void => {
    for (const lane of lanes.values()) {
      if (lane.loading !== id) continue;
      if (lane.bound !== null) win.clearTimeout(lane.bound);
      lane.bound = null;
      lane.loading = null;
      advance(lane);
    }
  };

  /** Take ID out of the lane it waits in; whether it was waiting. */
  const unqueue = (id: string): boolean => {
    for (const lane of lanes.values()) {
      const at = lane.waiting.indexOf(id);
      if (at >= 0) {
        lane.waiting.splice(at, 1);
        return true;
      }
    }
    return false;
  };

  /**
   * End FRAME's document and its place in the lanes: the frame leaves the
   * page, a lane it waited in forgets it, and a lane it was loading in starts
   * its next page. Shared by a removed page and a re-pointed one, which both
   * end the page now in the frame.
   */
  /**
   * THE WINDOWS OF PAGES THIS HOST REMOVED. A page's message can be on its way
   * when its iframe goes -- a replacement swapped in, a reload retiring every
   * page -- and it then arrives from a window no frame names any more. Such a
   * message is the page's last word, read as that at info; a message from a
   * window that never was a page here is still the warning it was.
   *
   * WebKit can dispatch such a message after it detached the window, with a
   * null source no window set can match (2026-11-16: a removed page's
   * `drawn` arrived source=null during a deploy), so the origins of removed
   * pages are kept too: a live page's message always carries its window.
   */
  const removedWindows = new WeakSet<MessageEventSource>();
  const removedOrigins = new Set<string>();

  /** Take FRAME's iframe out of the document, remembering its window and origin. */
  const removeFrame = (frame: Frame): void => {
    const removed = frame.iframe.contentWindow;
    if (removed !== null) removedWindows.add(removed);
    removedOrigins.add(new URL(frame.url).origin);
    frame.iframe.remove();
  };

  /**
   * THE RESTYLE TURNS (host/restyle-turn.ts): a page not shown that has a
   * restyle to run asks for a turn, and ONE page holds the turn at a time; the
   * next is granted only a frame after the last one ended, so each hidden
   * page's restyle gets a frame of its own and none lands in the shown page's.
   * A page's turn is its document's: a page that says hello again (a reload)
   * or leaves gives up its ask and its turn, so a page that is gone never
   * holds the others.
   */
  const restyleQueue: Frame[] = [];
  let restyling: Frame | null = null;
  let restyleFramePending = false;

  /** Grant the next asking page its turn, if no page holds one. */
  const grantRestyle = (): void => {
    if (restyling !== null || restyleFramePending) return;
    const next = restyleQueue.shift();
    if (next === undefined) return;
    restyling = next;
    post(next, { channel: HOST_CHANNEL, kind: "restyleGranted" });
  };

  /** The turn is over: grant the next one a frame from now. */
  const endRestyle = (): void => {
    restyling = null;
    if (restyleFramePending) return;
    restyleFramePending = true;
    atNextFrame(() => {
      restyleFramePending = false;
      grantRestyle();
    });
  };

  /** FRAME's document gave up its ask and its turn (it reloaded, or left). */
  const dropRestyle = (frame: Frame): void => {
    const at = restyleQueue.indexOf(frame);
    if (at >= 0) restyleQueue.splice(at, 1);
    if (restyling === frame) endRestyle();
  };

  const retire = (frame: Frame): void => {
    removeFrame(frame);
    unqueue(frame.id);
    finishTurn(frame.id);
    dropRestyle(frame);
  };

  /** Load ID now if it is still waiting its turn (it is being shown). */
  const loadNow = (frame: Frame): boolean => {
    if (!unqueue(frame.id)) return false;
    load(frame);
    return true;
  };

  const resetFacts = (frame: Frame): void => {
    frame.drawn = null;
    frame.selection = { text: "", focused: false };
    frame.highlight = null;
    frame.editing = false;
  };

  const frameOf = (source: MessageEventSource | null): Frame | null => {
    if (source === null) return null;
    for (const frame of frames.values()) {
      if (frame.iframe.contentWindow === source) return frame;
    }
    for (const { fresh } of incoming.values()) {
      if (fresh.iframe.contentWindow === source) return fresh;
    }
    return null;
  };

  /** Drop ID's replacement, unshown: a later re-point or a removal supersedes it. */
  const dropIncoming = (id: string): void => {
    const waiting = incoming.get(id);
    if (waiting === undefined) return;
    win.clearTimeout(waiting.bound);
    incoming.delete(id);
    removeFrame(waiting.fresh);
    dropRestyle(waiting.fresh);
  };

  /** ID's replacement takes the old page's place, on screen if it is shown. */
  const swapIn = (id: string): void => {
    const waiting = incoming.get(id);
    if (waiting === undefined) return;
    win.clearTimeout(waiting.bound);
    incoming.delete(id);
    const old = frames.get(id);
    frames.set(id, waiting.fresh);
    if (old !== undefined) retire(old);
    applyShown(waiting.fresh, id === shownId);
    post(waiting.fresh, presenceOf(waiting.fresh));
  };

  const take = (frame: Frame, message: PageToHost): void => {
    switch (message.kind) {
      case "hello":
        frame.iframe.removeAttribute(FRAME_OVERLAY_ATTRIBUTE);
        resetFacts(frame);
        frame.attached = true;
        dropRestyle(frame);
        sendState(frame);
        return;
      case "restyleTurn":
        // A page may ask again from inside its own turn (its work raised more):
        // it waits behind the others, as any ask does.
        if (!restyleQueue.includes(frame)) restyleQueue.push(frame);
        grantRestyle();
        return;
      case "restyled":
        if (restyling !== frame) {
          note("warn", `workspace ${frame.id} ended a restyle turn it did not hold`);
          return;
        }
        endRestyle();
        return;
      case "drawn":
        frame.drawn = message.what;
        finishTurn(frame.id);
        if (incoming.get(frame.id)?.fresh === frame) swapIn(frame.id);
        return;
      case "selection":
        frame.selection = { text: message.text, focused: message.focused };
        return;
      case "responseHighlight":
        frame.highlight = message.words;
        return;
      case "editing":
        frame.editing = message.editing;
        return;
      case "bubbleOverlay":
        // The iframe rises above the webhost's layers while its page has a bubble open.
        frame.iframe.toggleAttribute(FRAME_OVERLAY_ATTRIBUTE, message.open);
        return;
      case "pressed":
        pagePresses.notify(frame.id);
        return;
      case "dismissKey":
        dismissal.dismiss(`a dismiss key in workspace ${frame.id}'s page`);
        return;
    }
  };

  const onMessage = (event: MessageEvent): void => {
    if (!onHostChannel(event.data)) return;
    const frame = frameOf(event.source);
    if (frame === null) {
      const removedPage =
        event.source === null ? removedOrigins.has(event.origin) : removedWindows.has(event.source);
      if (removedPage) {
        note("info", `a page this host already removed sent its last host message; it was dropped: ${JSON.stringify(event.data)}`);
        return;
      }
      // THE SOURCE AND ORIGIN SAY WHICH STRANGER IT WAS: a null source is a
      // window WebKit had already detached when the message was dispatched,
      // and the origin names the daemon whose page sent it (2026-10-25: 351
      // of these across a handover whose adopts were retried every 10s, with
      // nothing to tell them apart).
      const source = event.source === null ? "null" : "an unknown window";
      note(
        "warn",
        `a message on the host channel came from no workspace page: source=${source} origin=${JSON.stringify(event.origin)} data=${JSON.stringify(event.data)}`,
      );
      return;
    }
    const message = parsePageToHost(event.data);
    if (message === null) {
      // A PAGE FROM ANOTHER BUILD, which a rollout makes for the moment between
      // re-pointing the pages and reloading the webhost: expected, and over by
      // itself once both run the same build.
      note("info", `workspace ${frame.id} sent a host message this build cannot read: ${JSON.stringify(event.data)}`);
      return;
    }
    take(frame, message);
  };
  win.addEventListener("message", onMessage);
  // A PRESS ON THE WEBHOST'S OWN DOCUMENT (its gate or load button) is a click inside the
  // webapp outside every page, which no page's document sees: every page is
  // told, so it ends what a click on its own background would
  // (webhost-pressed.ts). A press inside a page's iframe never reaches here.
  const onPointerDown = (): void => {
    broadcast({ channel: HOST_CHANNEL, kind: "webhostPressed" });
  };
  doc.addEventListener("pointerdown", onPointerDown, { capture: true });

  const measure = env.measure ?? ((element: Element) => element.getBoundingClientRect());

  /**
   * Show FRAME, or hide it.
   *
   * A HIDDEN PAGE KEEPS THE SIZE IT WAS HIDDEN AT. Every frame fills the web
   * view, and a hidden one is only invisible, so a web view resize (Emacs
   * giving the view a gated workspace's input space) re-laid out every
   * workspace's page: fifteen pages for the one on screen, and a switch into
   * or out of a gated workspace took twice as long (2026-10-16). A frame is
   * fixed at its laid-out size when hidden, and fills the view again when
   * shown, so a resize reaches the page on screen alone, and a page shown at
   * another size takes it as it is shown.
   */
  const applyShown = (frame: Frame, shown: boolean): void => {
    const style = frame.iframe.style;
    if (shown) {
      frame.iframe.setAttribute(FRAME_SHOWN_ATTRIBUTE, "");
      style.removeProperty("width");
      style.removeProperty("height");
      return;
    }
    const box = measure(frame.iframe);
    style.width = `${box.width}px`;
    style.height = `${box.height}px`;
    frame.iframe.removeAttribute(FRAME_SHOWN_ATTRIBUTE);
  };

  /**
   * Give TO everything Emacs told FROM that a page is replayed on hello, and
   * the gate band FROM last reported: a page re-pointed into a fresh frame
   * keeps what the page it replaces held.
   */
  const carryDesiredState = (from: Frame, to: Frame): void => {
    to.heldIngress = from.heldIngress;
  };

  /** A frame for ID at URL, in the page and laid out SHOWN or hidden, not yet loading. */
  const newFrame = (id: string, url: string, shown: boolean): Frame => {
    const iframe = doc.createElement("iframe");
    iframe.className = FRAME_CLASS;
    iframe.setAttribute(FRAME_WORKSPACE_ATTRIBUTE, id);
    iframe.title = id;
    // The page copies to the clipboard (copy.ts), which a cross-origin frame
    // may do only when its embedder allows it.
    iframe.allow = "clipboard-read; clipboard-write";
    const frame: Frame = {
      id,
      url,
      iframe,
      heldIngress: null,
      drawn: null,
      selection: { text: "", focused: false },
      highlight: null,
      editing: false,
      attached: false,
      pendingSwitchStartedAtMs: null,
      pendingReloadStartedAtMs: null,
      pendingDowntimeStartedAtMs: null,
    };
    frameParent.append(iframe);
    // Laid out first, so a frame created hidden is fixed at the size it fills.
    applyShown(frame, shown);
    return frame;
  };

  const create = (id: string, url: string, lane: string | undefined): Frame => {
    const frame = newFrame(id, url, id === shownId);
    frames.set(id, frame);
    if (lane !== undefined) {
      const queue = laneNamed(lane);
      queue.waiting.push(id);
      advance(queue);
    } else {
      load(frame);
    }
    return frame;
  };

  /**
   * Hide PREVIOUS, the page a switch left: off screen, its pending switch
   * start forgotten, and told it is no longer shown. Every switch hides the
   * page it leaves through here, a page's show and a held-back page's alike.
   */
  const hideSwitchedFrom = (previous: Frame): void => {
    applyShown(previous, false);
    previous.pendingSwitchStartedAtMs = null;
    post(previous, presenceOf(previous));
  };

  /**
   * Show ID's held-back page: its load button, in place of a page. The page
   * shown until now is hidden, as any switch hides it.
   */
  const showHeldBack = (id: string): string => {
    if (shownId === id) return answer("show", id, "unchanged");
    const previous = shownId === null ? undefined : frames.get(shownId);
    shownId = id;
    if (previous !== undefined) hideSwitchedFrom(previous);
    syncHeldBackShown();
    // THE SIDEBAR'S HIGHLIGHT MOVES WITH THE SWITCH, page or no page.
    shownListeners.notify(id);
    return answer("show", id, "held-back", { previous: previous?.id ?? null });
  };

  /**
   * Answer OP on ID's page as ACT does it. A replacement waiting to take the
   * page's place (`incoming`) is given the same call, so it comes on screen
   * holding everything the page it replaces was told.
   */
  const withFrame = (op: string, id: string, act: (frame: Frame) => string): string => {
    const frame = frames.get(id);
    if (frame === undefined) return answer(op, id, "absent");
    const outcome = act(frame);
    const waiting = incoming.get(id);
    if (waiting !== undefined) act(waiting.fresh);
    return answer(op, id, outcome);
  };

  const dismissShownOverlays = (): string => {
    if (shownId === null) return answer("dismissShownOverlays", null, "none");
    return withFrame("dismissShownOverlays", shownId, (frame) => {
      post(frame, { channel: HOST_CHANNEL, kind: "dismissOverlays" });
      return "sent";
    });
  };
  const stopDismissKeys = dismissal.onDismissKey(() => {
    dismissShownOverlays();
  });

  return {
    ensure(id, url, lane, reloadStartedAtMs = null, downtimeStartedAtMs = null) {
      const frame = frames.get(id);
      const laneName = lane ?? undefined;
      // A HELD PAGE IS HELD BACK NO LONGER.
      heldBack.delete(id);
      if (frame === undefined) {
        const created = create(id, url, laneName);
        created.pendingReloadStartedAtMs = reloadStartedAtMs;
        created.pendingDowntimeStartedAtMs = downtimeStartedAtMs;
        // A PAGE ASKED FOR WHILE ITS LOAD BUTTON STANDS takes the button's
        // place, and the keyboard with it.
        if (id === shownId) {
          syncHeldBackShown();
          if (doc.hasFocus()) created.iframe.focus();
        }
        const queued = laneName !== undefined && laneNamed(laneName).waiting.includes(id);
        return answer("ensure", id, queued ? "queued" : "created");
      }
      if (frame.url === url && !incoming.has(id)) return answer("ensure", id, "unchanged");
      const pending = incoming.get(id);
      if (pending !== undefined && pending.fresh.url === url) return answer("ensure", id, "unchanged");
      dropIncoming(id);
      if (id === shownId) {
        // THE SHOWN PAGE STAYS UNTIL ITS REPLACEMENT HAS DRAWN (`incoming`).
        const fresh = newFrame(id, url, false);
        carryDesiredState(frame, fresh);
        fresh.pendingReloadStartedAtMs = reloadStartedAtMs;
        fresh.pendingDowntimeStartedAtMs = downtimeStartedAtMs;
        const bound = win.setTimeout(() => {
          note("warn", `page ${id}'s replacement did not say it had drawn within ${REPLACEMENT_BOUND_MS}ms; it is shown as it is`);
          swapIn(id);
        }, REPLACEMENT_BOUND_MS);
        incoming.set(id, { fresh, bound });
        load(fresh);
        return answer("ensure", id, "replacing");
      }
      // A RE-POINTED PAGE IS A NEW PAGE, IN A NEW FRAME, LOADED AT ONCE.
      //
      // Setting the old frame's `src` left its document running until the new
      // one committed, so a page re-pointed while it loaded still booted
      // against the address it was leaving: on the 2026-10-22 11:14 deploy a
      // page the replay had handed the departing daemon's address booted there
      // 140ms after Emacs re-pointed it, and adopted there. Removing the frame
      // ends that document now, so nothing of the old address can run.
      //
      // And a re-point is a handover's move, whose adoption waits on this
      // page calling the successor, so it never waits a lane's turn: the page
      // loads now, and the lane it held or waited in goes on without it, as
      // it does for a removed page.
      retire(frame);
      const fresh = create(id, url, undefined);
      carryDesiredState(frame, fresh);
      fresh.pendingSwitchStartedAtMs = frame.pendingSwitchStartedAtMs;
      fresh.pendingReloadStartedAtMs = reloadStartedAtMs;
      fresh.pendingDowntimeStartedAtMs = downtimeStartedAtMs;
      return answer("ensure", id, "navigated");
    },
    show(id, switchStartedAtMs = null) {
      const next = frames.get(id);
      if (next === undefined) {
        if (!heldBack.has(id)) return answer("show", id, "absent");
        return showHeldBack(id);
      }
      if (shownId === id) return answer("show", id, "unchanged");
      const previous = shownId === null ? undefined : frames.get(shownId);
      shownId = id;
      syncHeldBackShown();
      // A PAGE STILL WAITING ITS TURN loads now: it is the one wanted.
      const jumped = loadNow(next);
      if (previous !== undefined) hideSwitchedFrom(previous);
      applyShown(next, true);
      // A LISTENING PAGE IS TOLD THE SWITCH NOW; one still loading is told
      // with the presence its hello replays.
      if (next.attached) {
        post(next, presenceOf(next, switchStartedAtMs));
      } else {
        next.pendingSwitchStartedAtMs = switchStartedAtMs;
        post(next, presenceOf(next));
      }
      // THE SIDEBAR'S HIGHLIGHT MOVES WITH THE PAGE, in the same turn.
      shownListeners.notify(id);
      // The keyboard follows the page on screen: Emacs focused this web view,
      // so the focus within it moves to the page now shown.
      if (doc.hasFocus()) next.iframe.focus();
      return answer("show", id, "shown", { previous: previous?.id ?? null, ...(jumped ? { jumped: true } : {}) });
    },
    onShown(listener) {
      return shownListeners.add(listener);
    },
    holdBack(id, dir) {
      heldBack.set(id, dir);
      syncHeldBackShown();
      return answer("holdBack", id, "held-back");
    },
    onHeldBackShown(listener) {
      listener(heldBackShown);
      return heldBackListeners.add(listener);
    },
    remove(id) {
      const held = heldBack.delete(id);
      if (held && !frames.has(id)) {
        if (shownId === id) shownId = null;
        syncHeldBackShown();
        return answer("remove", id, "removed");
      }
      return withFrame("remove", id, (frame) => {
        dropIncoming(id);
        frames.delete(id);
        retire(frame);
        if (shownId === id) shownId = null;
        return "removed";
      });
    },
    setDaemon(origin) {
      if (!isDaemonOrigin(origin)) {
        note("warn", `setDaemon was handed ${JSON.stringify(origin)}, which is no daemon origin; the webhost's calls stay where they were`);
        return answer("setDaemon", null, "refused");
      }
      return answer("setDaemon", null, env.daemon.set(origin) ? "retargeted" : "unchanged", { origin });
    },
    reload(id, reloadStartedAtMs = null, downtimeStartedAtMs = null) {
      return withFrame("reload", id, (frame) => {
        // A PAGE BEING REPLACED RELOADS ITS REPLACEMENT, at the URL Emacs last
        // pointed it to, and the shown page stays until that replacement has
        // drawn. Dropping the replacement and reloading the shown frame booted
        // the page against the address it was leaving: on the 2026-10-30
        // 17:35 deploy Emacs re-pointed a shown page at the successor, then
        // reloaded it on every adopt retry, and each reload booted it on the
        // departing daemon (617 boots), so the successor's rendezvous waited
        // for a page that never called and the handover never finished.
        const target = incoming.get(id)?.fresh ?? frame;
        resetFacts(target);
        target.attached = false;
        target.pendingSwitchStartedAtMs = null;
        target.pendingReloadStartedAtMs = reloadStartedAtMs;
        target.pendingDowntimeStartedAtMs = downtimeStartedAtMs;
        load(target);
        return "reloaded";
      });
    },
    setGateDock(id, pixels) {
      slots.set(id, pixels);
      gateSlots.notify(id, pixels);
      return answer("setGateDock", id, "kept");
    },
    onGateSlot(listener) {
      // Emacs's calls run before the webhost's gate starts (main.ts runs the
      // queued calls first), so a new listener is handed every slot kept.
      for (const [id, pixels] of slots) listener(id, pixels);
      return gateSlots.add(listener);
    },
    setSidebarOffset(pixels) {
      if (typeof pixels !== "number" || !Number.isFinite(pixels)) {
        note("warn", `setSidebarOffset was handed ${JSON.stringify(pixels)}, which is no pixel offset; the offset stays ${sidebarOffset}`);
        return answer("setSidebarOffset", null, "refused");
      }
      sidebarOffset = pixels;
      sidebarOffsets.notify(pixels);
      return answer("setSidebarOffset", null, "kept", { pixels });
    },
    onPagePressed(listener) {
      return pagePresses.add(listener);
    },
    dismissShownOverlays,
    onSidebarOffset(listener) {
      listener(sidebarOffset);
      return sidebarOffsets.add(listener);
    },
    setHeldIngress(id, entries) {
      return withFrame("setHeldIngress", id, (frame) => {
        const parsed = Array.isArray(entries) ? entries.map(parseHeldIngressEntry) : null;
        if (parsed === null || !parsed.every((e): e is HeldIngressWireEntry => e !== null)) {
          note("warn", `setHeldIngress was handed entries that are not ingress entries: ${JSON.stringify(entries)}`);
          return "refused";
        }
        frame.heldIngress = parsed;
        post(frame, { channel: HOST_CHANNEL, kind: "heldIngress", entries: parsed });
        return "sent";
      });
    },
    showEditorNotice(id, text) {
      return withFrame("showEditorNotice", id, (frame) => {
        if (typeof text !== "string" || text === "") {
          note("warn", `showEditorNotice was handed a notice that is not text: ${JSON.stringify(text)}`);
          return "refused";
        }
        post(frame, { channel: HOST_CHANNEL, kind: "editorNotice", text });
        return "sent";
      });
    },
    dismissOverlays(id) {
      return withFrame("dismissOverlays", id, (frame) => {
        post(frame, { channel: HOST_CHANNEL, kind: "dismissOverlays" });
        return "sent";
      });
    },
    setQuiet(value) {
      if (typeof value !== "boolean") {
        note("warn", `setQuiet was handed ${JSON.stringify(value)}, which is no boolean`);
        return answer("setQuiet", null, "refused");
      }
      quiet.set(value);
      broadcast({ channel: HOST_CHANNEL, kind: "quiet", quiet: value });
      return answer("setQuiet", null, value ? "quiet" : "unquiet");
    },
    focusMoved(value) {
      const cause = focusMovedCause(value);
      if (cause === null) {
        note("warn", `focusMoved was handed ${JSON.stringify(value)}, which is no cause`);
        return answer("focusMoved", null, "refused");
      }
      broadcast({ channel: HOST_CHANNEL, kind: "focusMoved", cause });
      focusLeft.left(focusLeftReason(cause));
      return answer("focusMoved", null, "sent");
    },
    retireAll() {
      // THE RELOAD'S TEARDOWN IS THE HOST'S OWN ACT, so it ends the pages
      // before Emacs navigates: the navigation cancels every frame's loads
      // before their documents see `pagehide`, and each page read its
      // streams' ends as a cut link and drew the unreachable chip
      // (2026-10-24).
      const pages = frames.size;
      for (const frame of frames.values()) {
        dropIncoming(frame.id);
        retire(frame);
      }
      frames.clear();
      heldBack.clear();
      shownId = null;
      syncHeldBackShown();
      note("info", `retired ${pages} page(s); the reload Emacs asked for follows`);
      endPage();
      return answer("retireAll", null, "retired", { pages });
    },
    drawn(id) {
      const frame = frames.get(id);
      return answer("drawn", id, frame === undefined ? "absent" : "present", { drawn: frame?.drawn ?? null });
    },
    selection() {
      // TEXT SELECTED IN THE WEBHOST ITSELF (its gate) is the selection:
      // the pages cannot see it, and while it stands the user is not selecting
      // in a page.
      const own = selectedText(win);
      // `held` is the shown page's held response highlight (null for none),
      // which outlives the page's selection once Emacs takes the focus.
      if (own !== "") return answer("selection", null, "webhost", { text: own, focused: doc.hasFocus(), held: null });
      const frame = shownId === null ? undefined : frames.get(shownId);
      if (frame === undefined) return answer("selection", null, "none-shown", { text: null, focused: false, held: null });
      return answer("selection", frame.id, "present", {
        text: frame.selection.text,
        focused: frame.selection.focused,
        held: frame.highlight,
      });
    },
    editing() {
      const frame = shownId === null ? undefined : frames.get(shownId);
      return frame?.editing ?? false;
    },
    setLogLevel(name, untilMs) {
      let level: WindowLevel;
      try {
        level = parseWindowLevel(name, "the webhost's log level");
      } catch (err) {
        note("warn", (err as Error).message);
        return answer("setLogLevel", null, "refused");
      }
      let applied: AppliedLevel;
      try {
        applied = env.level.apply(level, untilMs);
      } catch (err) {
        note("warn", (err as Error).message);
        return answer("setLogLevel", null, "refused");
      }
      switch (applied.outcome) {
        case "closed":
          logLevel = null;
          broadcast({ channel: HOST_CHANNEL, kind: "logLevel", level: "info", untilMs: null });
          return answer("setLogLevel", null, "closed");
        case "expired":
          note("warn", `a ${level} log level window that ended at ${applied.untilMs} has nothing left to open`);
          return answer("setLogLevel", null, "refused");
        case "opened":
          logLevel = { level: applied.level, untilMs: applied.untilMs };
          broadcast({ channel: HOST_CHANNEL, kind: "logLevel", level: applied.level, untilMs: applied.untilMs });
          return answer("setLogLevel", null, "opened", { level, until_ms: applied.untilMs, pages: frames.size });
      }
    },
    ids() {
      return answer("ids", null, "listed", { ids: [...frames.keys()], shown: shownId });
    },
    dispose() {
      win.removeEventListener("message", onMessage);
      for (const id of [...incoming.keys()]) dropIncoming(id);
      for (const frame of frames.values()) frame.iframe.remove();
      doc.removeEventListener("pointerdown", onPointerDown, { capture: true });
      stopDismissKeys();
      frames.clear();
      heldBack.clear();
      shownId = null;
      syncHeldBackShown();
      for (const lane of lanes.values()) {
        if (lane.bound !== null) win.clearTimeout(lane.bound);
      }
      lanes.clear();
    },
  };
}

/** Whether a text field holds the focus, asking the shown page when an iframe does.
 * The answer behind `xwHasFocus` (main.ts). */
export function hostHasFocus(doc: Document, host: Host): boolean {
  const active = doc.activeElement;
  if (active === null) return false;
  if (active.nodeName === "IFRAME") return host.editing();
  return active.nodeName === "INPUT" || active.nodeName === "TEXTAREA";
}
