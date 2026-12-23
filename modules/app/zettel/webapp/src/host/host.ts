/**
 * host — THE WEBHOST'S CHROME VIEW: WHAT STANDS WHERE NO PAGE IS LOADED.
 *
 * EACH WORKSPACE PAGE IS A WEB VIEW OF ITS OWN (owner ruling, 2026-12-14;
 * host/protocol.ts). Emacs owns one xwidget per loaded page, each in a WebKit
 * web content process of its own, and shows the page in the workspace's view
 * window (lisp/webhost.el). This document holds no page. Emacs displays it in
 * a workspace's view window only while that workspace has NO page loaded, and
 * it draws what stands there then:
 *
 *   - the workspace's cold gate (host/gate.ts), in the composer's slot at the
 *     view's bottom (a LOADED page docks its own gate, feed/gate-dock.ts);
 *   - a held-back page's topbar (host/topbar.ts), at the view's top, and its
 *     load button (host/load-button.ts), between the topbar and the gate.
 *
 * EMACS OWNS THE DESIRED STATE; THIS PAGE APPLIES IT. Every call states an end
 * state (this workspace is shown; this one's page is held back; every gate
 * takes this height), so calling again is harmless, and a chrome view that
 * reloads is handed the state it lost the moment it loads.
 *
 * EVERY CALL ANSWERS. Emacs reads each answer back and records it, which is
 * how what this module does reaches the logs (host/answers.ts). The chrome
 * view's services have a daemon connection and a logger of their own
 * (host/services.ts); this module applies Emacs's calls and uses neither.
 *
 * WHAT IT TELLS EMACS, posted on its web view's script message handler:
 *
 *   - `pressed`: a press on it is a click inside the webapp outside every
 *     page, which no page's document sees, and Emacs tells every page
 *     (`webhostPressed`, webhost-pressed.ts);
 *   - `selection`: the text selected in it (its gate) and whether it has
 *     focus, as each changes, which Emacs mirrors for its copy keys as it
 *     does each page's (lisp/webhost.el `zettel-workspace-webhost-selection').
 */
import { focusLeftReason, focusMovedCause, pageFocusLeft, type FocusLeftSource } from "../focus-left.js";
import { pageQuiet, type QuietSource } from "../quiet.js";
import {
  parseWindowLevel,
  type AppliedLevel,
  type LevelWindow,
  type WindowLevel,
} from "../../../agent-shim/logging/ts/level-window.js";
import { selectedText } from "../selection.js";
import { emacsMessageHandler, HOST_CHANNEL } from "./protocol.js";
import { isDaemonOrigin, type DaemonOrigin } from "../rpc/daemon-origin.js";
import { createListeners } from "../listeners.js";
import { createCallAnswers } from "./answers.js";

/** What the chrome view needs from its environment, injectable for tests. */
export interface HostEnv {
  readonly doc: Document;
  readonly win: Window;
  /** The chrome view's lid-closed quiet state (`setQuiet`); the document's own when omitted. */
  readonly quiet?: QuietSource;
  /** The chrome view's own live log threshold, which `setLogLevel` raises. */
  readonly level: LevelWindow;
  /** The daemon the chrome view's own calls go to (`setDaemon` moves it). */
  readonly daemon: DaemonOrigin;
  /** The document's own focus-left signal, which `focusMoved` fires; the document's own when omitted. */
  readonly focusLeft?: FocusLeftSource;
}

/** A page held back until the user asks for it (`Host.holdBack`). */
export interface HeldBackPage {
  readonly id: string;
  readonly dir: string;
}

/** What the chrome view tells Emacs: the reader pressed it, or what it holds selected. */
export type ChromeToEmacs =
  | { readonly channel: typeof HOST_CHANNEL; readonly kind: "pressed" }
  | { readonly channel: typeof HOST_CHANNEL; readonly kind: "selection"; readonly text: string; readonly focused: boolean };

/** The chrome view's API, as Emacs calls it through `window.zettelHost`. */
export interface Host {
  /**
   * Workspace ID is the one the user stands in now, whether or not its page is
   * loaded: its gate and load button are the ones drawn. Answers `shown` or
   * `unchanged`.
   */
  show(id: string): string;
  /** Tell LISTENER the id of every workspace shown from now on; answers the stop. */
  onShown(listener: (id: string) => void): () => void;
  /**
   * Hold workspace ID's page back until the user asks for it: while ID is
   * shown, the chrome view draws a load button where the page would be
   * (host/load-button.ts), whose click asks Emacs for the page. DIR completes
   * the workspace ref the button's call names. `endHoldBack` ends the hold.
   * Answers `held-back`.
   */
  holdBack(id: string, dir: string): string;
  /** End ID's hold: its page loaded, or its workspace closed. Answers `released` or `absent`. */
  endHoldBack(id: string): string;
  /**
   * Tell LISTENER the held-back page shown now, or null for none, at once and
   * at every change; answers the stop.
   */
  onHeldBackShown(listener: (shown: HeldBackPage | null) => void): () => void;
  /**
   * Point the chrome view's own daemon calls (its services') at ORIGIN, the
   * daemon its workspaces moved to: a handover does not reload it. Answers
   * `retargeted`, `unchanged`, or `refused` for anything that is not an http
   * origin.
   */
  setDaemon(origin: string): string;
  /**
   * Every workspace's gate takes PIXELS, border included: the composer's
   * height. Kept until Emacs tells another, and answers `kept`.
   */
  setGateHeight(pixels: number): string;
  /** Tell LISTENER the gates' height, at once when one is kept and from now on; answers the stop. */
  onGateHeight(listener: (pixels: number) => void): () => void;
  /**
   * Whether workspace ID's gate may be drawn: Emacs ADMITS it while its input
   * window is off screen for it, and withdraws it before that window is back,
   * so the gate and the composer are never drawn together. Answers `admitted`,
   * `withdrawn`, or `refused` for an ADMITTED that is not a boolean.
   */
  setGateAdmitted(id: string, admitted: unknown): string;
  /** Tell LISTENER every workspace whose gate is admitted, at once, and every admission and withdrawal from now on; answers the stop. */
  onGateAdmission(listener: (id: string, admitted: boolean) => void): () => void;
  /**
   * Emacs moved its focus over CAUSE (`window` or `composer`): the chrome
   * view's own layers let go of what the pointer raised. A CAUSE that names
   * none is refused; an absent one is `window`.
   */
  focusMoved(cause?: unknown): string;
  /** Whether persistent wifi's lid-closed quiet state stands. A QUIET that is not a boolean is refused. */
  setQuiet(quiet: unknown): string;
  /** Record at LEVEL until UNTILMS (epoch ms): the chrome view's own log level window. */
  setLogLevel(level: string, untilMs: number | null): string;
  /** Stop listening. */
  dispose(): void;
}

/** The longest a run of notes grows before the oldest are dropped. */
const NOTE_LIMIT = 50;

/** Build the chrome view over ENV. */
export function createHost(env: HostEnv): Host {
  const { doc, win } = env;
  const focusLeft = env.focusLeft ?? pageFocusLeft();
  const quiet = env.quiet ?? pageQuiet(doc);
  let shownId: string | null = null;
  const shownListeners = createListeners<[string]>();
  /** The pages held back until the user asks, each id's dir. */
  const heldBack = new Map<string, string>();
  const heldBackListeners = createListeners<[HeldBackPage | null]>();
  let heldBackShown: HeldBackPage | null = null;
  /** Tell the load button the held-back page shown now, when it changed. */
  const syncHeldBackShown = (): void => {
    const dir = shownId === null ? undefined : heldBack.get(shownId);
    const next = shownId === null || dir === undefined ? null : { id: shownId, dir };
    if (next?.id === heldBackShown?.id && next?.dir === heldBackShown?.dir) return;
    heldBackShown = next;
    heldBackListeners.notify(next);
  };
  const gateHeights = createListeners<[number]>();
  let gateHeight: number | null = null;
  const gateAdmissions = createListeners<[string, boolean]>();
  const admittedGates = new Set<string>();
  const { note, answer } = createCallAnswers(NOTE_LIMIT);

  /** Tell Emacs MESSAGE, when the chrome view is in an Emacs web view. */
  const tell = (message: ChromeToEmacs): void => {
    emacsMessageHandler(win)?.postMessage(JSON.stringify(message));
  };
  // A PRESS ON THE CHROME VIEW is told to Emacs, which tells every page.
  const onPointerDown = (): void => {
    tell({ channel: HOST_CHANNEL, kind: "pressed" });
  };
  // ITS SELECTION is told as it changes, for Emacs's copy keys.
  const onSelection = (): void => {
    tell({ channel: HOST_CHANNEL, kind: "selection", text: selectedText(win), focused: doc.hasFocus() });
  };
  doc.addEventListener("pointerdown", onPointerDown, { capture: true });
  doc.addEventListener("selectionchange", onSelection);
  win.addEventListener("focus", onSelection);
  win.addEventListener("blur", onSelection);

  return {
    show(id) {
      if (shownId === id) return answer("show", id, "unchanged");
      const previous = shownId;
      shownId = id;
      syncHeldBackShown();
      shownListeners.notify(id);
      return answer("show", id, "shown", { previous });
    },
    onShown(listener) {
      return shownListeners.add(listener);
    },
    holdBack(id, dir) {
      heldBack.set(id, dir);
      syncHeldBackShown();
      return answer("holdBack", id, "held-back");
    },
    endHoldBack(id) {
      if (!heldBack.delete(id)) return answer("endHoldBack", id, "absent");
      syncHeldBackShown();
      return answer("endHoldBack", id, "released");
    },
    onHeldBackShown(listener) {
      listener(heldBackShown);
      return heldBackListeners.add(listener);
    },
    setDaemon(origin) {
      if (!isDaemonOrigin(origin)) {
        note("warn", `setDaemon was handed ${JSON.stringify(origin)}, which is no daemon origin; the chrome view's calls stay where they were`);
        return answer("setDaemon", null, "refused");
      }
      return answer("setDaemon", null, env.daemon.set(origin) ? "retargeted" : "unchanged", { origin });
    },
    // Emacs's calls run before the chrome view's gate starts (main.ts runs the
    // queued calls first), so a new listener of either is handed what is kept.
    setGateHeight(pixels) {
      gateHeight = pixels;
      gateHeights.notify(pixels);
      return answer("setGateHeight", null, "kept", { pixels });
    },
    onGateHeight(listener) {
      if (gateHeight !== null) listener(gateHeight);
      return gateHeights.add(listener);
    },
    setGateAdmitted(id, admitted) {
      if (typeof admitted !== "boolean") {
        note("warn", `setGateAdmitted was handed ${JSON.stringify(admitted)}, which is no admission`);
        return answer("setGateAdmitted", id, "refused");
      }
      if (admitted) admittedGates.add(id);
      else admittedGates.delete(id);
      gateAdmissions.notify(id, admitted);
      return answer("setGateAdmitted", id, admitted ? "admitted" : "withdrawn");
    },
    onGateAdmission(listener) {
      for (const id of admittedGates) listener(id, true);
      return gateAdmissions.add(listener);
    },
    focusMoved(value) {
      const cause = focusMovedCause(value);
      if (cause === null) {
        note("warn", `focusMoved was handed ${JSON.stringify(value)}, which is no cause`);
        return answer("focusMoved", null, "refused");
      }
      focusLeft.left(focusLeftReason(cause));
      return answer("focusMoved", null, "sent");
    },
    setQuiet(value) {
      if (typeof value !== "boolean") {
        note("warn", `setQuiet was handed ${JSON.stringify(value)}, which is no boolean`);
        return answer("setQuiet", null, "refused");
      }
      quiet.set(value);
      return answer("setQuiet", null, value ? "quiet" : "unquiet");
    },
    setLogLevel(name, untilMs) {
      let level: WindowLevel;
      try {
        level = parseWindowLevel(name, "the chrome view's log level");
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
          return answer("setLogLevel", null, "closed");
        case "expired":
          note("warn", `a ${level} log level window that ended at ${applied.untilMs} has nothing left to open`);
          return answer("setLogLevel", null, "refused");
        case "opened":
          return answer("setLogLevel", null, "opened", { level, until_ms: applied.untilMs });
      }
    },
    dispose() {
      doc.removeEventListener("pointerdown", onPointerDown, { capture: true });
      doc.removeEventListener("selectionchange", onSelection);
      win.removeEventListener("focus", onSelection);
      win.removeEventListener("blur", onSelection);
      heldBack.clear();
      shownId = null;
      syncHeldBackShown();
    },
  };
}
