/**
 * embed — A WORKSPACE PAGE'S SIDE OF THE PAGE PROTOCOL.
 *
 * A page that boots in its own web view in Emacs (host/protocol.ts) says
 * hello, takes what Emacs sends (whether it is shown, the commands Emacs gives
 * it, its gate band's slot), and pushes the facts Emacs reads back: that its
 * conversation is drawn, its selection, its held response highlight, and
 * whether a text field holds its keyboard. A page in no Emacs web view (a
 * browser, a suite) does none of it.
 *
 * THE TRANSPORT. Out, the page posts each message as a JSON string on the
 * `agentRepl` script message handler Emacs registers on every web view
 * (zettel-emacs, `script-message` xwidget events); in, Emacs evaluates
 * `window.agentReplPage.post(MESSAGE)`, which answers a JSON string Emacs
 * records (host/answers.ts). A call Emacs makes before the page has connected
 * is queued on `window.__agentReplPagePending` by the call's own script and
 * run, in order, the moment it connects: the page's code arrives by a dynamic
 * import, so no call may depend on timing.
 */
import { CONVERSATION_DRAWN_ATTRIBUTE } from "../feed/conversation-drawn.js";
import { LEVEL_WINDOW_OPERATION, createLogger } from "../log.js";
import type { AppliedLevel, LevelWindow, WindowLevel } from "../../../agent-shim/logging/ts/level-window.js";
import { overlayDismissal } from "../overlay/dismiss.js";
import type { PresenceSource } from "../presence.js";
import type { QuietSource } from "../quiet.js";
import { FOCUS_LEFT_EMACS, focusLeftReason, type FocusLeftSource } from "../focus-left.js";
import { emacsMessageHandler, HOST_CHANNEL, parseHostToPage, type HostToPage, type PageToHost } from "./protocol.js";
import { createCallAnswers, runQueuedCalls } from "./answers.js";
import { pageMutationObserver } from "../dom.js";
import { fromJson, type JsonObject } from "@bufbuild/protobuf";
import { UserSaidSchema } from "../../../proto/gen/ts/conversation/v1/user_pb";
import type { EditorIngressEntry, EditorIngressView } from "../held/editor-ingress.js";
import type { EditorNotices } from "../footer/editor-notice.js";
import type { HeldIngressWireEntry } from "./protocol.js";
import type { WebhostPressSource } from "../webhost-pressed.js";
import type { SidebarOffsetSource } from "./sidebar-offset.js";
import { onResponseHighlightWords } from "../feed/response-highlight.js";

const log = createLogger("webapp.host.embed");

/**
 * The editor's ingress entries, decoded. An entry whose `said` is not a
 * UserSaid is an ERROR naming its key and left out: the editor wrote what the
 * daemon would quarantine, and drawing a guess at it would show words nobody
 * typed.
 */
export function decodeHeldIngress(wire: readonly HeldIngressWireEntry[]): EditorIngressEntry[] {
  const out: EditorIngressEntry[] = [];
  for (const entry of wire) {
    try {
      out.push({
        key: entry.key,
        queuedAtMs: Date.parse(entry.queuedAt),
        said: fromJson(UserSaidSchema, entry.said as JsonObject),
      });
    } catch (err) {
      log.error("an editor ingress entry carried a said this page cannot read; it is not drawn", {
        operation: "page.held-ingress-undecodable",
        context: { key: entry.key, cause: (err as Error).message },
      });
    }
  }
  return out;
}

/** What the link needs from its environment, injectable for tests. */
export interface EmbedEnv {
  readonly doc: Document;
  readonly win: Window;
  readonly presence: PresenceSource;
  /** The page's lid-closed quiet state, which Emacs sets (`quiet`). */
  readonly quiet: QuietSource;
  /** The page's live log threshold, which Emacs raises (`logLevel`). */
  readonly levelWindow: LevelWindow;
  /** The editor's held-prompt ingress entries, which Emacs hands over (`heldIngress`). */
  readonly editorIngress: EditorIngressView;
  /** The editor's composer notices, which Emacs hands over (`editorNotice`). */
  readonly editorNotices: Pick<EditorNotices, "raise">;
  /** The page's focus-left signal, which Emacs moving its focus fires (`focusMoved`). */
  readonly focusLeft: FocusLeftSource;
  /** The page's webhost-press signal, which the reader pressing the webhost chrome view fires (`webhostPressed`). */
  readonly webhostPresses: WebhostPressSource;
  /** The page's own cold gate band, which takes the slot Emacs tells (`gateDock`). */
  readonly gateSlot: (pixels: number) => void;
  /** Whether the page's own cold gate band may be drawn, which Emacs tells (`gateAdmitted`); withdrawn until it does. */
  readonly gateAdmitted: (admitted: boolean) => void;
  /** The page's sidebar offset, which Emacs tells (`sidebarOffset`). */
  readonly sidebarOffset: SidebarOffsetSource;
}

/** What the page hands Emacs at `window.agentReplPage`. */
export interface PageEndpoint {
  /** Take MESSAGE, one host-to-page message; answers a JSON string Emacs records. */
  post(message: unknown): string;
}

/** A call Emacs made before the page connected, queued on the page. */
export type PendingPageCall = (page: PageEndpoint) => unknown;

declare global {
  interface Window {
    agentReplPage?: PageEndpoint;
    __agentReplPagePending?: PendingPageCall[];
  }
}

/** The longest a run of notes grows before the oldest are dropped. */
const NOTE_LIMIT = 50;

export { FOCUS_LEFT_EMACS };

/** The installed link; `dispose` removes every listener. */
export interface HostLink {
  dispose(): void;
}

/** Whether ELEMENT is a text field: what Emacs leaves the keyboard to. */
function isTextField(element: Element | null): boolean {
  return element !== null && (element.nodeName === "INPUT" || element.nodeName === "TEXTAREA");
}

/** Connect the page in ENV to Emacs; null when the page is in no Emacs web view. */
export function connectToHost(env: EmbedEnv): HostLink | null {
  const { doc, win, presence, quiet, levelWindow, editorIngress, editorNotices, focusLeft, webhostPresses, gateSlot, gateAdmitted, sidebarOffset } = env;
  const handler = emacsMessageHandler(win);
  if (handler === undefined) return null;
  // EMACS HAS A COMPOSER OF ITS OWN, so the page's gate waits to be told that
  // the composer gave way to it.
  gateAdmitted(false);
  const send = (message: PageToHost): void => {
    handler.postMessage(JSON.stringify(message));
  };
  const dismissal = overlayDismissal(doc);
  const { note, answer } = createCallAnswers(NOTE_LIMIT);

  const apply = (message: HostToPage): void => {
    switch (message.kind) {
      case "presence":
        if (message.shown !== presence.shown()) {
          log.info(message.shown ? "Emacs showed this page" : "Emacs hid this page", {
            operation: "page.host-presence",
            context: { shown: message.shown, visibility: doc.visibilityState },
          });
        }
        // THE RELOAD FIRST, so a show it rides with already knows it.
        if (message.reloadStartedAtMs !== undefined) presence.setReloadStartedAt(message.reloadStartedAtMs);
        if (message.downtimeStartedAtMs !== undefined) presence.setDowntimeStartedAt(message.downtimeStartedAtMs);
        presence.setShown(message.shown, message.switchStartedAtMs ?? null);
        return;
      case "heldIngress":
        editorIngress.set(decodeHeldIngress(message.entries));
        return;
      case "editorNotice":
        editorNotices.raise(message.text, Date.now());
        return;
      case "logLevel":
        applyLogLevel(message.level, message.untilMs);
        return;
      case "focusMoved":
        focusLeft.left(focusLeftReason(message.cause));
        return;
      case "quiet":
        if (message.quiet !== quiet.quiet()) {
          log.info(message.quiet ? "the lid closed: the page went quiet" : "the lid opened: the page left the quiet state", {
            operation: "page.quiet",
            context: { quiet: message.quiet },
          });
        }
        quiet.set(message.quiet);
        return;
      case "webhostPressed":
        webhostPresses.pressed();
        return;
      case "gateAdmitted":
        gateAdmitted(message.admitted);
        return;
      case "gateDock":
        gateSlot(message.pixels);
        return;
      case "sidebarOffset":
        sidebarOffset.set(message.pixels);
        return;
      case "dismissOverlays": {
        // RET or escape in Emacs's composer (or a sent prompt) closes every
        // overlay over the feed (overlay/dismiss.ts); the dismissal records
        // what it closed.
        const closed = dismissal.dismiss("a dismiss key outside the page");
        if (closed.length === 0) {
          log.debug("Emacs asked to close the overlays over the feed, and none stands", {
            operation: "page.host-dismiss-overlays-none",
            context: {},
          });
        }
        return;
      }
    }
  };

  /** Raise the page to LEVEL until UNTILMS, or back to info. */
  const applyLogLevel = (level: WindowLevel, untilMs: number | null): void => {
    let applied: AppliedLevel;
    try {
      applied = levelWindow.apply(level, untilMs);
    } catch (err) {
      log.error("Emacs asked for a log level window the page refused", {
        operation: LEVEL_WINDOW_OPERATION,
        context: { level, until_ms: untilMs, cause: (err as Error).message },
      });
      return;
    }
    switch (applied.outcome) {
      case "closed":
        if (applied.closed !== null) {
          log.info("Emacs closed this page's log level window; back at info", {
            operation: LEVEL_WINDOW_OPERATION,
            context: { from_level: applied.closed.from, outcome: "window_closed" },
          });
        }
        return;
      case "expired":
        log.debug("Emacs's log level window had already ended when it arrived", {
          operation: LEVEL_WINDOW_OPERATION,
          context: { level, until_ms: untilMs, outcome: "expired" },
        });
        return;
      case "opened":
        log.info("Emacs raised this page's log level for its window", {
          operation: LEVEL_WINDOW_OPERATION,
          context: { level, until: Math.floor(applied.untilMs / 1000), outcome: "window_opened" },
        });
    }
  };

  const endpoint: PageEndpoint = {
    post(data) {
      const message = parseHostToPage(data);
      if (message === null) {
        // AN EMACS FROM ANOTHER BUILD, which a hot reload or a rollout makes
        // for a moment: expected, and over by itself once both agree. Noted
        // for Emacs to record as well as here.
        log.info("Emacs sent a message this build cannot read", {
          operation: "page.host-message-unreadable",
          context: { message: JSON.stringify(data) },
        });
        note("info", `the page cannot read the message ${JSON.stringify(data)}`);
        return answer("post", null, "unreadable");
      }
      apply(message);
      return answer("post", null, "applied", { kind: message.kind });
    },
  };

  const reportSelection = (): void => {
    const selection = win.getSelection();
    send({
      channel: HOST_CHANNEL,
      kind: "selection",
      text: selection === null ? null : selection.toString(),
      focused: doc.hasFocus(),
    });
  };

  let editing = false;
  const reportEditing = (now: boolean): void => {
    if (now === editing) return;
    editing = now;
    send({ channel: HOST_CHANNEL, kind: "editing", editing: now });
  };
  const onFocusIn = (event: FocusEvent): void => {
    reportEditing(isTextField(event.target instanceof Element ? event.target : null));
  };
  // `focusout` fires while the leaving element is still the active one; the
  // element taking the focus is its `relatedTarget` (null when the focus
  // leaves the page).
  const onFocusOut = (event: FocusEvent): void => {
    reportEditing(isTextField(event.relatedTarget instanceof Element ? event.relatedTarget : null));
  };

  const reportDrawn = (): void => {
    const what = doc.documentElement.getAttribute(CONVERSATION_DRAWN_ATTRIBUTE);
    if (what === "page" || what === "refused") send({ channel: HOST_CHANNEL, kind: "drawn", what });
  };
  const drawnWatch = pageMutationObserver(doc, reportDrawn);
  drawnWatch.observe(doc.documentElement, { attributes: true, attributeFilter: [CONVERSATION_DRAWN_ATTRIBUTE] });
  const stopHighlightWords = onResponseHighlightWords(doc, (words) => {
    send({ channel: HOST_CHANNEL, kind: "responseHighlight", words });
  });
  doc.addEventListener("selectionchange", reportSelection);
  win.addEventListener("focus", reportSelection);
  win.addEventListener("blur", reportSelection);
  doc.addEventListener("focusin", onFocusIn);
  doc.addEventListener("focusout", onFocusOut);

  win.agentReplPage = endpoint;
  send({ channel: HOST_CHANNEL, kind: "hello" });
  reportDrawn();
  // THE CALLS EMACS QUEUED BEFORE THE PAGE CONNECTED run after its hello, so
  // they land on the state its hello asked Emacs to replay.
  const pending = win.__agentReplPagePending;
  delete win.__agentReplPagePending;
  runQueuedCalls(pending, endpoint);
  log.info("the page joined Emacs", { operation: "page.host-joined", context: {} });

  return {
    dispose() {
      drawnWatch.disconnect();
      if (win.agentReplPage === endpoint) delete win.agentReplPage;
      stopHighlightWords();
      doc.removeEventListener("selectionchange", reportSelection);
      win.removeEventListener("focus", reportSelection);
      win.removeEventListener("blur", reportSelection);
      doc.removeEventListener("focusin", onFocusIn);
      doc.removeEventListener("focusout", onFocusOut);
    },
  };
}
