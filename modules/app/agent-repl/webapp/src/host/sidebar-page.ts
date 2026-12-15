/**
 * The sidebar page's start: the workspaces rail, in a web view of its own.
 *
 * Emacs shows the sidebar in a window of its own at the frame's left edge,
 * running the frame's whole height beside the feed and the composer
 * (lisp/sidebar-view.el). On the NS port one web view shows in one window
 * only, so the sidebar cannot be part of the host (host.ts), which shows in
 * the feed's window: it is the webapp's own bundle loaded at `?sidebar=1`
 * (main.ts), in a second web view, and the rail fills it.
 *
 * Emacs reaches the page through `window.agentReplSidebar`, as it reaches the
 * host through `window.agentReplHost`, and in the same shape: every call
 * states an end state and answers a JSON string naming the call, its outcome
 * and any notes the page made since the last answer. A call made before the
 * page has started is queued on `window.__agentReplSidebarPending` by the
 * call's own script and run here, in order, the moment the page starts.
 *
 * The page talks to the daemon over its own connection (document.ts). Its
 * warnings and errors tint the rail's version (sidebar/notices.ts).
 */
import { parseWindowLevel, type AppliedLevel, type LevelWindow, type WindowLevel } from "../../../agent-shim/logging/ts/level-window.js";
import { bootFailed } from "../failure/sink.js";
import { focusLeftReason, focusMovedCause, pageFocusLeft, type FocusLeftSource } from "../focus-left.js";
import { pageQuiet } from "../quiet.js";
import { installDaemonLatencyReport, type LatencyReporter } from "../latency-report.js";
import { createLogger } from "../log.js";
import type { DaemonContext } from "../rpc/context.js";
import { isDaemonOrigin } from "../rpc/daemon-origin.js";
import { mountWebhostSidebar } from "../sidebar/sidebar.js";
import { createSidebarNotices, type SidebarNotices } from "../sidebar/notices.js";
import { installColorValues } from "../vocab.js";
import { createCallAnswers, runQueuedCalls } from "./answers.js";
import { overlayDismissal } from "../overlay/dismiss.js";
import { createPopupMirror, type PagePopupMessage, type PopupTransport, type SidebarPopupMessage } from "./sidebar-popups.js";
import { sidebarPopupRelay } from "./sidebar-popup-relay.js";
import { startWebhostDocument, type WebhostDocumentDeps, type WebhostRuntime } from "./document.js";
import "./sidebar-page.css";
import { errorCause } from "../error-cause.js";

const log = createLogger("webapp.host.sidebar-page");

/** The id the rail's element wears: the page's own, so one stylesheet draws both. */
export const SIDEBAR_ID = "ws-sidebar";

/** The class the sidebar page's root wears. */
export const SIDEBAR_ROOT_CLASS = "agent-repl-sidebar";

/** How many notes an answer may carry; older ones are dropped first. */
const NOTE_LIMIT = 20;

/** What Emacs calls on the sidebar page. Every call answers a JSON string. */
export interface SidebarPage {
  /** Highlight workspace ID's row: the page the host shows now. */
  markShown(id: string): string;
  /**
   * Point the page's daemon calls at ORIGIN, the daemon its workspaces moved
   * to: a handover does not reload the sidebar. Answers `retargeted`,
   * `unchanged`, or `refused` for anything that is not an http origin.
   */
  setDaemon(origin: string): string;
  /**
   * Record at LEVEL until UNTILMS (epoch ms): a log level window. Info, with
   * no end, closes it. A profiling session calls it from Emacs.
   */
  setLogLevel(level: string, untilMs: number | null): string;
  /**
   * Emacs moved its focus over CAUSE (`window`: the selected window changed,
   * or the frame lost the focus; `composer`: the user typed or clicked in the
   * composer): the rail lets go of what the pointer raised. A key the web
   * view forwards to Emacs selects another window without the page ever
   * losing the focus, so the page cannot see this for itself. A CAUSE that
   * names none is refused; an absent one is `window`.
   */
  focusMoved(cause?: unknown): string;
  /**
   * Whether persistent wifi's lid-closed quiet state stands (quiet.ts): the
   * rail's clock and seen-only work stop while it does. A QUIET that is not a
   * boolean is refused. Answers `quiet`, `unquiet`, or `refused`.
   */
  setQuiet(quiet: unknown): string;
}

/** A call Emacs made before the page started, queued on the page. */
type PendingCall = (page: SidebarPage) => unknown;

declare global {
  interface Window {
    agentReplSidebar?: SidebarPage;
    __agentReplSidebarPending?: PendingCall[];
  }
}

/** What the start may have injected, for a suite that drives it. */
export interface StartSidebarPageDeps extends WebhostDocumentDeps {
  /** The sidebar's connection and logger, made before its code loaded (boot.ts). */
  runtime: WebhostRuntime;
  /** Mount the rail; the real one opens the roster stream. */
  mount?: typeof mountWebhostSidebar;
  /** The page's notices; a fresh set when absent. */
  notices?: SidebarNotices;
  /** The page's focus-left signal, which `focusMoved` fires; the document's own when absent. */
  focusLeft?: FocusLeftSource;
  /** The relay the open row panels are handed to the shown page on; the daemon's own when absent. */
  popupTransport?: PopupTransport<SidebarPopupMessage, PagePopupMessage>;
  /** Install the page's latency reporter; the daemon's own when absent. */
  latencies?: (ctx: DaemonContext) => LatencyReporter;
}

/** Turn the page in DOC and WIN into the sidebar, and hand it to Emacs. */
export function startSidebarPage(doc: Document, win: Window, deps: StartSidebarPageDeps): SidebarPage {
  const { runtime } = deps;
  doc.body.replaceChildren();
  doc.documentElement.classList.add(SIDEBAR_ROOT_CLASS);
  // THE STATUS COLORS' VALUES come from the shared vocabulary, never from
  // styles.css: every status dot is in the rail.
  installColorValues(doc);
  const nav = doc.createElement("nav");
  nav.id = SIDEBAR_ID;
  nav.setAttribute("data-component", "sidebar");
  nav.hidden = true;
  doc.body.append(nav);

  // THE PAGE'S LOG LEVEL, and ITS DAEMON, which starts as the one that served
  // it and moves to the successor at a handover (`setDaemon`): both made
  // with its logger, before its code loaded (boot.ts).
  const { level, daemon } = runtime;
  const notices = deps.notices ?? createSidebarNotices();
  const focusLeft = deps.focusLeft ?? pageFocusLeft();
  // EVERY RECORD THE PAGE WRITES FROM HERE ON reaches its notices.
  runtime.onRecord((recordLevel, line) => notices.record(recordLevel, line));
  const started = startWebhostDocument(runtime, doc, win, deps);

  let markShown = (_id: string): void => undefined;
  try {
    log.info("the sidebar page is starting", { operation: "sidebar-page.start", context: {} });
    // THE OPEN ROW PANELS ARE DRAWN OVER THE FEED, by the shown page, through
    // the daemon (sidebar-popups.ts, sidebar-popup-relay.ts): this window ends
    // at the feed's edge.
    const popupMirror = createPopupMirror({ transport: deps.popupTransport ?? sidebarPopupRelay(started.ctx) });
    // A DISMISS KEY IN THE SIDEBAR closes the shown page's overlays too
    // (overlay/dismiss.ts), relayed to the page.
    overlayDismissal(doc).onDismissKey(() => popupMirror.dismissKey());
    // THE SWITCH'S SIDEBAR LATENCY goes to the daemon's always-on metrics,
    // each naming the workspace switched to (sidebar/selection-paint.ts).
    const latencies = (deps.latencies ?? installDaemonLatencyReport)(started.ctx);
    const rail = (deps.mount ?? mountWebhostSidebar)(nav, started.ctx, {
      recordLatency: (workspace, kind, seconds) => latencies.record(kind, seconds, workspace),
      focusLeft,
      popupMirror,
      notices,
      revealed: () => {
        log.info("the sidebar page drew its rail", { operation: "sidebar-page.revealed", context: {} });
      },
    });
    markShown = (id) => rail.markShown(id);
  } catch (err) {
    const cause = errorCause(err);
    log.error("the sidebar failed to start: {cause}", {
      operation: "sidebar-page.start-failed",
      context: {},
    }, { cause });
    started.failures.report(bootFailed(cause));
  }

  const { note, answer } = createCallAnswers(NOTE_LIMIT);

  const page: SidebarPage = {
    markShown(id) {
      if (typeof id !== "string" || id === "") {
        note("warn", `markShown was handed ${JSON.stringify(id)}, which is no workspace id`);
        return answer("markShown", null, "refused");
      }
      markShown(id);
      return answer("markShown", id, "marked");
    },
    setDaemon(origin) {
      if (!isDaemonOrigin(origin)) {
        note("warn", `setDaemon was handed ${JSON.stringify(origin)}, which is no daemon origin; the sidebar's calls stay where they were`);
        return answer("setDaemon", null, "refused");
      }
      return answer("setDaemon", null, daemon.set(origin) ? "retargeted" : "unchanged", { origin });
    },
    setLogLevel(name, untilMs) {
      let parsed: WindowLevel;
      try {
        parsed = parseWindowLevel(name, "the sidebar's log level");
      } catch (err) {
        note("warn", (err as Error).message);
        return answer("setLogLevel", null, "refused");
      }
      let applied: AppliedLevel;
      try {
        applied = applyLevel(level, parsed, untilMs);
      } catch (err) {
        note("warn", (err as Error).message);
        return answer("setLogLevel", null, "refused");
      }
      switch (applied.outcome) {
        case "closed":
          return answer("setLogLevel", null, "closed");
        case "expired":
          note("warn", `a ${parsed} log level window that ended at ${applied.untilMs} has nothing left to open`);
          return answer("setLogLevel", null, "refused");
        case "opened":
          return answer("setLogLevel", null, "opened", { level: parsed, until_ms: applied.untilMs });
      }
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
      pageQuiet(doc).set(value);
      return answer("setQuiet", null, value ? "quiet" : "unquiet");
    },
  };
  win.agentReplSidebar = page;
  const pending = win.__agentReplSidebarPending;
  delete win.__agentReplSidebarPending;
  runQueuedCalls(pending, page);
  return page;
}

/** Apply LEVEL until UNTILMS to the page's level window, as every source applies one. */
function applyLevel(window: LevelWindow, level: WindowLevel, untilMs: number | null): AppliedLevel {
  return window.apply(level, untilMs);
}
