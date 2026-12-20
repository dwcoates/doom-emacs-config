/**
 * The chrome view's start: build it and hand it to Emacs.
 *
 * The chrome view (host.ts) is the webapp's own bundle loaded at `?host=1`
 * (main.ts), so the page arrives with the workspace page's shell markup; it
 * clears it and marks the root, which is what its stylesheet keys on.
 *
 * Emacs reaches it through `window.agentReplHost` (lisp/webhost.el). A call
 * Emacs makes before it has started is queued on
 * `window.__agentReplHostPending` by the call's own script, and run here, in
 * order, the moment it starts: its code arrives by a dynamic import, so no
 * call may depend on timing.
 *
 * It holds no workspace page (each is a web view of its own,
 * host/protocol.ts), so Emacs's own `xwHasFocus` answers for its keys as it
 * does for any web view.
 */
import { createHost, type Host } from "./host.js";
import { startWebhostServices } from "./services.js";
import { WEBHOST_GATE_ID } from "./gate.js";
import { WEBHOST_LOAD_ID } from "./load-button.js";
import { WEBHOST_LOGIN_ID, WEBHOST_TOPBAR_ID } from "./topbar.js";
import { installColorValues } from "../vocab.js";
import { runQueuedCalls } from "./answers.js";
import type { WebhostRuntime } from "./document.js";
import "./host.css";

/** A call Emacs made before the host started, queued on the page. */
type PendingCall = (host: Host) => unknown;

declare global {
  interface Window {
    agentReplHost?: Host;
    __agentReplHostPending?: PendingCall[];
  }
}

/** The class the host page's root wears. */
export const HOST_ROOT_CLASS = "agent-repl-host";

/** What the start may have injected, for a suite that is not about the services. */
export interface StartHostDeps {
  /** The webhost's connection and logger, made before its code loaded (boot.ts). */
  runtime: WebhostRuntime;
  /** Start the webhost's services; the real one dials the daemon. */
  startServices?: (
    doc: Document,
    win: Window,
    host: Host,
    runtime: WebhostRuntime,
    deps: { gate: HTMLElement; load: HTMLElement; topbar: HTMLElement; login: HTMLElement },
  ) => unknown;
}

/** Turn the page in DOC and WIN into the host, and hand it to Emacs. */
export function startHost(doc: Document, win: Window, deps: StartHostDeps): Host {
  const { runtime } = deps;
  doc.body.replaceChildren();
  doc.documentElement.classList.add(HOST_ROOT_CLASS);
  // THE STATUS COLORS' VALUES come from the shared vocabulary, never from
  // styles.css, and the webhost draws the cold gate's card in them.
  installColorValues(doc);
  // THE SHOWN WORKSPACE'S COLD GATE, drawn while it has no page (host/gate.ts).
  const gate = doc.createElement("div");
  gate.id = WEBHOST_GATE_ID;
  gate.hidden = true;
  // THE LOAD BUTTON OF A HELD-BACK PAGE (host/load-button.ts).
  const load = doc.createElement("div");
  load.id = WEBHOST_LOAD_ID;
  load.hidden = true;
  // THE TOPBAR OF A HELD-BACK PAGE AND ITS LOGIN OVERLAY (host/topbar.ts).
  const topbar = doc.createElement("header");
  topbar.id = WEBHOST_TOPBAR_ID;
  topbar.hidden = true;
  const login = doc.createElement("div");
  login.id = WEBHOST_LOGIN_ID;
  login.hidden = true;
  doc.body.append(load, gate, topbar, login);
  // THE WEBHOST'S OWN LOG LEVEL, raised with every page's by a profiling
  // session (`Host.setLogLevel`), and ITS DAEMON, which starts as the one that
  // served it and moves to the successor at a handover (`Host.setDaemon`):
  // both made with its logger, before its code loaded (boot.ts).
  const { level, daemon } = runtime;
  const host = createHost({ doc, win, level, daemon });
  // THE SERVICES START BEFORE EMACS'S QUEUED CALLS RUN, so every listener
  // they add is told the state the queued calls then set, or replays it. (A
  // queued call that logs once threw here for want of a logger, which the
  // services installed: 2026-10-31. The logger is now the runtime's, made
  // before the host's code loaded.)
  (deps.startServices ?? startWebhostServices)(doc, win, host, runtime, { gate, load, topbar, login });
  win.agentReplHost = host;
  const pending = win.__agentReplHostPending;
  delete win.__agentReplHostPending;
  runQueuedCalls(pending, host);
  return host;
}
