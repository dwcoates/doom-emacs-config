/**
 * The webhost chrome view's own services: what it draws, where a workspace has
 * no page loaded, from its own daemon connection (host/host.ts): the shown
 * workspace's cold gate (gate.ts), in the composer's slot, and a held-back
 * page's load button (load-button.ts) and topbar (topbar.ts).
 *
 * THE SIDEBAR IS NOT HERE. It runs in a web view of its own, in a window that
 * runs the frame's whole height (sidebar-page.ts).
 *
 * SO THE HOST STILL TALKS TO THE DAEMON (document.ts): the gate's answers go
 * through its context, and it watches the roster for the gates it draws. Its
 * own failures are recorded where they are filed (failure/local.ts).
 */
import { WatchWorkspaceRosterResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_workspace_roster_pb";
import type { WorkspaceRoster } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { bootFailed } from "../failure/sink.js";
import { createLogger } from "../log.js";
import type { DaemonContext } from "../rpc/context.js";
import { applyOrReopen, createRosterIntake, rosterPushOf } from "../sidebar/roster-streams.js";
import { watchStream, type StreamHandle } from "../rpc/streams.js";
import { startWebhostDocument, type WebhostDocumentDeps, type WebhostRuntime } from "./document.js";
import type { Host } from "./host.js";
import { createWebhostGate, type WebhostGate } from "./gate.js";
import { createWebhostLoadButton, type WebhostLoadButton } from "./load-button.js";
import { createWebhostTopbar, type WebhostTopbar } from "./topbar.js";
import { errorCause } from "../error-cause.js";
import { overlayDismissal } from "../overlay/dismiss.js";
import { sidebarPopupRelay } from "./sidebar-popup-relay.js";
import type { PagePopupMessage, PopupTransport, SidebarPopupMessage } from "./sidebar-popups.js";

const log = createLogger("webapp.host.services");

/** What the start may have injected, for a suite that drives it. */
export interface WebhostServicesDeps extends WebhostDocumentDeps {
  /**
   * The element the shown workspace's cold gate is drawn in (host/gate.ts);
   * no gate is drawn when absent.
   */
  gate?: HTMLElement;
  /** Create the webhost's gate; the real one draws through the feed's card. */
  createGate?: typeof createWebhostGate;
  /** Watch the roster's cold gates; the real one opens the roster stream. */
  watchColdGates?: typeof watchColdGates;
  /**
   * The element a held-back page's load button is drawn in
   * (host/load-button.ts); no button is drawn when absent.
   */
  load?: HTMLElement;
  /** Create the webhost's load button; the real one asks the daemon. */
  createLoadButton?: typeof createWebhostLoadButton;
  /** The relay a dismiss key is handed to the shown page on; the daemon's own when absent. */
  popupTransport?: PopupTransport<SidebarPopupMessage, PagePopupMessage>;
  /**
   * The elements a held-back page's topbar and its login overlay are drawn in
   * (host/topbar.ts); no topbar is drawn when either is absent.
   */
  topbar?: HTMLElement;
  login?: HTMLElement;
  /** Create the webhost's topbar; the real one watches the daemon. */
  createTopbar?: typeof createWebhostTopbar;
}

/**
 * Tell ON_GATES the roster's shown cold gates on every push over CTX that
 * carries the workspaces tree (`roster-streams.ts`): a push leaving the
 * tree out left its gates as they were.
 *
 * The gate is drawn from the roster (`WorkspaceRoster.cold_gates`), which the
 * sidebar's document watches too; each document watches its own, since the
 * two run in separate web views. The stream is STANDING, so the stop is the
 * only thing that closes it.
 */
export function watchColdGates(
  ctx: DaemonContext,
  onGates: (gates: WorkspaceRoster["coldGates"]) => void,
): StreamHandle {
  const intake = createRosterIntake();
  const handle: StreamHandle = watchStream(ctx, {
    name: "WatchWorkspaceRoster",
    schema: WatchWorkspaceRosterResponseSchema,
    open: (_client, signal) => ctx.streams.watch("roster", {}, signal),
    plannedEnding: (response) => response.push.case === "ending",
    onEnd: () => intake.reset(),
    onPush: (response) => {
      const push = rosterPushOf(response);
      const streams = applyOrReopen(intake, push, () => handle.reopen());
      if (streams !== null && push.workspaces !== undefined) onGates(streams.workspaces.coldGates);
    },
  });
  return handle;
}

/**
 * Start the webhost's services for HOST, served from WIN's origin, on RUNTIME's connection.
 *
 * Services that cannot start are filed in the webhost's failure sink, never
 * thrown past the chrome view.
 * Answers the stop.
 */
export function startWebhostServices(
  doc: Document,
  win: Window,
  host: Host,
  runtime: WebhostRuntime,
  deps: WebhostServicesDeps = {},
): { dispose(): void } {
  const started = startWebhostDocument(runtime, doc, win, deps);
  const { ctx, failures } = started;

  let stop = (): void => undefined;
  try {
    log.info("the webhost is starting its services", { operation: "webhost.services-start", context: {} });
    // THE SHOWN WORKSPACE'S COLD GATE follows the roster, the page shown and
    // the height and admissions Emacs told, whether or not the page is loaded.
    const gateEl = deps.gate;
    const gate: WebhostGate | null =
      gateEl === undefined
        ? null
        : (deps.createGate ?? createWebhostGate)({
            doc,
            el: gateEl,
            ctx,
          });
    const coldGates = gate === null ? null : (deps.watchColdGates ?? watchColdGates)(ctx, (gates) => gate.setGates(gates));
    const stopHeight = gate === null ? () => undefined : host.onGateHeight((pixels) => gate.setHeight(pixels));
    const stopAdmitted = gate === null ? () => undefined : host.onGateAdmission((id, admitted) => gate.setAdmitted(id, admitted));
    const stopShown = gate === null ? () => undefined : host.onShown((id) => gate.setShown(id));
    // THE SHOWN HELD-BACK PAGE'S LOAD BUTTON follows the host's holds.
    const loadEl = deps.load;
    const loadButton: WebhostLoadButton | null =
      loadEl === undefined ? null : (deps.createLoadButton ?? createWebhostLoadButton)({ el: loadEl, ctx });
    const stopHeldBack =
      loadButton === null ? () => undefined : host.onHeldBackShown((shown) => loadButton.setShown(shown));
    // A DISMISS KEY IN THE WEBHOST closes the shown page's overlays too
    // (overlay/dismiss.ts), relayed to the page as the sidebar's is.
    const dismissRelay = deps.popupTransport ?? sidebarPopupRelay(ctx);
    const stopDismissKey = overlayDismissal(doc).onDismissKey(() => dismissRelay.post({ kind: "dismissKey" }));
    // THE SHOWN HELD-BACK PAGE'S TOPBAR follows the same holds: only the feed
    // waits for the load button.
    const topbar: WebhostTopbar | null =
      deps.topbar === undefined || deps.login === undefined
        ? null
        : (deps.createTopbar ?? createWebhostTopbar)({ el: deps.topbar, loginEl: deps.login, ctx });
    const stopTopbar = topbar === null ? () => undefined : host.onHeldBackShown((shown) => topbar.setShown(shown));
    stop = () => {
      stopDismissKey();
      dismissRelay.close();
      stopTopbar();
      topbar?.dispose();
      stopShown();
      stopHeight();
      stopAdmitted();
      stopHeldBack();
      coldGates?.cancel();
      loadButton?.dispose();
      gate?.dispose();
    };
  } catch (err) {
    // THE FAILURE SINK RECORDS IT, at ERROR with its cause: one record.
    failures.report(bootFailed(errorCause(err)));
  }
  return {
    dispose: () => {
      stop();
      started.dispose();
    },
  };
}
