/**
 * topbar — THE WEBHOST'S CHROME VIEW DRAWS THE TOPBAR OF A HELD-BACK PAGE
 * (owner request, 2026-12-19).
 *
 * A cold-gated workspace's page is held back until the user asks for it
 * (host/load-button.ts), and the chrome view stands where the page would be.
 * The topbar is not the feed: it is cheap, it is what says which workspace the
 * user is in, and its controls work without the page. So while a held-back
 * page is shown, this mounts the topbar over the webhost's own daemon context
 * addressed to that workspace, exactly as the workspace page mounts its own
 * (main.ts); only the feed waits for the load button's click. The load button
 * and the gate stand below it.
 *
 * A TOPBAR WATCHES ONE WORKSPACE FOR ITS WHOLE MOUNT (`TopbarHandle.watch`),
 * so a change of the shown held-back page tears the topbar down and mounts a
 * fresh one. The login overlay its account chip opens is mounted with it.
 */
import { create } from "@bufbuild/protobuf";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { pageFocusLeft, type FocusLeft } from "../focus-left.js";
import { createLogger } from "../log.js";
import { mountLoginOverlay, type LoginHandle } from "../login/login.js";
import type { PageSeen } from "../page-seen.js";
import type { AppContext, DaemonContext } from "../rpc/context.js";
import { mountTopbar, type TopbarHandle } from "../topbar/topbar.js";
import type { HeldBackPage } from "./host.js";

const log = createLogger("webapp.host.topbar");

/** The id of the webhost's topbar element. */
export const WEBHOST_TOPBAR_ID = "topbar";

/** The id of the webhost's login overlay element. */
export const WEBHOST_LOGIN_ID = "login-overlay";

/** A page-seen that is always seen: the webhost's topbar is drawn only on screen. */
const ALWAYS_SEEN: PageSeen = {
  isSeen: () => true,
  noteCurrent: () => undefined,
  onChange: () => () => undefined,
  dispose: () => undefined,
};

/** What the webhost's topbar needs from its environment, injectable for tests. */
export interface WebhostTopbarEnv {
  /** The element the topbar is drawn in. */
  readonly el: HTMLElement;
  /** The element the topbar's login overlay is drawn in. */
  readonly loginEl: HTMLElement;
  /** The webhost's own daemon context, which the topbar's stream and calls go through. */
  readonly ctx: DaemonContext;
  /** Mount the topbar; the real one is the workspace page's. */
  readonly mount?: (host: HTMLElement, deps: { focusLeft: FocusLeft }) => TopbarHandle;
  /** Mount the login overlay; the real one is the workspace page's. */
  readonly mountLogin?: (host: HTMLElement, ctx: AppContext) => LoginHandle;
}

/** The webhost's topbar. */
export interface WebhostTopbar {
  /** The held-back page shown now, or null for none (`Host.onHeldBackShown`). */
  setShown(shown: HeldBackPage | null): void;
  /** Stop, and draw nothing. */
  dispose(): void;
}

/**
 * The context the topbar of PAGE answers through: the webhost's own daemon
 * context, addressed to PAGE's workspace. The daemon context is the prototype,
 * so its live members (`client`, re-read per call) stay live.
 */
function topbarContext(ctx: DaemonContext, page: HeldBackPage): AppContext {
  return Object.create(ctx, {
    workspace: { value: create(WorkspaceRefSchema, { id: page.id, dir: page.dir }) },
    seen: { value: ALWAYS_SEEN },
    composerEnabled: { value: false },
  }) as AppContext;
}

/** The topbar and login overlay mounted for one held-back page. */
interface Mounted {
  readonly page: HeldBackPage;
  readonly topbar: TopbarHandle;
  readonly login: LoginHandle;
}

/** Create the webhost's topbar over ENV. */
export function createWebhostTopbar(env: WebhostTopbarEnv): WebhostTopbar {
  const { el, loginEl, ctx } = env;
  const mount = env.mount ?? mountTopbar;
  const mountLogin = env.mountLogin ?? mountLoginOverlay;
  el.id = WEBHOST_TOPBAR_ID;
  el.setAttribute("data-component", "topbar");
  el.hidden = true;
  loginEl.id = WEBHOST_LOGIN_ID;
  loginEl.setAttribute("data-component", "login-overlay");
  loginEl.hidden = true;
  let mounted: Mounted | null = null;

  /** Take the mounted topbar down and leave both elements empty. */
  const clear = (): void => {
    if (mounted === null) return;
    mounted.topbar.dispose();
    mounted.login.dispose();
    el.replaceChildren();
    loginEl.replaceChildren();
    mounted = null;
  };

  return {
    setShown(next) {
      if (next?.id === mounted?.page.id && next?.dir === mounted?.page.dir) return;
      clear();
      el.hidden = next === null;
      if (next === null) return;
      const appCtx = topbarContext(ctx, next);
      const topbar = mount(el, { focusLeft: pageFocusLeft() });
      const login = mountLogin(loginEl, appCtx);
      mounted = { page: next, topbar, login };
      topbar.watch(appCtx, { openLogin: (control) => login.open(control) });
      log.info("a held-back page is shown; the webhost draws its topbar", {
        operation: "webhost.topbar.drawn",
        context: { workspace: next.id },
      });
    },
    dispose() {
      clear();
      el.hidden = true;
    },
  };
}
