/**
 * sidebar-popup-relay — the two ends of the daemon's relay of the sidebar's
 * popups (agentrepl.v1 sidebar_popup_relay.proto, daemon/internal/popuprelay):
 * the sidebar's, which posts each change of its popup and hears what the
 * reader does on the page's copy, and the shown page's, which hears the
 * changes and posts the gestures. Each end is a PopupTransport of
 * sidebar-popups.ts's vocabulary; this module alone speaks the wire's.
 *
 * WHY THROUGH THE DAEMON (owner ruling, 2026-12-14). Each workspace page is a
 * web view of its own, at its own origin, so no BroadcastChannel reaches it
 * from the sidebar, and Emacs is kept out of the path.
 *
 * ORDER IS KEPT. A change is a unary call, and calls made back to back can be
 * answered in any order, so each end makes its calls one after another: a
 * change goes out only once the one before it was answered. A hide therefore
 * never overtakes the show it closes.
 *
 * THE PAGE HEARS ONLY WHILE IT IS SHOWN. The page holds its popup stream
 * exactly while Emacs shows it (its presence), which is how the daemon knows
 * which page draws the popup; the daemon hands it the standing popup as it
 * subscribes. A page that stops being shown drops its copy at once.
 */
import { create, type MessageInitShape } from "@bufbuild/protobuf";

import { RelaySidebarPopupResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_relay_sidebar_popup_pb";
import { ReplyToSidebarPopupResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_reply_to_sidebar_popup_pb";
import {
  WatchSidebarPopupRepliesResponseSchema,
  type WatchSidebarPopupRepliesResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_sidebar_popup_replies_pb";
import {
  WatchSidebarPopupsResponseSchema,
  type WatchSidebarPopupsResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_sidebar_popups_pb";
import {
  type SidebarPopupToPageSchema,
  SidebarPopupToSidebarSchema,
  type SidebarPopupToPage,
  type SidebarPopupToSidebar,
} from "../../../proto/gen/ts/agentrepl/v1/sidebar_popup_relay_pb";
import { createListeners } from "../listeners.js";
import { createLogger } from "../log.js";
import type { Presence } from "../presence.js";
import type { PageStreams } from "../rpc/page-streams.js";
import { watchStream, type StreamContext, type StreamHandle } from "../rpc/streams.js";
import { callUnary, type UnaryContext } from "../rpc/unary.js";
import type {
  PagePopupMessage,
  PopupDismissCause,
  PopupTransport,
  SidebarPopupMessage,
} from "./sidebar-popups.js";

const log = createLogger("webapp.host.sidebar-popup-relay");

/** What either end needs of its document's daemon context. */
export type RelayContext = StreamContext & UnaryContext & { readonly streams: PageStreams };

// ---------------------------------------------------------------------------
// The wire vocabulary, both ways.
// ---------------------------------------------------------------------------

/** MESSAGE as the change the sidebar SIDEBAR relays. */
export function toPageChange(message: SidebarPopupMessage, sidebar: string): MessageInitShape<typeof SidebarPopupToPageSchema> {
  const from = { sidebar: { page: sidebar } };
  switch (message.kind) {
    case "show":
      return {
        ...from,
        change: {
          case: "show",
          value: {
            key: message.key,
            revision: message.revision,
            markup: message.html,
            rowLine: { top: message.top, bottom: message.bottom },
          },
        },
      };
    case "hide":
      return { ...from, change: { case: "hide", value: { key: message.key } } };
    case "dismissKey":
      return { ...from, change: { case: "dismissKey", value: {} } };
  }
}

/**
 * CHANGE as this module's message and the sidebar that made it, or null for
 * a change of an arm this build does not name, which is recorded.
 */
export function fromPageChange(change: SidebarPopupToPage): { sidebar: string; message: SidebarPopupMessage } | null {
  const sidebar = change.sidebar?.page ?? "";
  const arm = change.change;
  switch (arm.case) {
    case "show":
      return {
        sidebar,
        message: {
          kind: "show",
          key: arm.value.key,
          revision: arm.value.revision,
          html: arm.value.markup,
          top: arm.value.rowLine?.top ?? 0,
          bottom: arm.value.rowLine?.bottom ?? 0,
        },
      };
    case "hide":
      return { sidebar, message: { kind: "hide", key: arm.value.key } };
    case "dismissKey":
      return { sidebar, message: { kind: "dismissKey" } };
    default:
      log.warn("the page heard a sidebar popup change it cannot read", {
        operation: "page.sidebar-popup.unreadable",
        context: { sidebar },
      });
      return null;
  }
}

/** MESSAGE as the gesture the page hands back. */
export function toSidebarGesture(message: PagePopupMessage): MessageInitShape<typeof SidebarPopupToSidebarSchema> {
  switch (message.kind) {
    case "pointer":
      return {
        gesture: {
          case: "pointer",
          value: { key: message.key, crossing: message.inside ? { case: "entered", value: {} } : { case: "left", value: {} } },
        },
      };
    case "click":
      return { gesture: { case: "click", value: { key: message.key, revision: message.revision, element: { indices: [...message.path] } } } };
    case "input":
      return {
        gesture: {
          case: "input",
          value: { key: message.key, revision: message.revision, element: { indices: [...message.path] }, value: message.value },
        },
      };
    case "dismiss":
      return { gesture: { case: "dismiss", value: { key: message.key, cause: { case: message.cause, value: {} } } } };
  }
}

/** GESTURE as this module's message, or null for an arm this build does not name, which is recorded. */
export function fromSidebarGesture(gesture: SidebarPopupToSidebar): PagePopupMessage | null {
  const arm = gesture.gesture;
  switch (arm.case) {
    case "pointer": {
      const crossing = arm.value.crossing.case;
      if (crossing === undefined) break;
      return { kind: "pointer", key: arm.value.key, inside: crossing === "entered" };
    }
    case "click":
      return { kind: "click", key: arm.value.key, revision: arm.value.revision, path: arm.value.element?.indices ?? [] };
    case "input":
      return { kind: "input", key: arm.value.key, revision: arm.value.revision, path: arm.value.element?.indices ?? [], value: arm.value.value };
    case "dismiss": {
      const cause: PopupDismissCause | undefined = arm.value.cause.case;
      if (cause === undefined) break;
      return { kind: "dismiss", key: arm.value.key, cause };
    }
    case undefined:
      break;
  }
  log.warn("the sidebar heard a popup gesture it cannot read", {
    operation: "sidebar.popup-relay.unreadable",
    context: { gesture: arm.case ?? "unset" },
  });
  return null;
}

/** A queue of calls run one after another, each only once the one before it settled. */
function inOrder(): (call: () => Promise<unknown>) => void {
  let last: Promise<unknown> = Promise.resolve();
  return (call) => {
    // A failed call was logged by `callUnary`, its owner; the next one still goes.
    last = last.then(call).catch(() => undefined);
  };
}

// ---------------------------------------------------------------------------
// The sidebar's end.
// ---------------------------------------------------------------------------

/** The sidebar's end of the relay, over its document's context CTX. */
export function sidebarPopupRelay(ctx: RelayContext): PopupTransport<SidebarPopupMessage, PagePopupMessage> {
  /** The sidebar's token: its own page id, which its reply stream names. */
  const sidebar = ctx.streams.page;
  const listeners = createListeners<[PagePopupMessage]>();
  const enqueue = inOrder();
  const replies: StreamHandle = watchStream<WatchSidebarPopupRepliesResponse>(ctx, {
    name: "WatchSidebarPopupReplies",
    schema: WatchSidebarPopupRepliesResponseSchema,
    open: (_client, signal) => ctx.streams.watch("sidebarPopupReplies", { sidebar: { page: sidebar } }, signal),
    plannedEnding: (res) => res.frame.case === "ending",
    onPush: (res) => {
      if (res.frame.case !== "gesture") return;
      const message = fromSidebarGesture(res.frame.value);
      if (message !== null) listeners.notify(message);
    },
  });
  return {
    post(message) {
      const change = toPageChange(message, sidebar);
      enqueue(async () => {
        const response = await callUnary(
          ctx,
          "RelaySidebarPopup",
          (client) => client.relaySidebarPopup({ change }),
          RelaySidebarPopupResponseSchema,
        );
        if (response.result.case === "success" && response.result.value.outcome.case === "noPage") {
          log.debug("no page is shown to draw the sidebar's popup; the daemon keeps it for the next", {
            operation: "sidebar.popup-relay.no-page",
            context: { change: message.kind },
          });
        }
      });
    },
    onMessage(listener) {
      return listeners.add(listener);
    },
    close() {
      replies.cancel();
      listeners.clear();
    },
  };
}

// ---------------------------------------------------------------------------
// The page's end.
// ---------------------------------------------------------------------------

/** The page's end of the relay, over its context CTX, listening while PRESENCE says it is shown. */
export function pagePopupRelay(
  ctx: RelayContext,
  presence: Pick<Presence, "shown" | "onChange">,
): PopupTransport<PagePopupMessage, SidebarPopupMessage> {
  const listeners = createListeners<[SidebarPopupMessage]>();
  const enqueue = inOrder();
  /** The sidebar the copy drawn now came from, whom every gesture answers; null before any show. */
  let sidebar: string | null = null;
  /** The key of the copy drawn now, dropped when the page stops being shown. */
  let drawn: string | null = null;
  let stream: StreamHandle | null = null;

  const hear = (res: WatchSidebarPopupsResponse): void => {
    if (res.frame.case !== "change") return;
    const heard = fromPageChange(res.frame.value);
    if (heard === null) return;
    if (heard.message.kind === "show") {
      sidebar = heard.sidebar;
      drawn = heard.message.key;
    } else if (heard.message.kind === "hide" && heard.message.key === drawn) {
      drawn = null;
    }
    listeners.notify(heard.message);
  };

  const follow = (): void => {
    if (presence.shown() && stream === null) {
      stream = watchStream<WatchSidebarPopupsResponse>(ctx, {
        name: "WatchSidebarPopups",
        schema: WatchSidebarPopupsResponseSchema,
        open: (_client, signal) => ctx.streams.watch("sidebarPopups", {}, signal),
        plannedEnding: (res) => res.frame.case === "ending",
        onPush: hear,
      });
      return;
    }
    if (!presence.shown() && stream !== null) {
      stream.cancel();
      stream = null;
      // THE COPY GOES WITH THE SHOW: the page switched to draws it now, from
      // the standing popup the daemon hands it.
      if (drawn !== null) {
        const key = drawn;
        drawn = null;
        listeners.notify({ kind: "hide", key });
      }
    }
  };
  const stopPresence = presence.onChange(() => follow());
  follow();

  return {
    post(message) {
      const to = sidebar;
      if (to === null) {
        log.error("the page answered a sidebar popup no sidebar showed it", {
          operation: "page.sidebar-popup.no-sidebar",
          context: { gesture: message.kind, key: message.key },
        });
        throw new Error(`agent-repl: a ${message.kind} on a sidebar popup copy no sidebar showed`);
      }
      const gesture = create(SidebarPopupToSidebarSchema, toSidebarGesture(message));
      enqueue(async () => {
        const response = await callUnary(
          ctx,
          "ReplyToSidebarPopup",
          (client) => client.replyToSidebarPopup({ sidebar: { page: to }, gesture }),
          ReplyToSidebarPopupResponseSchema,
        );
        if (response.result.case === "success" && response.result.value.outcome.case === "noSidebar") {
          log.info("the sidebar that drew the popup is gone; the page drops its copy", {
            operation: "page.sidebar-popup.sidebar-gone",
            context: { sidebar: to, key: message.key },
          });
          if (drawn === message.key) {
            drawn = null;
            listeners.notify({ kind: "hide", key: message.key });
          }
        }
      });
    },
    onMessage(listener) {
      return listeners.add(listener);
    },
    close() {
      stopPresence();
      stream?.cancel();
      stream = null;
      listeners.clear();
    },
  };
}
