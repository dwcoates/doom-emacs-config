/**
 * protocol — THE MESSAGES BETWEEN EMACS AND A WORKSPACE PAGE.
 *
 * EACH PAGE IS A WEB VIEW OF ITS OWN (owner ruling, 2026-12-14). Every
 * workspace page used to be an iframe of one webhost web view, so every page
 * shared one WebKit web content process: after about 1400 page loads that
 * process held 1.2 GB with one page loaded, above WebKit's memory-pressure
 * line, and its relief stalled every page's main thread every 30 seconds
 * (`daemon.webprocess.stall_beat`). Now Emacs owns one xwidget per loaded
 * page (lisp/webhost.el), each in a process of its own, so a page's memory
 * ends with its process when the page unloads. Emacs attaches every page view
 * to its frame's window the moment it creates it, hidden until shown, so
 * WebKit runs every page as visible and a switch never waits on a frozen page.
 *
 * WHY MESSAGES. Emacs reaches into a page only by evaluating a script in it,
 * and a page reaches Emacs only by posting a string on its web view's message
 * handler. The two speak only through these messages, each tagged with
 * {@link HOST_CHANNEL} so nothing else is mistaken for one:
 *
 *   Emacs -> page  `window.zettelPage.post(MESSAGE)` (host/embed.ts):
 *                  presence, the commands Emacs gives a workspace page, and
 *                  its gate band's slot;
 *   page -> Emacs  `window.webkit.messageHandlers.zettel.postMessage(JSON)`
 *                  (an xwidget `script-message` event): hello (replay my
 *                  state), and the facts Emacs reads back.
 *
 * Emacs reads these facts synchronously, so every fact Emacs reads about a
 * page is PUSHED to Emacs by the page when it changes, and Emacs answers from
 * its mirror.
 */

import { focusMovedCause, type FocusMovedCause } from "../focus-left.js";
import type { WindowLevel } from "../../../agent-shim/logging/ts/level-window.js";

export { emacsMessageHandler, type EmacsMessageHandler } from "./emacs-handler.js";

/** The tag every message of this protocol carries. */
export const HOST_CHANNEL = "zettel-workspace-host";

/** What a page reports drawn: an opening page, or a refused open. */
export type DrawnWhat = "page" | "refused";

/** host -> page: whether the host is showing this page now. */
interface PresenceMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "presence";
  readonly shown: boolean;
  /**
   * When the user's switch that made this show began: the wall-clock instant
   * (Unix milliseconds) Emacs took the switch keystroke. The page measures the
   * switch from it (switch-latency.ts). ABSENT when the show was not a switch
   * the user made in Emacs, and on every message but the one first telling a
   * listening page it is shown; a host from a build before it never sends it.
   */
  readonly switchStartedAtMs?: number;
  /**
   * When the reload that loaded this page began: the wall-clock instant (Unix
   * milliseconds) Emacs started it, the host's reload or the page's own. The
   * page measures how long it stood blank from it (reload-blank.ts). ABSENT
   * when the page was not loaded by a reload (a tab opening, the editor's
   * first host load), and on every message but the one its hello replays.
   */
  readonly reloadStartedAtMs?: number;
  /**
   * When Emacs found this page's workspace's host stream detached or handed
   * on by a daemon change: the wall-clock instant (Unix milliseconds). The
   * page measures how long the workspace could not be used from it
   * (viewed-downtime.ts). ABSENT when no daemon change preceded the load, and
   * on every message but the one its hello replays.
   */
  readonly downtimeStartedAtMs?: number;
}

/** host -> page: close every overlay over the feed (overlay/dismiss.ts): RET or escape in Emacs's composer, a sent prompt, an answered gate, or a dismiss key outside the page. */
interface DismissOverlaysMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "dismissOverlays";
}

/**
 * host -> page: Emacs moved its focus: the selected Emacs window changed,
 * Emacs's frame lost the focus (cause `window`), or the user typed or clicked
 * in the composer (cause `composer`). The page lets go of every notice the
 * pointer raised on it (focus-left.ts). Sent to every page, since a page the
 * host holds behind the shown one must not keep one either. A message
 * without a cause reads as `window` (`focusMovedCause`).
 */
interface FocusMovedMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "focusMoved";
  readonly cause: FocusMovedCause;
}

/**
 * host -> page: whether persistent wifi's lid-closed quiet state stands
 * (quiet.ts). Sent to every page when it changes, and to a page that says
 * hello while it stands.
 */
interface QuietMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "quiet";
  readonly quiet: boolean;
}

/**
 * host -> page: the reader pressed the webhost's chrome view (the load
 * button and gate of a workspace with no page loaded): a click inside the
 * webapp outside every page, which ends what a click on the page's own
 * background would (webhost-pressed.ts). The chrome view tells Emacs, and
 * Emacs tells every page, since a press never lands in a page's document.
 */
interface WebhostPressedMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "webhostPressed";
}

/**
 * host -> page: the log level the page records at. A level other than info is
 * a window ending at UNTILMS (epoch ms; proto/vocab/log-level-window.json); info,
 * with no end, closes any window. A profiling session raises every page this
 * way while it runs, and the host replays a standing window to a page that
 * says hello before it ends.
 */
interface LogLevelMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "logLevel";
  readonly level: WindowLevel;
  readonly untilMs: number | null;
}

/**
 * One of the editor's held-prompt ingress entries, as the editor wrote it:
 * its idempotency key, when it was written (an RFC 3339 instant), and the
 * `conversation.v1.UserSaid` in protojson. The page decodes `said` itself
 * (host/embed.ts), so the host relays it untouched.
 */
export interface HeldIngressWireEntry {
  readonly key: string;
  readonly queuedAt: string;
  readonly said: Record<string, unknown>;
}

/**
 * host -> page: the editor's prompts waiting in the held-prompt ingress for
 * this workspace, the whole list every time it changes, and replayed on hello.
 * The held section draws them while the page cannot reach the daemon.
 */
interface HeldIngressMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "heldIngress";
  readonly entries: readonly HeldIngressWireEntry[];
}

/**
 * host -> page: a notice from the editor's composer (a send that was
 * refused, rejected or failed, never one that went as asked). The composer has
 * no mode line; the footer draws the notice over its activity line for five
 * seconds (footer/editor-notice.ts). Never replayed on hello: a notice is over
 * once its window passes.
 */
interface EditorNoticeMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "editorNotice";
  readonly text: string;
}

/**
 * host -> page: whether the page may draw its workspace's cold gate. THE GATE
 * AND THE COMPOSER ARE NEVER DRAWN TOGETHER: Emacs lays the composer out, so it
 * alone says when the composer is off screen for the gate (ADMITTED), and it
 * withdraws the gate before the composer is back (lisp/window.el,
 * `zettel-workspace-window-sync-gate-admission`). A page starts withdrawn. Replayed
 * on hello while admitted.
 */
interface GateAdmittedMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "gateAdmitted";
  readonly admitted: boolean;
}

/**
 * host -> page: the height every workspace's cold gate takes at the page's
 * bottom, in pixels, border included: the composer's, whose window Emacs hides
 * while a gate stands (lisp/window.el). Told whenever the composer's changes. The page draws its own workspace's gate in
 * that band (host/gate.ts) and lays its feed out above it, so a gate that
 * grows (its compact submenu) shrinks the feed rather than covering it (owner
 * ruling, 2026-12-14). Replayed on hello.
 */
interface GateDockMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "gateDock";
  readonly pixels: number;
}

/**
 * host -> page: how far below the sidebar's window top this page's view
 * starts, in pixels (negative when it starts above): Emacs measures both
 * windows. The page draws a sidebar row's popups on the row's line, offset by
 * this (host/sidebar-offset.ts). Sent to every page when it changes, and
 * replayed on hello.
 */
interface SidebarOffsetMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "sidebarOffset";
  readonly pixels: number;
}

/** Every message the host sends a page. */
export type HostToPage =
  | GateAdmittedMessage
  | GateDockMessage
  | SidebarOffsetMessage
  | HeldIngressMessage
  | EditorNoticeMessage
  | LogLevelMessage
  | PresenceMessage
  | DismissOverlaysMessage
  | FocusMovedMessage
  | QuietMessage
  | WebhostPressedMessage;

/** page -> host: the page booted; send it everything it should know. */
interface HelloMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "hello";
}

/** page -> host: the page's conversation is on screen. */
interface DrawnMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "drawn";
  readonly what: DrawnWhat;
}

/** page -> host: the page's selection, and whether the page has focus. */
interface SelectionMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "selection";
  /** The selected text; null only when the page has no selection object. */
  readonly text: string | null;
  readonly focused: boolean;
}

/**
 * page -> host: the words of a final response the page holds highlighted
 * (feed/response-highlight.ts), or null when it holds none. The highlight
 * outlives the reader's selection, which WebKit drops when Emacs's composer
 * takes the focus, so Emacs copies these words (`s-c` in the composer) from
 * the host's mirror rather than from the selection.
 */
interface ResponseHighlightMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "responseHighlight";
  readonly words: string | null;
}

/** page -> host: whether a text field holds the page's keyboard focus. */
interface EditingMessage {
  readonly channel: typeof HOST_CHANNEL;
  readonly kind: "editing";
  readonly editing: boolean;
}

/** Every message a page sends the host. */
export type PageToHost =
  | HelloMessage
  | DrawnMessage
  | SelectionMessage
  | ResponseHighlightMessage
  | EditingMessage;

function isRecord(value: unknown): value is Record<string, unknown> {
  return typeof value === "object" && value !== null;
}

/**
 * DATA as a host-to-page message, or null when it is not one of ours. A message
 * that carries our channel but not a shape this build knows is ALSO null; the
 * receiver logs it, because a host and a page from two different builds are
 * the one way that happens.
 */
export function parseHostToPage(data: unknown): HostToPage | null {
  if (!isRecord(data) || data.channel !== HOST_CHANNEL) return null;
  switch (data.kind) {
    case "presence": {
      if (typeof data.shown !== "boolean") return null;
      const instant = (value: unknown): number | null | undefined =>
        value === undefined ? undefined : typeof value === "number" && Number.isFinite(value) ? value : null;
      const switchStartedAtMs = instant(data.switchStartedAtMs);
      const reloadStartedAtMs = instant(data.reloadStartedAtMs);
      const downtimeStartedAtMs = instant(data.downtimeStartedAtMs);
      if (switchStartedAtMs === null || reloadStartedAtMs === null || downtimeStartedAtMs === null) return null;
      return {
        channel: HOST_CHANNEL,
        kind: "presence",
        shown: data.shown,
        ...(switchStartedAtMs === undefined ? {} : { switchStartedAtMs }),
        ...(reloadStartedAtMs === undefined ? {} : { reloadStartedAtMs }),
        ...(downtimeStartedAtMs === undefined ? {} : { downtimeStartedAtMs }),
      };
    }
    case "dismissOverlays":
      return { channel: HOST_CHANNEL, kind: "dismissOverlays" };
    case "sidebarOffset":
      return typeof data.pixels === "number" && Number.isFinite(data.pixels)
        ? { channel: HOST_CHANNEL, kind: "sidebarOffset", pixels: data.pixels }
        : null;
    case "gateAdmitted":
      return typeof data.admitted === "boolean"
        ? { channel: HOST_CHANNEL, kind: "gateAdmitted", admitted: data.admitted }
        : null;
    case "gateDock":
      return typeof data.pixels === "number" && Number.isFinite(data.pixels) && data.pixels > 0
        ? { channel: HOST_CHANNEL, kind: "gateDock", pixels: data.pixels }
        : null;
    case "focusMoved": {
      const cause = focusMovedCause(data.cause);
      return cause === null ? null : { channel: HOST_CHANNEL, kind: "focusMoved", cause };
    }
    case "quiet":
      return typeof data.quiet === "boolean" ? { channel: HOST_CHANNEL, kind: "quiet", quiet: data.quiet } : null;
    case "webhostPressed":
      return { channel: HOST_CHANNEL, kind: "webhostPressed" };
    case "logLevel": {
      if (!isWindowLevel(data.level)) return null;
      if (data.level === "info") {
        return data.untilMs === null ? { channel: HOST_CHANNEL, kind: "logLevel", level: "info", untilMs: null } : null;
      }
      return typeof data.untilMs === "number" && Number.isFinite(data.untilMs)
        ? { channel: HOST_CHANNEL, kind: "logLevel", level: data.level, untilMs: data.untilMs }
        : null;
    }
    case "heldIngress": {
      if (!Array.isArray(data.entries)) return null;
      const entries = data.entries.map(parseHeldIngressEntry);
      return entries.every((e): e is HeldIngressWireEntry => e !== null)
        ? { channel: HOST_CHANNEL, kind: "heldIngress", entries }
        : null;
    }
    case "editorNotice":
      return typeof data.text === "string" && data.text !== ""
        ? { channel: HOST_CHANNEL, kind: "editorNotice", text: data.text }
        : null;
    default:
      return null;
  }
}

/** Whether VALUE names a log level of the shared vocabulary. */
function isWindowLevel(value: unknown): value is WindowLevel {
  return value === "debug" || value === "info" || value === "warn" || value === "error";
}

/** DATA as one held-prompt ingress entry, or null when it is not one. */
export function parseHeldIngressEntry(data: unknown): HeldIngressWireEntry | null {
  if (!isRecord(data) || typeof data.key !== "string" || data.key === "") return null;
  if (typeof data.queuedAt !== "string" || !Number.isFinite(Date.parse(data.queuedAt))) return null;
  if (!isRecord(data.said) || Array.isArray(data.said)) return null;
  return { key: data.key, queuedAt: data.queuedAt, said: data.said };
}

/** DATA as a page-to-host message, or null when it is not one of ours. */
export function parsePageToHost(data: unknown): PageToHost | null {
  if (!isRecord(data) || data.channel !== HOST_CHANNEL) return null;
  switch (data.kind) {
    case "hello":
      return { channel: HOST_CHANNEL, kind: "hello" };
    case "drawn":
      return data.what === "page" || data.what === "refused"
        ? { channel: HOST_CHANNEL, kind: "drawn", what: data.what }
        : null;
    case "selection":
      return (data.text === null || typeof data.text === "string") && typeof data.focused === "boolean"
        ? { channel: HOST_CHANNEL, kind: "selection", text: data.text, focused: data.focused }
        : null;
    case "responseHighlight":
      return data.words === null || (typeof data.words === "string" && data.words !== "")
        ? { channel: HOST_CHANNEL, kind: "responseHighlight", words: data.words }
        : null;
    case "editing":
      return typeof data.editing === "boolean" ? { channel: HOST_CHANNEL, kind: "editing", editing: data.editing } : null;
    default:
      return null;
  }
}

/** Whether DATA carries this protocol's channel, whatever its shape. */
export function onHostChannel(data: unknown): boolean {
  return isRecord(data) && data.channel === HOST_CHANNEL;
}
