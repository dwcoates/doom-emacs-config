/**
 * The page's address: which workspace this webview is showing, where that
 * workspace lives on the daemon's host, and whether the browser-local dev
 * composer is on.
 *
 * `?workspace=<id>&dir=<dir>` — BOTH REQUIRED, both URL-encoded. The id is the
 * identity (daemon-minted, opaque, compared byte-wise, never derived from a
 * path); the dir is the normalized worktree directory the ref carries for
 * display and for opening files. A page missing either is addressed at nothing
 * and cannot mount anything, which is a BOOT FAILURE — hence a throw rather
 * than a "no workspace" state nothing downstream could draw.
 *
 * `&log_level=<level>` carries the daemon process's effective
 * `AGENT_REPL_LOG_LEVEL` into the browser, whose JavaScript cannot read process
 * environment directly. A missing value uses the contract's `info` level for
 * ordinary browser development; an invalid value is a boot failure.
 * `&log_level_until=<unix seconds>` is the end of that level's window: a level
 * other than info holds only inside it (proto/vocab/log-level-window.json), so
 * a page reloaded from an address whose window has ended boots at info.
 *
 * `&editor=<id>` is the Emacs process whose web view holds this page
 * (agentrepl.v1.EditorInstance), which the page states unchanged on its stream
 * so the daemon counts the view against that editor's own reports of it. An
 * Emacs of a build before it sends none; an empty one is a boot failure.
 *
 * `&composer=1` turns on the browser-local composer. Production runs
 * composer-less: the root composer is host-native (Emacs), and this flag
 * exists for developing the composer surface in an ordinary browser tab.
 *
 * `?host=1` is a different page altogether: Emacs's chrome view, the web view
 * that draws what every page shares (src/host/host.ts). It carries no
 * workspace and is read by {@link isHostAddress}, before any of the above.
 * `?sidebar=1` is the other: the workspaces rail in a web view of its own
 * (src/host/sidebar-page.ts), read by {@link isSidebarAddress}.
 *
 * Any other query parameter is IGNORED, not refused: the address is what this
 * page reads out of the URL, and an unrecognized parameter is somebody else's
 * (a cache buster, a host's own bookkeeping), never a view instruction.
 */
import { parseClientLogLevel, type ClientLogLevel } from "../log.js";

export interface PageAddress {
  /** The daemon-minted workspace id, URL-decoded and echoed verbatim after. */
  workspaceId: string;
  /** The workspace's normalized worktree directory. Display, not identity. */
  workspaceDir: string;
  /** Whether the browser-local dev composer is enabled. */
  composer: boolean;
  /** The effective `AGENT_REPL_LOG_LEVEL` delivered by the host. */
  logLevel: ClientLogLevel;
  /** The end of that level's window, Unix seconds as delivered; undefined when absent. */
  logLevelUntil: string | undefined;
  /** The Emacs process whose web view holds the page; undefined from an Emacs of a build before it. */
  editor: string | undefined;
}

/** Read the page address out of a `location.search` string. */
export function pageAddress(search: string): PageAddress {
  const params = new URLSearchParams(search);
  const workspaceId = params.get("workspace");
  if (workspaceId === null || workspaceId === "") {
    throw new Error("the page address carries no ?workspace=<id>; there is nothing to show");
  }
  const workspaceDir = params.get("dir");
  if (workspaceDir === null || workspaceDir === "") {
    throw new Error("the page address carries no &dir=<dir>; the workspace ref cannot be built");
  }
  const editor = params.get("editor");
  if (editor === "") {
    throw new Error("the page address carries an empty &editor=; the page's editor cannot be named");
  }
  return {
    workspaceId,
    workspaceDir,
    composer: params.get("composer") === "1",
    logLevel: parseClientLogLevel(params.get("log_level")),
    logLevelUntil: params.get("log_level_until") ?? undefined,
    editor: editor ?? undefined,
  };
}

/** Whether a `location.search` string addresses the host page (`?host=1`). */
export function isHostAddress(search: string): boolean {
  return new URLSearchParams(search).get("host") === "1";
}

/** Whether a `location.search` string addresses the sidebar page (`?sidebar=1`). */
export function isSidebarAddress(search: string): boolean {
  return new URLSearchParams(search).get("sidebar") === "1";
}
