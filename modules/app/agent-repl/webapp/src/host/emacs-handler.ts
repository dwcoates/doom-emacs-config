/**
 * emacs-handler — THE ONE TEST OF WHETHER CODE RUNS IN AN EMACS WEB VIEW.
 * A leaf of its own, so presence.ts can read it without importing the
 * protocol, whose focus-left import reaches presence.ts back.
 */

/** The script message handler Emacs registers on every web view (zettel-emacs). */
export interface EmacsMessageHandler {
  postMessage(body: string): void;
}

declare global {
  interface Window {
    webkit?: { messageHandlers?: { agentRepl?: EmacsMessageHandler } };
  }
}

/**
 * The handler WIN posts to Emacs on, or undefined when WIN is in no Emacs web
 * view (a browser tab, a suite): the one test of whether a page runs in Emacs.
 */
export function emacsMessageHandler(win: Window): EmacsMessageHandler | undefined {
  return win.webkit?.messageHandlers?.agentRepl;
}
