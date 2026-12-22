/**
 * popup-transport — stand-ins for the relay the sidebar's popups travel on
 * (src/host/sidebar-popups.ts, src/host/sidebar-popup-relay.ts), for every
 * suite that starts a document holding one: a fake that records and delivers,
 * and a quiet one that carries nothing; and a stand-in for the mirror the
 * rail hands its popups to.
 */
import type { PopupMirror, PopupTransport } from "../../src/host/sidebar-popups.js";

/** A transport that records what is posted and delivers what the test sends it. */
export function fakePopupTransport<Out, In>() {
  const posted: Out[] = [];
  const listeners = new Set<(message: In) => void>();
  let closed = false;
  const transport: PopupTransport<Out, In> = {
    post: (message) => void posted.push(message),
    onMessage: (listener) => {
      listeners.add(listener);
      return () => void listeners.delete(listener);
    },
    close: () => {
      closed = true;
      listeners.clear();
    },
  };
  const deliver = (message: In): void => {
    for (const listener of [...listeners]) listener(message);
  };
  return { transport, posted, deliver, listeners, closed: () => closed };
}

/** A transport that carries nothing, for a suite not about the popups. */
export function quietPopupTransport<Out, In>(): PopupTransport<Out, In> {
  return fakePopupTransport<Out, In>().transport;
}

/**
 * A mirror that records what the rail tells it into TOLD, as "show:KEY",
 * "place:KEY", "hide:KEY", and each shown panel and its line into SHOWN.
 */
export function recordingPopupMirror(told: string[], shown: HTMLElement[] = []): PopupMirror {
  return {
    show: (key, detail, line) => {
      told.push(`show:${key}`);
      shown.push(detail, line);
    },
    place: (key) => void told.push(`place:${key}`),
    hide: (key) => void told.push(`hide:${key}`),
    onDismissed: () => () => undefined,
    pointerOnCopy: () => false,
    dismissKey: () => undefined,
    dispose: () => undefined,
  };
}
