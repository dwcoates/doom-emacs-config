/**
 * stall-probe — how long this document's web content process's main thread
 * was blocked, each time it was blocked past what a user feels.
 *
 * EVERY WEB DOCUMENT RUNS ITS OWN (2026-12-14). Each workspace page is a web
 * view of its own, in a web content process of its own, as are the webhost's
 * two documents (the chrome host and the sidebar), so each document's stalls
 * are its own process's. The daemon reads each document's stalls against its
 * own beat (daemon/internal/stallbeat): a page's are `page.stall` records on
 * its workspace's log, a webhost document's `webhost.stall` records on the
 * central log (host/load-census.ts).
 *
 * THE PROBE IS A HEARTBEAT on a clock the main thread cannot delay (a
 * worker's, stall-heartbeat.ts) posting to the main thread every
 * STALL_PROBE_MS; a message delivered STALL_THRESHOLD_MS or more after it was
 * sent means the main thread was blocked that long. It is NOT a main-thread
 * timer: macOS throttles the timers of a covered (occluded, still "visible")
 * WebKit view to about 1s, which made a timer probe record a 750ms "stall"
 * every tick (2026-11-22), while message delivery is not throttled. A beat
 * across a time the document was hidden proves nothing, so it is never
 * reported.
 */
import type { Heartbeat } from "./stall-heartbeat.js";

/** How often the stall probe expects to fire. */
export const STALL_PROBE_MS = 250;
/** How late a probe must fire to be a stall: past every frame budget a user feels. */
export const STALL_THRESHOLD_MS = 100;

/** What the probe needs from its environment, injectable for tests. */
export interface StallProbeEnv {
  readonly doc: Document;
  /** Monotonic milliseconds. */
  readonly now: () => number;
  /** The beats of the clock the main thread cannot delay. */
  readonly heartbeat: Heartbeat;
}

/**
 * Probe ENV's document for stalls, telling ONSTALL each one's blocked
 * milliseconds; answers the stop.
 */
export function installStallProbe(env: StallProbeEnv, onStall: (blockedMs: number) => void): () => void {
  const { now } = env;
  // A HIDDEN STRETCH VOIDS THE PROBE that spans it: the timer was throttled,
  // not blocked.
  let hiddenSinceProbe = env.doc.visibilityState !== "visible";
  const onVisibility = (): void => {
    if (env.doc.visibilityState !== "visible") hiddenSinceProbe = true;
  };
  env.doc.addEventListener("visibilitychange", onVisibility);

  // A beat is the OLDEST of its block when it was sent after the previous
  // beat was delivered; beats queued behind the same block were sent before
  // that delivery and are not a second stall.
  let lastDeliveredAt = now();
  const stopProbe = env.heartbeat(STALL_PROBE_MS, (sentAt) => {
    const deliveredAt = now();
    const late = Math.round(deliveredAt - sentAt);
    const oldestOfBlock = sentAt >= lastDeliveredAt;
    lastDeliveredAt = deliveredAt;
    const voided = hiddenSinceProbe || env.doc.visibilityState !== "visible";
    hiddenSinceProbe = false;
    if (voided || !oldestOfBlock || late < STALL_THRESHOLD_MS) return;
    onStall(late);
  });
  return () => {
    stopProbe();
    env.doc.removeEventListener("visibilitychange", onVisibility);
  };
}
