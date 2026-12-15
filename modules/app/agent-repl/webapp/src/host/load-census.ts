/**
 * load-census — each of the webhost's documents' record of its own size and of
 * its own web content process's main-thread stalls.
 *
 * WHY IT EXISTS (2026-10-14). Every open workspace's page was then an iframe
 * of the host document, sharing one main thread, and nothing recorded what
 * that process carried or when its main thread stopped answering.
 *
 * EACH DOCUMENT IS ITS OWN PROCESS NOW (2026-12-14). Each workspace page is a
 * web view of its own and states its own size and stalls (page-census.ts,
 * stall-probe.ts); the host holds no page. What a webhost document (the chrome
 * host, the sidebar) states here is its own:
 *
 * - THE CENSUS: every CENSUS_EVERY_MS, the size of its own document
 *   (`webhost.census`).
 * - THE STALL PROBE (stall-probe.ts): each stall of its own process, with its
 *   size at that instant (`webhost.stall`). The daemon keeps a beat window per
 *   document (daemon/internal/stallbeat).
 *
 * Which pages Emacs's web views hold is no longer the host's to say: the
 * daemon counts the workspace page views whose page streams stand
 * (daemon/internal/pageheld).
 */
import { createLogger } from "../log.js";
import { pageSize, type PageSize } from "../page-size.js";
import { CENSUS_EVERY_MS } from "../page-census.js";
import { every, pageAfter, type After } from "../every.js";
import { workerHeartbeat, type Heartbeat } from "../stall-heartbeat.js";
import { installStallProbe } from "../stall-probe.js";

const log = createLogger("webapp.host.load-census");

export { CENSUS_EVERY_MS };

/** What a webhost document states of itself, as one record's context. */
export interface CensusSummary {
  readonly host: PageSize;
}

/** The census of the webhost document DOC. */
export function summarize(doc: Document): CensusSummary {
  return { host: pageSize(doc) };
}

/** What the census needs from its environment, injectable for tests. */
export interface LoadCensusEnv {
  readonly doc: Document;
  /** Monotonic milliseconds. */
  readonly now: () => number;
  readonly after: After;
  /** The beats of the clock the main thread cannot delay. */
  readonly heartbeat: Heartbeat;
}

/** The installed census; `stop` cancels both loops. */
export interface LoadCensus {
  stop(): void;
}

/** Install the census and the stall probe on the webhost document DOC. */
export function installLoadCensus(
  doc: Document,
  env: LoadCensusEnv = {
    doc,
    now: () => performance.now(),
    after: pageAfter,
    heartbeat: workerHeartbeat,
  },
): LoadCensus {
  const stopProbe = installStallProbe(env, (late) => {
    log.info("the web process's main thread was blocked {late}ms", {
      operation: "webhost.stall",
      context: { blocked_ms: late, ...summarize(env.doc) },
    }, { late });
  });
  const stopCensus = every(env.after, CENSUS_EVERY_MS, () => {
    const summary = summarize(env.doc);
    log.info("the webhost document holds {dom_nodes} elements", {
      operation: "webhost.census",
      context: { ...summary },
    }, { dom_nodes: summary.host.dom_nodes });
  });
  return {
    stop(): void {
      stopProbe();
      stopCensus();
    },
  };
}
