/**
 * page-stall-probe — a workspace page's record of each stall of its own web
 * content process's main thread (`page.stall`), on its workspace's log.
 *
 * Each workspace page is a web view of its own, in a web content process of
 * its own (2026-12-14), so a page's stalls are its process's alone: the daemon
 * reads them against that page's own beat and names the page and its process's
 * footprint when they fall on WebKit's memory-pressure cycle
 * (daemon/internal/stallbeat). The probe is stall-probe.ts's.
 */
import { createLogger } from "./log.js";
import { pageSize } from "./page-size.js";
import { workerHeartbeat, type Heartbeat } from "./stall-heartbeat.js";
import { installStallProbe } from "./stall-probe.js";

const log = createLogger("webapp.page-stall-probe");

/** Probe the page DOC for stalls of its own process; answers the stop. */
export function installPageStallProbe(
  doc: Document,
  heartbeat: Heartbeat = workerHeartbeat,
  now: () => number = () => performance.now(),
): () => void {
  return installStallProbe({ doc, now, heartbeat }, (late) => {
    const { dom_nodes, feed_rows } = pageSize(doc);
    log.info("the page's web process's main thread was blocked {late}ms", {
      operation: "page.stall",
      context: { blocked_ms: late, dom_nodes, feed_rows },
    }, { late });
  });
}
