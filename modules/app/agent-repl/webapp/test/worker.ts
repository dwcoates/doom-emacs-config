/**
 * A `Worker` FOR JSDOM — an environment substitution, because jsdom lacks the
 * capability rather than because the app has a seam here.
 *
 * jsdom runs no workers and has no `URL.createObjectURL`, and every page's
 * stall probe takes its heartbeat from an inline worker
 * (`src/stall-heartbeat.ts`), so a boot under jsdom would throw on the missing
 * global. The substitute never beats: a page that never stalls records
 * nothing, which is what an idle jsdom page does. The heartbeat's own suite
 * (`test/stall-heartbeat.test.ts`) stubs a worker it can drive.
 */

/** Installed once per environment; a second call is a no-op. */
let installed = false;

/** Install the stub as `globalThis.Worker`, with the blob URLs it is built from. Idempotent. */
export function installWorker(): void {
  if (installed) return;
  installed = true;
  class StubWorker {
    onmessage: ((event: MessageEvent<number>) => void) | null = null;
    postMessage(): void {}
    terminate(): void {}
  }
  (globalThis as { Worker?: unknown }).Worker = StubWorker;
  URL.createObjectURL = () => "blob:stub-worker";
  URL.revokeObjectURL = () => undefined;
}
