/**
 * A NAVIGATION TIMING ENTRY FOR JSDOM — an environment substitution, because
 * jsdom lacks the capability rather than because the app has a seam here.
 *
 * jsdom never navigates the way a browser does, so `performance` holds no
 * "navigation" entry, and `readBootTiming` (src/boot-timing.ts) rightly throws
 * on a page without one. Every boot of the app under jsdom would fail on it, so
 * the environment answers one navigation entry, all offsets zero. Resource
 * entries stay as jsdom has them.
 */

/** Installed once per environment; a second call is a no-op. */
let installed = false;

/** Make `performance.getEntriesByType("navigation")` answer one entry. Idempotent. */
export function installNavigationTiming(): void {
  if (installed) return;
  installed = true;
  const entry = {
    entryType: "navigation",
    name: "document",
    startTime: 0,
    duration: 0,
    fetchStart: 0,
    responseStart: 0,
    responseEnd: 0,
    domInteractive: 0,
    domContentLoadedEventEnd: 0,
    loadEventEnd: 0,
  };
  const real = performance.getEntriesByType.bind(performance);
  performance.getEntriesByType = (type: string): PerformanceEntry[] =>
    type === "navigation" ? [entry as unknown as PerformanceEntry] : real(type);
}
