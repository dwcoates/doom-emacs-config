/**
 * READ AND FIT the page-retention program's footprint samples.
 *
 * WebRetention.swift writes one JSON line per round: how many pages the host
 * has loaded and unloaded so far, and `footprint -j`'s report of the host's
 * web content process after it. This reads each report's footprint by
 * category and fits a line to each category's bytes against the loads, so a
 * run states, per category, how many bytes each unloaded page left behind.
 *
 * A category's bytes are its dirty plus its swapped bytes: what the kernel
 * charges the process for it (phys_footprint), as footprint's own total does.
 * Reclaimable bytes are not counted, since WebKit returns them under pressure.
 */

/** One category's bytes in one sample. */
export interface CategoryBytes {
  dirty: number;
  swapped: number;
  reclaimable: number;
}

/** One footprint sample of one process. */
export interface FootprintSample {
  pid: number;
  footprint: number;
  categories: Record<string, CategoryBytes>;
}

/** One round of a run: the loads so far, and the sample after them. */
export interface RetentionRound {
  loads: number;
  sample: FootprintSample;
}

/** A category's fitted retention. */
export interface CategoryRetention {
  category: string;
  /** Bytes per load, the fitted line's slope. */
  bytesPerLoad: number;
  /** The category's charged bytes at the first and the last round. */
  first: number;
  last: number;
}

/** A field of OBJ that must be a number, or a loud error naming WHERE. */
function numberAt(obj: Record<string, unknown>, key: string, where: string): number {
  const value = obj[key];
  if (typeof value !== "number" || !Number.isFinite(value)) {
    throw new Error(`footprint: ${where} has no numeric "${key}" (got ${JSON.stringify(value)})`);
  }
  return value;
}

/** Whether VALUE is a plain JSON object. */
function isObject(value: unknown): value is Record<string, unknown> {
  return typeof value === "object" && value !== null && !Array.isArray(value);
}

/**
 * The sample of process PID in REPORT, `footprint -j`'s parsed output. Throws
 * when the report holds no such process or is not footprint's shape, so a
 * run never fits a line through a sample it misread.
 */
export function parseFootprint(report: unknown, pid: number): FootprintSample {
  if (!isObject(report) || !Array.isArray(report.processes)) {
    throw new Error("footprint: the report has no processes array");
  }
  if (report.unit !== "byte") {
    throw new Error(`footprint: the report's unit is ${JSON.stringify(report.unit)}, not "byte"`);
  }
  const processes: unknown[] = report.processes;
  const process = processes.find((p) => isObject(p) && p.pid === pid);
  if (!isObject(process)) throw new Error(`footprint: the report holds no process ${pid}`);
  if (!isObject(process.categories)) throw new Error(`footprint: process ${pid} has no categories`);
  const categories: Record<string, CategoryBytes> = {};
  for (const [name, raw] of Object.entries(process.categories)) {
    if (!isObject(raw)) throw new Error(`footprint: process ${pid}'s category "${name}" is not an object`);
    const where = `process ${pid}'s category "${name}"`;
    categories[name] = {
      dirty: numberAt(raw, "dirty", where),
      swapped: numberAt(raw, "swapped", where),
      reclaimable: numberAt(raw, "reclaimable", where),
    };
  }
  return { pid, footprint: numberAt(process, "footprint", `process ${pid}`), categories };
}

/** The bytes the kernel charges for C: its dirty and its swapped bytes. */
export function chargedBytes(c: CategoryBytes): number {
  return c.dirty + c.swapped;
}

/** The least-squares slope of YS against XS. Throws on fewer than two distinct x. */
export function slope(xs: readonly number[], ys: readonly number[]): number {
  if (xs.length !== ys.length) throw new Error(`retention: ${xs.length} x against ${ys.length} y`);
  const n = xs.length;
  const mx = xs.reduce((a, b) => a + b, 0) / n;
  const my = ys.reduce((a, b) => a + b, 0) / n;
  let sxy = 0;
  let sxx = 0;
  for (let i = 0; i < n; i++) {
    sxy += (xs[i] - mx) * (ys[i] - my);
    sxx += (xs[i] - mx) ** 2;
  }
  if (n < 2 || sxx === 0) throw new Error("retention: a slope needs rounds at two or more load counts");
  return sxy / sxx;
}

/** The pseudo-category the whole footprint is fitted under. */
export const TOTAL = "(footprint)";

/**
 * Each category's retention across ROUNDS, and the whole footprint's as
 * TOTAL, largest bytes per load first. A category a sample lacks counts as
 * zero bytes there (footprint omits a category the process holds none of).
 */
export function fitRetention(rounds: readonly RetentionRound[]): CategoryRetention[] {
  if (rounds.length === 0) throw new Error("retention: no rounds to fit");
  const loads = rounds.map((r) => r.loads);
  const names = new Set<string>();
  for (const r of rounds) for (const name of Object.keys(r.sample.categories)) names.add(name);
  const fit = (category: string, bytes: number[]): CategoryRetention => ({
    category,
    bytesPerLoad: slope(loads, bytes),
    first: bytes[0],
    last: bytes[bytes.length - 1],
  });
  const out = [fit(TOTAL, rounds.map((r) => r.sample.footprint))];
  for (const name of names) {
    out.push(
      fit(
        name,
        rounds.map((r) => {
          const c = r.sample.categories[name];
          return c === undefined ? 0 : chargedBytes(c);
        }),
      ),
    );
  }
  return out.sort((a, b) => b.bytesPerLoad - a.bytesPerLoad);
}

/** BYTES as MB to one decimal, signed. */
function mb(bytes: number): string {
  const v = bytes / (1 << 20);
  return `${v >= 0 ? "+" : ""}${v.toFixed(1)} MB`;
}

/** A fitted run as text: one line per category retaining at least FLOOR bytes per load. */
export function formatRetention(fits: readonly CategoryRetention[], floor = 64 * 1024): string {
  const lines = fits
    .filter((f) => f.category === TOTAL || Math.abs(f.bytesPerLoad) >= floor)
    .map((f) => `${f.category.padEnd(52)} ${(f.bytesPerLoad / 1024).toFixed(0).padStart(8)} KB/load  ${mb(f.last - f.first).padStart(10)} over the run`);
  return lines.join("\n");
}
