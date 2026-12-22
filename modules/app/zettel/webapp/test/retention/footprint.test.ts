import { describe, expect, it } from "vitest";
import {
  chargedBytes,
  fitRetention,
  formatRetention,
  parseFootprint,
  slope,
  TOTAL,
  type FootprintSample,
  type RetentionRound,
} from "./footprint";

const MB = 1 << 20;

/** A `footprint -j` report holding PROCESSES. */
function report(processes: unknown[], unit = "byte"): unknown {
  return { unit, "bytes per unit": 1, processes };
}

/** A footprint process entry with CATEGORIES. */
function processEntry(pid: number, footprint: number, categories: Record<string, unknown>): unknown {
  return { name: "com.apple.WebKit.WebContent", pid, footprint, categories };
}

const bytes = (dirty: number, swapped = 0, reclaimable = 0) => ({ dirty, swapped, clean: 0, reclaimable, wired: 0, regions: 1 });

/** A sample of FOOTPRINT whose categories are CATEGORIES, each all dirty. */
function sample(footprint: number, categories: Record<string, number>): FootprintSample {
  return {
    pid: 7,
    footprint,
    categories: Object.fromEntries(Object.entries(categories).map(([k, v]) => [k, { dirty: v, swapped: 0, reclaimable: 0 }])),
  };
}

describe("parseFootprint", () => {
  it("reads the named process's footprint and each category's bytes", () => {
    // Arrange
    const raw = report([
      processEntry(3, 1, {}),
      processEntry(7, 300 * MB, { "WebKit malloc": bytes(200 * MB, 40 * MB, 100 * MB) }),
    ]);
    // Act
    const parsed = parseFootprint(raw, 7);
    // Assert
    expect(parsed).toEqual({
      pid: 7,
      footprint: 300 * MB,
      categories: { "WebKit malloc": { dirty: 200 * MB, swapped: 40 * MB, reclaimable: 100 * MB } },
    });
  });

  it.each([
    ["a report with no processes", { unit: "byte" }, /no processes array/],
    ["a report in pages", report([processEntry(7, 1, {})], "page"), /unit is "page"/],
    ["a report without the process", report([processEntry(3, 1, {})]), /no process 7/],
    ["a process with no categories", report([{ pid: 7, footprint: 1 }]), /process 7 has no categories/],
    ["a category that is not an object", report([processEntry(7, 1, { x: 5 })]), /category "x" is not an object/],
    ["a category missing its swapped bytes", report([processEntry(7, 1, { x: { dirty: 1, reclaimable: 0 } })]), /no numeric "swapped"/],
    ["a process with no footprint", report([{ pid: 7, categories: {} }]), /process 7 has no numeric "footprint"/],
  ])("refuses %s", (_name, raw, message) => {
    // Act / Assert
    expect(() => parseFootprint(raw, 7)).toThrow(message);
  });
});

describe("chargedBytes", () => {
  it("counts the dirty and the swapped bytes but not the reclaimable", () => {
    // Act / Assert
    expect(chargedBytes({ dirty: 5, swapped: 3, reclaimable: 100 })).toBe(8);
  });
});

describe("slope", () => {
  it("fits the least-squares line's slope", () => {
    // Act / Assert
    expect(slope([1, 2, 3, 4], [10, 12, 14, 16])).toBe(2);
  });

  it("answers zero for a flat series", () => {
    // Act / Assert
    expect(slope([1, 2, 3], [5, 5, 5])).toBe(0);
  });

  it("refuses a single load count", () => {
    // Act / Assert
    expect(() => slope([4, 4], [1, 2])).toThrow(/two or more load counts/);
  });

  it("refuses series of different lengths", () => {
    // Act / Assert
    expect(() => slope([1, 2], [1])).toThrow(/2 x against 1 y/);
  });
});

describe("fitRetention", () => {
  it("fits the whole footprint and each category, largest per load first", () => {
    // Arrange
    const rounds: RetentionRound[] = [
      { loads: 10, sample: sample(100, { malloc: 50, graphics: 30 }) },
      { loads: 20, sample: sample(300, { malloc: 60, graphics: 230 }) },
    ];
    // Act
    const fits = fitRetention(rounds);
    // Assert
    expect(fits).toEqual([
      { category: TOTAL, bytesPerLoad: 20, first: 100, last: 300 },
      { category: "graphics", bytesPerLoad: 20, first: 30, last: 230 },
      { category: "malloc", bytesPerLoad: 1, first: 50, last: 60 },
    ]);
  });

  it("counts a category a sample omits as zero bytes there", () => {
    // Arrange
    const rounds: RetentionRound[] = [
      { loads: 1, sample: sample(10, {}) },
      { loads: 2, sample: sample(10, { canvas: 8 }) },
    ];
    // Act
    const canvas = fitRetention(rounds).find((f) => f.category === "canvas");
    // Assert
    expect(canvas).toEqual({ category: "canvas", bytesPerLoad: 8, first: 0, last: 8 });
  });

  it("refuses an empty run", () => {
    // Act / Assert
    expect(() => fitRetention([])).toThrow(/no rounds/);
  });
});

describe("formatRetention", () => {
  it("prints the total and every category at or over the floor, leaving the rest out", () => {
    // Arrange
    const fits = [
      { category: TOTAL, bytesPerLoad: 0, first: 0, last: 0 },
      { category: "graphics", bytesPerLoad: 2048 * 1024, first: 0, last: 20 * MB },
      { category: "tiny", bytesPerLoad: 1024, first: 0, last: 0 },
    ];
    // Act
    const lines = formatRetention(fits).split("\n");
    // Assert
    expect(lines).toHaveLength(2);
    expect(lines[0]).toMatch(/^\(footprint\)\s+0 KB\/load\s+\+0\.0 MB over the run$/);
    expect(lines[1]).toMatch(/^graphics\s+2048 KB\/load\s+\+20\.0 MB over the run$/);
  });
});
