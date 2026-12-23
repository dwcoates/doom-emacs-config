// @vitest-environment jsdom
/**
 * activity-cell — the strip's one activity cell, and the replacement every
 * line standing in for the daemon's goes through.
 */
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { createTicker } from "../../src/clock.js";
import { footerCountdownSpan } from "../../src/footer/activity.js";
import { ACTIVITY_CELL_CLASS, activityCell, lineCell, replaceActivityCell } from "../../src/footer/activity-cell.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";

/** A strip holding the given cells' classes, in order. */
function stripOf(...classes: string[]): HTMLElement {
  const strip = document.createElement("div");
  for (const className of classes) {
    const cell = document.createElement("div");
    cell.className = className;
    strip.append(cell);
  }
  return strip;
}

/** A cell standing in for the activity, marked so a test can find it. */
function standIn(): HTMLElement {
  const cell = activityCell();
  cell.setAttribute("data-arm", "stand-in");
  return cell;
}

describe("activityCell", () => {
  it("is an elastic cell wearing the activity class", () => {
    // Act
    const cell = activityCell();
    // Assert
    expect(cell.className).toBe(`pfooter-cell pfooter-grow ${ACTIVITY_CELL_CLASS}`);
  });

  it("is empty", () => {
    // Act / Assert
    expect(activityCell().childNodes.length).toBe(0);
  });
});

describe("lineCell", () => {
  const NOW = 1_800_000_000_000;
  beforeEach(() => {
    vi.useFakeTimers();
    vi.setSystemTime(NOW);
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  /** A line reading TEXT. */
  function lineOf(text: string): HTMLElement {
    const line = document.createElement("span");
    line.textContent = text;
    return line;
  }

  it("names the kind of line on the cell", () => {
    const cell = lineCell({ arm: "cause", line: lineOf("x"), age: null }, createTicker(1000));
    expect(cell.getAttribute("data-arm")).toBe("cause");
  });

  it("titles the cell with the line alone, never its age", () => {
    const cell = lineCell({ arm: "cause", line: lineOf("the line"), age: lineOf(" · 2m ago") }, createTicker(1000));
    expect([cell.title, cell.textContent]).toEqual(["the line", "the line · 2m ago"]);
  });

  it("keeps the title on a countdown in the line", () => {
    // Arrange
    const ticker = createTicker(1000);
    const line = footerCountdownSpan(ticker, undefined, "in ", NOW + 5000);
    const cell = lineCell({ arm: "x", line, age: null }, ticker);
    // Act
    vi.advanceTimersByTime(1000);
    // Assert
    expect(cell.title).toBe("in 4s");
  });
});

describe("replaceActivityCell", () => {
  it("puts the cell in the strip's activity cell's place", () => {
    // Arrange
    const strip = stripOf("footer-status", ACTIVITY_CELL_CLASS, "footer-clock");
    // Act
    replaceActivityCell(strip, standIn());
    // Assert
    expect([...strip.children].map((c) => c.getAttribute("data-arm") ?? c.className)).toEqual([
      "footer-status",
      "stand-in",
      "footer-clock",
    ]);
  });

  it.each([
    ["no activity cell", stripOf("footer-status")],
    ["two activity cells", stripOf(ACTIVITY_CELL_CLASS, ACTIVITY_CELL_CLASS)],
  ])("refuses a strip with %s", (_name, strip) => {
    // Act / Assert
    expect(() => replaceActivityCell(strip, standIn())).toThrow(/activity cells, not one/);
  });

  it("records the refusal at error, with the kind of line and the count", async () => {
    // Arrange
    const capture = captureLogRecords();
    // Act
    expect(() => replaceActivityCell(stripOf("footer-status"), standIn())).toThrow();
    // Assert
    const record = await forwardedRecord(capture, "footer.activity-cell.not-one");
    expect([record.level.case, record.context?.cells, record.context?.arm]).toEqual(["error", 0, "stand-in"]);
  });

  it("leaves the strip as it was when it refuses", () => {
    // Arrange
    const strip = stripOf("footer-status");
    const before = strip.innerHTML;
    // Act
    expect(() => replaceActivityCell(strip, standIn())).toThrow();
    // Assert
    expect(strip.innerHTML).toBe(before);
  });
});
