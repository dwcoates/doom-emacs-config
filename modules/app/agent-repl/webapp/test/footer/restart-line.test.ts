// @vitest-environment jsdom
/**
 * restart-line — the daemon restart in play, held for the footer and drawn as
 * its activity line until it is over.
 */
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { createTicker } from "../../src/clock.js";
import { createRestartStanding, drawRestartActivity, type RestartLine } from "../../src/footer/restart-line.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";

const NOW = 1_800_000_000_000;

beforeEach(() => {
  vi.useFakeTimers();
  vi.setSystemTime(NOW);
});
afterEach(() => {
  vi.useRealTimers();
});

/** A maintenance restart scheduled IN_MS from now. */
function scheduled(inMs = 252_000): RestartLine {
  return { arm: "restartScheduled", cause: "maintenance", words: "maintenance", atMs: NOW + inMs };
}

/** A rollout's restart in progress, the daemon expected back IN_MS from now. */
function restarting(inMs = 8000): RestartLine {
  return { arm: "restarting", cause: "selfMergeRollout", words: "rollout", atMs: NOW + inMs };
}

describe("createRestartStanding", () => {
  it("holds no restart until one is recorded", () => {
    expect(createRestartStanding().current()).toBeNull();
  });

  it("holds the restart last recorded", () => {
    // Arrange
    const standing = createRestartStanding();
    // Act
    standing.stand(scheduled());
    standing.stand(restarting());
    // Assert
    expect(standing.current()).toEqual(restarting());
  });

  it("holds none once the restart is over", () => {
    // Arrange
    const standing = createRestartStanding();
    standing.stand(scheduled());
    // Act
    standing.stand(null);
    // Assert
    expect(standing.current()).toBeNull();
  });

  it("tells its subscribers of each change", () => {
    // Arrange
    const standing = createRestartStanding();
    const seen: (string | undefined)[] = [];
    standing.subscribe(() => seen.push(standing.current()?.arm));
    // Act
    standing.stand(scheduled());
    standing.stand(null);
    // Assert
    expect(seen).toEqual(["restartScheduled", undefined]);
  });

  it("tells nobody that no restart stands when none did", () => {
    // Arrange
    const standing = createRestartStanding();
    let told = 0;
    standing.subscribe(() => (told += 1));
    // Act
    standing.stand(null);
    // Assert
    expect(told).toBe(0);
  });

  it("tells no subscriber that unsubscribed", () => {
    // Arrange
    const standing = createRestartStanding();
    let told = 0;
    standing.subscribe(() => (told += 1))();
    // Act
    standing.stand(scheduled());
    // Assert
    expect(told).toBe(0);
  });

  it("records the restart at info with its cause and instant", async () => {
    // Arrange
    const capture = captureLogRecords();
    // Act
    createRestartStanding().stand(scheduled());
    // Assert
    const record = await forwardedRecord(capture, "footer.restart-line");
    expect([record.level.case, record.context?.arm, record.context?.cause, record.context?.at_ms]).toEqual([
      "info",
      "restartScheduled",
      "maintenance",
      NOW + 252_000,
    ]);
  });

  it("records the line coming down at info", async () => {
    // Arrange
    const capture = captureLogRecords();
    const standing = createRestartStanding();
    standing.stand(restarting());
    // Act
    standing.stand(null);
    // Assert
    const record = await forwardedRecord(capture, "footer.restart-line.cleared");
    expect([record.level.case, record.context?.previous]).toEqual(["info", "restarting"]);
  });
});

describe("drawRestartActivity", () => {
  it.each([
    ["a scheduled restart counting down", scheduled(), "daemon restart scheduled · maintenance · in 4m 12s"],
    ["a scheduled restart past its instant", scheduled(-1000), "daemon restart scheduled · maintenance · any moment now"],
    ["a restart in progress counting down", restarting(), "daemon restarting · rollout · expected back in 8s"],
    ["a restart past its estimate", restarting(-1000), "daemon restarting · rollout · any moment now"],
  ])("draws %s", (_name, line, expected) => {
    expect(drawRestartActivity(line, createTicker(1000)).textContent).toBe(expected);
  });

  it("ticks its countdown on the shared clock", () => {
    // Arrange
    const cell = drawRestartActivity(scheduled(60_000), createTicker(1000));
    // Act
    vi.advanceTimersByTime(30_000);
    // Assert
    expect(cell.querySelector(".footer-restart-when")?.textContent).toBe("in 30s");
  });

  it("is an activity cell naming its kind and its cause's own arm", () => {
    // Arrange: an operator's note is the words, and the arm is still readable.
    const line: RestartLine = { ...scheduled(), cause: "operator", words: "back after lunch" };
    // Act
    const cell = drawRestartActivity(line, createTicker(1000));
    // Assert
    expect([
      cell.classList.contains("footer-activity"),
      cell.getAttribute("data-arm"),
      cell.getAttribute("data-restart-cause"),
    ]).toEqual([true, "restartScheduled", "operator"]);
  });
});
