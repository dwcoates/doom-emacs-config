// @vitest-environment jsdom
import { afterEach, describe, expect, it } from "vitest";
import {
  DOCKED_CARD_CLASS,
  DOCKED_ROW_CLASS,
  DOCK_WITHHELD_ATTRIBUTE,
  installGateDock,
  setGateDockAdmitted,
  setGateDockSlot,
  DOCK_FIT_ATTRIBUTE,
  DOCK_HEIGHT_PROPERTY,
  clearDockHeight,
  setDockHeight,
  type GateDock,
} from "../../src/feed/gate-dock.js";
import { bodiedFeed, gateRow, page, settle } from "./gate-dock-page.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";

let installed: GateDock | null = null;
afterEach(() => {
  installed?.dispose();
  installed = null;
});

describe("installGateDock on the feed's real shape", () => {
  it("hides only the gate's own row, never the body holding every row", async () => {
    // Arrange
    const { feed, dock } = page();
    const other = document.createElement("div");
    other.className = "feed-item";
    other.textContent = "the conversation";
    const { row } = gateRow("standing");
    const body = bodiedFeed(feed, other, row);
    installed = installGateDock(feed, dock);

    // Act
    await settle();

    // Assert
    expect([
      body.classList.contains(DOCKED_ROW_CLASS),
      other.classList.contains(DOCKED_ROW_CLASS),
      row.classList.contains(DOCKED_ROW_CLASS),
      dock.hidden,
    ]).toEqual([false, false, true, false]);
  });

  it("undocks when the gate's row leaves the body", async () => {
    // Arrange
    const { feed, dock } = page();
    const { row } = gateRow("standing");
    bodiedFeed(feed, row);
    installed = installGateDock(feed, dock);
    await settle();

    // Act
    row.remove();
    await settle();

    // Assert
    expect(dock.hidden).toBe(true);
  });
});

describe("installGateDock", () => {
  it("draws the dock below the footer, outside the main column, beside nothing", () => {
    // Arrange / Act
    const { dock, footer } = page();

    // Assert: a child of the page itself, after the main column, so it can
    // span the rail's column as well as the main one.
    expect([
      footer.compareDocumentPosition(dock) & Node.DOCUMENT_POSITION_FOLLOWING,
      dock.parentElement?.tagName ?? null,
      dock.previousElementSibling?.id ?? null,
    ]).toEqual([Node.DOCUMENT_POSITION_FOLLOWING, "BODY", "main-col"]);
  });

  it("moves a standing gate's card into the dock and shows it", async () => {
    // Arrange
    const { feed, dock } = page();
    installed = installGateDock(feed, dock);
    const { row, card } = gateRow("standing");

    // Act
    feed.append(row);
    await settle();

    // Assert
    expect([card.parentElement, dock.hidden, card.classList.contains(DOCKED_CARD_CLASS)]).toEqual([dock, false, true]);
  });

  it("draws no inline gate in the feed while docked", async () => {
    // Arrange
    const { feed, dock } = page();
    installed = installGateDock(feed, dock);
    const { row } = gateRow("standing");

    // Act
    feed.append(row);
    await settle();

    // Assert
    expect([feed.querySelector(".cold-gate"), row.classList.contains(DOCKED_ROW_CLASS)]).toEqual([null, true]);
  });

  it("docks a gate already standing when it installs", () => {
    // Arrange
    const { feed, dock } = page();
    const { row, card } = gateRow("standing");
    feed.append(row);

    // Act
    installed = installGateDock(feed, dock);

    // Assert
    expect(card.parentElement).toBe(dock);
  });

  it("undocks and hides the dock when the gate is answered (its row retired)", async () => {
    // Arrange
    const { feed, dock } = page();
    const { row } = gateRow("standing");
    feed.append(row);
    installed = installGateDock(feed, dock);

    // Act
    row.remove();
    await settle();

    // Assert
    expect([dock.hidden, dock.childElementCount]).toEqual([true, 0]);
  });

  it("returns a gate resolved in place to its row", async () => {
    // Arrange
    const { feed, dock } = page();
    const { row, card } = gateRow("standing");
    feed.append(row);
    installed = installGateDock(feed, dock);

    // Act
    card.setAttribute("data-state", "resolved");
    await settle();

    // Assert
    expect([card.parentElement, row.classList.contains(DOCKED_ROW_CLASS), dock.hidden]).toEqual([row, false, true]);
  });

  it("swaps in the card of a redrawn gate row", async () => {
    // Arrange
    const { feed, dock } = page();
    const first = gateRow("standing");
    feed.append(first.row);
    installed = installGateDock(feed, dock);
    const second = gateRow("standing");

    // Act
    first.row.replaceWith(second.row);
    await settle();

    // Assert
    expect([...dock.children]).toEqual([second.card]);
  });

  it("never docks a gate on a sub-feed", async () => {
    // Arrange
    const { feed, dock } = page();
    installed = installGateDock(feed, dock);
    const bubble = document.createElement("div");
    const sub = document.createElement("div");
    sub.setAttribute("data-feed", "sub");
    const { row, card } = gateRow("standing");
    sub.append(row);
    bubble.append(sub);

    // Act
    feed.append(bubble);
    await settle();

    // Assert
    expect([card.parentElement, dock.hidden]).toEqual([row, true]);
  });

  it("leaves a docked gate as it is when another row lands", async () => {
    // Arrange
    const { feed, dock } = page();
    const { row, card } = gateRow("standing");
    feed.append(row);
    installed = installGateDock(feed, dock);
    const other = document.createElement("div");

    // Act
    feed.append(other);
    await settle();

    // Assert
    expect([card.parentElement, other.classList.contains(DOCKED_ROW_CLASS)]).toEqual([dock, false]);
  });

});

describe("setDockHeight", () => {
  it.each([
    [59, "row"],
    [60, "tight"],
    [82, "tight"],
    [83, null],
  ])("fits a card %d pixels tall as %s", (pixels, fit) => {
    // Arrange
    const { dock } = page();

    // Act
    setDockHeight(dock, pixels);

    // Assert
    expect(dock.getAttribute(DOCK_FIT_ATTRIBUTE)).toBe(fit);
  });

  it("goes back to the plain layout once the composer grows", () => {
    // Arrange
    const { dock } = page();
    setDockHeight(dock, 47);

    // Act
    setDockHeight(dock, 107);

    // Assert
    expect(dock.hasAttribute(DOCK_FIT_ATTRIBUTE)).toBe(false);
  });

  it("is undone whole by clearDockHeight", () => {
    // Arrange
    const { dock } = page();
    setDockHeight(dock, 47);

    // Act
    clearDockHeight(dock);

    // Assert
    expect([dock.style.getPropertyValue(DOCK_HEIGHT_PROPERTY), dock.hasAttribute(DOCK_FIT_ATTRIBUTE)]).toEqual(["", false]);
  });
});

describe("setGateDockSlot", () => {
  it("gives the dock the height Emacs told", () => {
    // Arrange
    const { dock } = page();

    // Act
    setGateDockSlot(dock, 120);

    // Assert
    expect(dock.style.getPropertyValue(DOCK_HEIGHT_PROPERTY)).toBe("120px");
  });

  it("records the slot it took", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const { dock } = page();

    // Act
    setGateDockSlot(dock, 96);

    // Assert
    const record = await forwardedRecord(capture, "feed.gate-dock.slot");
    expect(record).toMatchObject({ level: { case: "info" }, context: { pixels: 96 } });
  });
});

describe("setGateDockAdmitted", () => {
  it.each([
    ["withholds the dock while Emacs's composer is on screen", [false], true],
    ["draws the dock again once the composer gave way", [false, true], false],
  ])("%s", (_name, told, withheld) => {
    // Arrange
    const { dock } = page();

    // Act
    for (const admitted of told) setGateDockAdmitted(dock, admitted);

    // Assert
    expect(dock.hasAttribute(DOCK_WITHHELD_ATTRIBUTE)).toBe(withheld);
  });

  it("records each change once", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const { dock } = page();

    // Act
    setGateDockAdmitted(dock, false);
    setGateDockAdmitted(dock, false);

    // Assert
    const record = await forwardedRecord(capture, "feed.gate-dock.admission");
    expect(record).toMatchObject({ level: { case: "info" }, context: { admitted: false } });
    expect(capture.sent.filter((r) => r.operation === "feed.gate-dock.admission").length).toBe(1);
  });
});
