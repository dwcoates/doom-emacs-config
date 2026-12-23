// The page's sidebar offset, which Emacs tells. See src/host/sidebar-offset.ts.
import { describe, expect, it } from "vitest";

import { createSidebarOffset } from "../../src/host/sidebar-offset.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";

describe("createSidebarOffset", () => {
  it("is zero until Emacs tells one", () => {
    expect(createSidebarOffset().pixels()).toBe(0);
  });

  it("answers the offset Emacs last told", () => {
    // Arrange
    const offset = createSidebarOffset();

    // Act
    offset.set(18);

    // Assert
    expect(offset.pixels()).toBe(18);
  });

  it("tells a listener each offset that changes", () => {
    // Arrange
    const offset = createSidebarOffset();
    const told: number[] = [];
    offset.onChange((pixels) => told.push(pixels));

    // Act
    offset.set(18);
    offset.set(18);
    offset.set(-4);

    // Assert
    expect(told).toEqual([18, -4]);
  });

  it("records an offset that changes at debug", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const offset = createSidebarOffset();

    // Act
    offset.set(18);

    // Assert
    const record = await forwardedRecord(capture, "page.sidebar-offset");
    expect(record).toMatchObject({ level: { case: "debug" }, context: { pixels: 18 } });
  });
});
