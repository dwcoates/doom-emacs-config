/**
 * THE TEXT ZOOMS SHARE ONE IMPLEMENTATION: the feed's and the sidebar's zoom
 * land, glide and follow a pinch through text-scale.ts and pinch-zoom.ts, so
 * a pinch over either surface feels the same. A surface that hand-rolled its
 * own landing or its own gesture listening would pass its own tests while
 * drifting from the other's feel, so the call sites are scanned for the
 * shared shape.
 */
import { describe, expect, it } from "vitest";
import { codeUnder, srcDir as SRC } from "./files-under.js";

describe("the text zooms' call sites", () => {
  it.each(["feed/feed-text-scale.ts", "sidebar/sidebar-text-scale.ts"])("%s makes its zoom through createTextScale", (file) => {
    // Arrange
    const code = codeUnder(SRC).get(file);
    // Assert
    expect(code).toContain("createTextScale(");
  });

  it.each(["feed/pinch-zoom.ts", "sidebar/text-zoom.ts"])("%s catches its pinch through installPinchZoom", (file) => {
    // Arrange
    const code = codeUnder(SRC).get(file);
    // Assert
    expect(code).toContain("installPinchZoom(");
  });

  it("writes a text zoom's property onto the root by its name nowhere", () => {
    // Arrange / Act: text-scale.ts writes the surface's property it is handed,
    // so a write naming a zoom's property onto the page's root is a landing of
    // its own. (A measuring probe of its own may wear the property.)
    const writers = [...codeUnder(SRC)]
      .filter(([, code]) => /documentElement\.style\.setProperty\(\s*([A-Z_]*TEXT_SCALE_PROPERTY|"--(feed|sidebar)-text-scale")/.test(code))
      .map(([file]) => file);
    // Assert
    expect(writers).toEqual([]);
  });

  it("lands a surface's zoom in text-scale.ts, by the property its surface names", () => {
    // Arrange
    const code = codeUnder(SRC).get("text-scale.ts");
    // Assert
    expect(code).toMatch(/setProperty\(property, /);
  });

  it("listens for a pinch's gestures nowhere but pinch-zoom.ts", () => {
    // Arrange / Act
    const listeners = [...codeUnder(SRC)].filter(([, code]) => /addEventListener\("gesture(start|change|end)"/.test(code)).map(([file]) => file);
    // Assert
    expect(listeners).toEqual(["pinch-zoom.ts"]);
  });
});
