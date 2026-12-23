/**
 * THE ONE DISMISSAL (src/overlay/dismiss.ts): every overlay drawn over the
 * feed's box registers with its document's dismissal, and no module that
 * registers reads Enter or Escape itself, so the keys close every overlay the
 * same way and none can be missed.
 */
import { describe, expect, it } from "vitest";
import { codeUnder, srcDir } from "../files-under.js";

const sources = codeUnder(srcDir);

/** The modules whose code calls NAME. */
const calling = (name: string): string[] =>
  [...sources].filter(([, code]) => new RegExp(`\\b${name}\\(`).test(code)).map(([file]) => file);

describe("the one dismissal", () => {
  it("holds every overlay drawn over the feed's box: each module that follows the box registers", () => {
    // Arrange
    const followers = calling("followBox").filter((file) => file !== "overlay/follow-box.ts");
    // Act
    const unregistered = followers.filter((file) => !calling("overlayDismissal").includes(file));
    // Assert
    expect([followers.length > 0, unregistered]).toEqual([true, []]);
  });

  it("owns the dismiss keys: no module that registers an overlay reads Enter or Escape itself", () => {
    // Arrange
    const registering = [...sources].filter(([file, code]) => file !== "overlay/dismiss.ts" && /\.register\(/.test(code) && /\boverlayDismissal\(/.test(code));
    // Act
    const readingKeys = registering.filter(([, code]) => /["'`](Enter|Escape)["'`]/.test(code)).map(([file]) => file);
    // Assert
    expect([registering.length > 0, readingKeys]).toEqual([true, []]);
  });

  it("closes through closeWhileOpen: no registration hand-rolls the stood-then-close answer", () => {
    // Arrange
    const registering = [...sources].filter(([file, code]) => file !== "overlay/dismiss.ts" && /\.register\(/.test(code) && /\boverlayDismissal\(/.test(code));
    // Act
    const handRolled = registering
      .filter(([, code]) => /return false;\s*\n[^\n;]*;\s*\n\s*return true;/.test(code))
      .map(([file]) => file);
    // Assert
    expect([registering.filter(([, code]) => /\bcloseWhileOpen\(/.test(code)).length >= 5, handRolled]).toEqual([true, []]);
  });

  it("is held by every overlay over the feed the webapp draws", () => {
    // Arrange
    const expected = [
      "news-digest/news-digest.ts",
      "image-overlay/image-overlay.ts",
      "bubble/overlay.ts",
      "topbar/reveal.ts",
      "link-hover.ts",
      "tooltip.ts",
      "host/sidebar-popups.ts",
      "sidebar/transients.ts",
    ];
    // Act
    const registering = calling("overlayDismissal").filter((file) => /\.register\(/.test(sources.get(file) ?? ""));
    // Assert
    expect(expected.filter((file) => !registering.includes(file))).toEqual([]);
  });
});
