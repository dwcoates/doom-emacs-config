/**
 * THE CALL SITES SHARE ONE COALESCER: a module that hand-rolls its own
 * "scheduled" flag around a frame would pass its own tests while drifting
 * from `oncePerFrame` (src/frame.ts), so its call sites are scanned for it.
 */
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, expect, it } from "vitest";
import { webappRoot } from "./files-under.js";

describe("oncePerFrame's call sites", () => {
  it.each(["src/feed/feed-text-scale.ts", "src/bubble/body.ts", "src/sidebar/sidebar.ts"])(
    "%s coalesces its frames through oncePerFrame",
    (path) => {
      // Arrange
      const source = readFileSync(join(webappRoot, path), "utf8");
      // Act
      const shared = /oncePerFrame\(/.test(source);
      const handRolled = /let (scheduled|framed) = false/.test(source);
      // Assert
      expect([shared, handRolled]).toEqual([true, false]);
    },
  );
});
