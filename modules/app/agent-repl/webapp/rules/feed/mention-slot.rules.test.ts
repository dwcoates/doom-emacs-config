/**
 * THE ONLY WAY A KIND DRAWS A MENTION SCOPE AS A MARKDOWN SLOT is
 * `mentionSlot` (src/feed/workspace-mentions.ts), so every such slot links its
 * mentions and measures its tree's pieces linked: a slot built by hand that
 * skipped the piece mark would fit its tree's lines to the unlinked widths.
 */
import { join } from "node:path";
import { describe, expect, it } from "vitest";
import { codeUnder, webappRoot } from "../files-under.js";

const sources = codeUnder(join(webappRoot, "src"));

describe("mentionSlot", () => {
  it("is the only source outside the bubble body that measures a slot's pieces marked", () => {
    // ARRANGE
    const allowed = new Set(["bubble/body.ts", "feed/workspace-mentions.ts"]);
    // ACT
    const handRolled = [...sources].filter(([path, code]) => !allowed.has(path) && code.includes("measureSlotPiecesMarked(")).map(([path]) => path);
    // ASSERT
    expect(handRolled).toEqual([]);
  });

  it("is the only source that builds a markdown slot as a mention scope", () => {
    // ACT
    const handRolled = [...sources]
      .filter(([path, code]) => path !== "feed/workspace-mentions.ts" && code.includes("markdownSlot(") && code.includes("MENTION_TEXT_CLASS"))
      .map(([path]) => path);
    // ASSERT
    expect(handRolled).toEqual([]);
  });
});
