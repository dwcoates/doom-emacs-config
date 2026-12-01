// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { isStill } from "../../bubble/still.js";
import { create } from "@bufbuild/protobuf";
import {
  FeedUserPromptBodySchema,
  FeedUserPromptConfigurationNoticeSchema,
  FeedUserPromptDaemonSenderSchema,
  FeedUserPromptSchema,
} from "../../../../proto/gen/ts/frontend/v1/feed_pb";
import { MalformedView } from "../../../src/rpc/malformed.js";
import { CONFIGURATION_NOTICE_HOOK, drawFeedUserPrompt, userPromptLook } from "../../../src/feed/rows/user-prompt.js";
import { captureLogRecords, forwardedRecord } from "../../log-capture.js";
import { EXPANDED_CLASS, installClickExpand } from "../../../src/expand.js";
import { BUBBLE_SCROLL_CLASS } from "../../../src/feed/bubble-scroll.js";
import {
  BUBBLE_CAP_ATTRIBUTE,
  USER_PROMPT_CAP_LINES,
  BUBBLE_ROLE_ATTRIBUTE,
  BUBBLE_VARIANT_ATTRIBUTE,
} from "../../../src/bubble/draw.js";
import { BUBBLE_QUOTE_CLASS, QUOTE_MARKER_CLASS, QUOTE_PARTS_CLASS } from "../../../src/bubble/quote.js";
import { KNOWN_COMMAND_CLASS } from "../../../src/feed/rows/known-commands.js";
import { BUBBLE_COPY_CLASS, COPY_ROOM_CLASS } from "../../../src/bubble/copy-room.js";
import { boundCopyText } from "../../../src/copy-control.js";
import { SELECTED_ENTRY_CLASS } from "../../../src/feed/selected-entry.js";
import { cascadedValue, installStylesheet } from "../../stylesheet.js";
import { FITTING_TREE, WIDE_TREE, stagedCols, treeLineWidths, useTreeLayout } from "../../tree-layout.js";
import { servedProse } from "../../prose.js";

/** A prompt with the given blocks. */
function prompt(
  blocks: unknown[],
  author = "You",
  working = false,
  commands: string[] = [],
  awaitingUser = false,
) {
  return create(FeedUserPromptSchema, {
    author: { label: author },
    result: { case: "success", value: { body: { blocks: blocks as never } } },
    working,
    awaitingUser,
    commands: commands.map((name) => ({ name })),
  });
}

/** A prompt of one text block naming COMMANDS as known. */
function said(text: string, commands: string[]) {
  return prompt([{ block: { case: "text", value: { prose: servedProse(text) } } }], "You", false, commands);
}

describe("drawFeedUserPrompt: the known commands", () => {
  it("marks a slash word naming a command the row lists", () => {
    // Arrange / Act
    const el = drawFeedUserPrompt(said("/merge-queue own", ["merge-queue"]), "row-1");
    // Assert
    expect(el.querySelector(`.${KNOWN_COMMAND_CLASS}`)?.textContent).toBe("/merge-queue");
  });

  it("marks nothing when the row lists no command", () => {
    // Arrange / Act
    const el = drawFeedUserPrompt(said("/merge-queue own", []), "row-1");
    // Assert
    expect(el.querySelector(`.${KNOWN_COMMAND_CLASS}`)).toBeNull();
  });

  it("marks a command the row gains when it is redrawn in place", () => {
    // Arrange
    const before = drawFeedUserPrompt(said("/merge-queue own", []), "row-1");
    // Act
    const after = drawFeedUserPrompt(said("/merge-queue own", ["merge-queue"]), "row-1", before);
    // Assert
    expect(after.querySelector(`.${KNOWN_COMMAND_CLASS}`)?.textContent).toBe("/merge-queue");
  });

  it("records how many commands the row lists", async () => {
    // Arrange
    const capture = captureLogRecords();
    // Act
    drawFeedUserPrompt(said("/a /b", ["a", "b"]), "row-1");
    // Assert
    const record = await forwardedRecord(capture, "feed.draw-user-prompt");
    expect(record.context).toEqual(expect.objectContaining({ commands: 2 }));
  });

  it("colors a marked command with the known-command color", () => {
    // Arrange
    const restore = installStylesheet();
    const el = drawFeedUserPrompt(said("/merge-queue", ["merge-queue"]), "row-1");
    document.body.append(el);
    try {
      // Act
      const mark = el.querySelector(`.${KNOWN_COMMAND_CLASS}`) as Element;
      // Assert
      expect(cascadedValue(mark, "color")).toBe("var(--known-command)");
    } finally {
      el.remove();
      restore();
    }
  });
});

describe("drawFeedUserPrompt: the bubble", () => {
  it("wears the one bubble's classes and the prompt hook the feed finds it by", () => {
    const el = drawFeedUserPrompt(prompt([{ block: { case: "text", value: { prose: servedProse("hi") } } }]), "row-1");
    expect(el.className).toBe("bubble md user");
  });

  it.each([
    ["working", true, false],
    ["working and awaiting the user", true, true],
    ["at rest", false, false],
  ] as const)("draws a %s prompt with no wave marker and no inline animation", (_label, working, awaitingUser) => {
    // Arrange / Act
    const el = drawFeedUserPrompt(prompt([], "You", working, [], awaitingUser), "row-1");

    // Assert
    expect(isStill(el)).toBe(true);
  });

  it("draws no author label, however the daemon resolved it", () => {
    const el = drawFeedUserPrompt(prompt([], "Explore"), "row-1");
    expect(el.querySelector(".prompt-author")).toBeNull();
  });

  it("puts the blocks in the capped body, which the stylesheet already caps", () => {
    const el = drawFeedUserPrompt(prompt([{ block: { case: "text", value: { prose: servedProse("hi") } } }]), "row-1");
    expect(el.querySelector(".bubble-body")).not.toBeNull();
  });
});

describe("drawFeedUserPrompt: a Configuration Monitor notice", () => {
  /** A prompt the daemon sent, marked as a configuration notice or not. */
  function notice(marked: boolean) {
    const msg = prompt([{ block: { case: "text", value: { prose: servedProse("hi") } } }]);
    msg.daemonSender = create(FeedUserPromptDaemonSenderSchema, { subsystem: "Configuration Monitor" });
    if (marked) msg.configurationNotice = create(FeedUserPromptConfigurationNoticeSchema, {});
    return msg;
  }

  it.each([
    ["a marked notice wears the configuration notice hook", true, "bubble md user configuration-notice"],
    ["an unmarked daemon notice does not", false, "bubble md user"],
  ] as const)("%s", (_label, marked, want) => {
    // Act
    const el = drawFeedUserPrompt(notice(marked), "row-1");

    // Assert
    expect(el.className).toBe(want);
  });

  it("draws a marked notice's border in the error red", () => {
    // Arrange: the test DOM cannot expand a var() inside the border-color
    // shorthand into its longhands, so the stylesheet's own rule is read.
    const restore = installStylesheet();
    try {
      // Act
      const rules = [...document.styleSheets].flatMap((sheet) => [...sheet.cssRules]);
      const rule = rules.find(
        (r): r is CSSStyleRule => r instanceof CSSStyleRule && r.selectorText === `.bubble.${CONFIGURATION_NOTICE_HOOK}`,
      );
      // Assert
      expect(rule?.cssText).toContain("var(--err)");
    } finally {
      restore();
    }
  });

  it("drops the hook when a redraw in place loses the mark", () => {
    // Arrange
    const el = drawFeedUserPrompt(notice(true), "row-1");

    // Act
    const redrawn = drawFeedUserPrompt(notice(false), "row-1", el);

    // Assert
    expect(redrawn.classList.contains(CONFIGURATION_NOTICE_HOOK)).toBe(false);
  });
});

describe("drawFeedUserPrompt: the body", () => {
  it("draws every block, in the composed order", () => {
    const el = drawFeedUserPrompt(prompt([
        { block: { case: "text", value: { prose: servedProse("one") } } },
        { block: { case: "image", value: { src: "/s.png", alt: "shot" } } },
      ]), "row-1");
    expect(el.querySelectorAll(".bubble-body > *")).toHaveLength(2);
  });

  it("draws an empty body for a prompt with no blocks", () => {
    expect(drawFeedUserPrompt(prompt([]), "row-1").querySelector(".bubble-body")?.children).toHaveLength(0);
  });
});

describe("drawFeedUserPrompt: refusals", () => {
  it("refuses a prompt with no author, rather than drawing an unattributed one", () => {
    const msg = create(FeedUserPromptSchema, {
      result: { case: "success", value: { body: { blocks: [] } } },
    });
    expect(() => drawFeedUserPrompt(msg, "row-1")).toThrow(MalformedView);
  });

  it("refuses an unset result, one arm being one arm and not none", () => {
    const msg = create(FeedUserPromptSchema, { author: { label: "You" } });
    expect(() => drawFeedUserPrompt(msg, "row-1")).toThrow(MalformedView);
  });

  it("refuses a success with no body", () => {
    const msg = create(FeedUserPromptSchema, {
      author: { label: "You" },
      result: { case: "success", value: {} },
    });
    expect(() => drawFeedUserPrompt(msg, "row-1")).toThrow(MalformedView);
  });
});

describe("drawFeedUserPrompt: an arm this build has no case for", () => {
  it("refuses a result arm a NEWER daemon set, quoting the arm it could not draw", () => {
    // Arrange: one arm today, so a second one can only come from a newer schema.
    const msg = create(FeedUserPromptSchema, { author: { label: "You" } });
    (msg as unknown as { result: unknown }).result = { case: "redacted", value: {} };

    // Act
    let thrown: unknown;
    try {
      drawFeedUserPrompt(msg, "row-1");
    } catch (err) {
      thrown = err;
    }

    // Assert
    expect(thrown).toBeInstanceOf(MalformedView);
    expect((thrown as MalformedView).path).toBe("FeedUserPrompt.result");
    expect((thrown as MalformedView).detail).toBe(
      "arm 'redacted' is not one this build can draw",
    );
  });
});

describe("drawFeedUserPrompt: the record of the row", () => {
  it("records the drawn row at info, a row being drawn exactly once", async () => {
    // ARRANGE
    const capture = captureLogRecords();
    // ACT
    drawFeedUserPrompt(prompt([{ block: { case: "text", value: { prose: servedProse("hi") } } }]), "row-1");
    // ASSERT
    const record = await forwardedRecord(capture, "feed.draw-user-prompt");
    expect(record.level.case).toBe("info");
  });
});

describe("drawFeedUserPrompt: its spec", () => {
  it("is a prompt-role bubble", () => {
    const el = drawFeedUserPrompt(prompt([]), "row-1");
    expect(el.getAttribute(BUBBLE_ROLE_ATTRIBUTE)).toBe("prompt");
  });

  it("is the user variant", () => {
    const el = drawFeedUserPrompt(prompt([]), "row-1");
    expect(el.getAttribute(BUBBLE_VARIANT_ATTRIBUTE)).toBe("user");
  });

  it("folds at the user prompt cap, which has no line limit", () => {
    const el = drawFeedUserPrompt(prompt([]), "row-1");
    expect(el.getAttribute(BUBBLE_CAP_ATTRIBUTE)).toBe(String(USER_PROMPT_CAP_LINES));
  });

  it("stays expandable on a click, unlike a response (which is never abbreviated)", () => {
    // Arrange
    const host = document.createElement("div");
    document.body.append(host);
    const uninstall = installClickExpand(host, () => "");
    const el = drawFeedUserPrompt(prompt([{ block: { case: "text", value: { prose: servedProse("go") } } }]), "row-1");
    host.append(el);
    const box = el.querySelector<HTMLElement>(`:scope > .${BUBBLE_SCROLL_CLASS}`);
    // Act
    box?.click();
    // Assert
    expect(box?.classList.contains(EXPANDED_CLASS)).toBe(true);
    uninstall();
    host.remove();
  });
});

describe("drawFeedUserPrompt: the whole prompt, folded or open", () => {
  /** A prompt of forty lines, mounted with the real stylesheet; CHECK reads its scroll box. */
  function withTallPrompt(check: (box: HTMLElement) => void): void {
    const restore = installStylesheet();
    const text = Array.from({ length: 40 }, (_, i) => `line ${i}`).join("\n\n");
    const el = drawFeedUserPrompt(prompt([{ block: { case: "text", value: { prose: servedProse(text) } } }]), "row-1");
    document.body.append(el);
    try {
      check(el.querySelector<HTMLElement>(`:scope > .${BUBBLE_SCROLL_CLASS}`) as HTMLElement);
    } finally {
      el.remove();
      restore();
    }
  }

  it("puts no height cap on the folded bubble", () => {
    // Arrange / Act / Assert
    withTallPrompt((box) => expect(cascadedValue(box, "max-height")).toBe("none"));
  });

  it("puts no height cap on the open bubble, so opening it never shrinks it", () => {
    // Arrange / Act / Assert
    withTallPrompt((box) => {
      box.classList.add(EXPANDED_CLASS);
      expect(cascadedValue(box, "max-height")).toBe("none");
    });
  });
});

describe("drawFeedUserPrompt: a tree the person typed", () => {
  const staged = useTreeLayout();

  /** A prompt of one text block holding TEXT, attached under its own column. */
  function mounted(text: string): HTMLElement {
    const el = drawFeedUserPrompt(prompt([{ block: { case: "text", value: { prose: servedProse(text) } } }]), "row-1");
    const column = document.createElement("div");
    column.append(el);
    document.body.append(column);
    return el;
  }

  it("wraps at the prompt bubble's own cap", () => {
    // Arrange / Act
    const el = mounted(WIDE_TREE);
    // Assert — more lines than branches, none wider than the cap's budget.
    const widths = treeLineWidths(el);
    expect(widths.length).toBeGreaterThan(3);
    expect(Math.max(...widths)).toBeLessThanOrEqual(stagedCols(staged.layout));
  });

  it("never wraps below its max width", () => {
    // Arrange / Act
    const el = mounted(FITTING_TREE);
    // Assert — one line per branch.
    expect(treeLineWidths(el)).toHaveLength(3);
  });
});

describe("drawFeedUserPrompt: a re-push", () => {
  it("updates the previous draw in place, keeping its scroll box", () => {
    // Arrange
    const first = drawFeedUserPrompt(prompt([{ block: { case: "text", value: { prose: servedProse("hi") } } }]), "row-1");
    const box = first.querySelector(".bubble-scroll");
    // Act
    const again = drawFeedUserPrompt(prompt([{ block: { case: "text", value: { prose: servedProse("hi") } } }]), "row-1", first);
    // Assert
    expect([again, again.querySelector(".bubble-scroll")]).toEqual([first, box]);
  });
});

describe("drawFeedUserPrompt: a reply's quote", () => {
  /** A reply: the quote block, then the person's words. */
  const reply = () =>
    prompt([
      { block: { case: "quote", value: { heading: "⟢ Replying", quoted: "Paris.", closing: "⟢ My message" } } },
      { block: { case: "text", value: { prose: servedProse("and its population?") } } },
    ]);

  it("draws the quote in the body, ahead of the words", () => {
    // Act
    const el = drawFeedUserPrompt(reply(), "row-1");
    // Assert
    const body = el.querySelector(".bubble-body");
    expect([...(body?.children ?? [])].map((child) => child.classList.contains(QUOTE_PARTS_CLASS))).toEqual([true, false]);
  });

  /** The display of every expand-only part of EL's quote, its heading, and its words. */
  const displays = (el: HTMLElement) => ({
    parts: [...el.querySelectorAll(`.${BUBBLE_QUOTE_CLASS}`)].map((part) => cascadedValue(part, "display") === "none"),
    heading: cascadedValue(el.querySelector(`.${QUOTE_MARKER_CLASS}`) as Element, "display") === "none",
    words: cascadedValue(el.querySelector(".prompt-block-text") as Element, "display") === "none",
  });

  it("hides the quote but its heading while the bubble is collapsed, leaving the words", () => {
    // Arrange
    const restore = installStylesheet();
    const el = drawFeedUserPrompt(reply(), "row-1");
    document.body.append(el);
    try {
      // Act
      const shown = displays(el);
      // Assert
      expect(shown).toEqual({ parts: [true, true, true], heading: false, words: false });
    } finally {
      el.remove();
      restore();
    }
  });

  it("shows the whole quote once the bubble is expanded", () => {
    // Arrange
    const restore = installStylesheet();
    const el = drawFeedUserPrompt(reply(), "row-1");
    document.body.append(el);
    try {
      // Act
      el.querySelector(`.${BUBBLE_SCROLL_CLASS}`)?.classList.add(EXPANDED_CLASS);
      // Assert
      expect(displays(el)).toEqual({ parts: [false, false, false], heading: false, words: false });
    } finally {
      el.remove();
      restore();
    }
  });

  it("fills the quoted response's code block with the response bubble's grey", () => {
    // Arrange
    const restore = installStylesheet();
    const el = drawFeedUserPrompt(reply(), "row-1");
    document.body.append(el);
    try {
      // Act
      const parts = el.querySelector(`.${QUOTE_PARTS_CLASS}`) as Element;
      // Assert
      expect([cascadedValue(parts, "--code-bg"), parts.querySelector("pre.md-code") !== null]).toEqual([
        "var(--assistant)",
        true,
      ]);
    } finally {
      el.remove();
      restore();
    }
  });

  it("leaves the person's own code blocks on the one code wash", () => {
    // Arrange
    const restore = installStylesheet();
    const el = drawFeedUserPrompt(reply(), "row-1");
    document.body.append(el);
    try {
      // Act
      const words = el.querySelector(".prompt-block-text") as Element;
      // Assert
      expect(cascadedValue(words, "--code-bg").replace(/\s+/g, "")).toBe("color-mix(insrgb,var(--fg)4%,transparent)");
    } finally {
      el.remove();
      restore();
    }
  });
});

describe("drawFeedUserPrompt: the copy control", () => {
  /** The prompt bubble drawn from BLOCKS, and its copy control. */
  function copyControlOf(blocks: unknown[]): { el: HTMLElement; control: HTMLElement } {
    const el = drawFeedUserPrompt(prompt(blocks), "row-1");
    const control = el.querySelector<HTMLElement>(`.${BUBBLE_COPY_CLASS}`);
    if (control === null) throw new Error("the prompt drew no copy control");
    return { el, control };
  }

  it("floats in the scroll box ahead of the body, as the bubble's corner", () => {
    // Act
    const { control } = copyControlOf([{ block: { case: "text", value: { prose: servedProse("hi") } } }]);
    // Assert
    expect([control.parentElement?.classList.contains("bubble-box"), control.nextElementSibling?.className]).toEqual([
      true,
      "bubble-body",
    ]);
  });

  it("opens the prompt's first line of text with its room", () => {
    // Act
    const { el } = copyControlOf([{ block: { case: "text", value: { prose: servedProse("hi\n\nlater") } } }]);
    document.body.append(el);
    // Assert
    const ghosts = [...el.querySelectorAll(`.${COPY_ROOM_CLASS}`)];
    el.remove();
    expect(ghosts.map((g) => [g.parentElement?.tagName, g.parentElement?.textContent])).toEqual([["P", "hi"]]);
  });

  it("opens a reply's quote heading with its room, the quote being the first line", () => {
    // Act
    const { el } = copyControlOf([
      { block: { case: "quote", value: { heading: "⟢ Replying", quoted: "Paris.", closing: "⟢ My message" } } },
      { block: { case: "text", value: { prose: servedProse("and Rome?") } } },
    ]);
    // Assert
    const ghosts = [...el.querySelectorAll(`.${COPY_ROOM_CLASS}`)];
    expect(ghosts.map((g) => g.parentElement?.textContent)).toEqual(["⟢ Replying:"]);
  });

  it("copies the whole prompt, quote and words", () => {
    // Act
    const { control } = copyControlOf([
      { block: { case: "quote", value: { heading: "⟢ Replying", quoted: "Paris.", closing: "⟢ My message" } } },
      { block: { case: "text", value: { prose: servedProse("and *Rome*?") } } },
    ]);
    // Assert
    expect(boundCopyText(control).text).toBe("⟢ Replying:\n\nParis.\n\n⟢ My message:\n\nand *Rome*?");
  });

  it("copies what the latest push says, after a redraw in place", () => {
    // Arrange
    const first = drawFeedUserPrompt(prompt([{ block: { case: "text", value: { prose: servedProse("old") } } }]), "row-1");
    // Act
    const el = drawFeedUserPrompt(prompt([{ block: { case: "text", value: { prose: servedProse("new") } } }]), "row-1", first);
    // Assert
    const controls = el.querySelectorAll(`.${BUBBLE_COPY_CLASS}`);
    expect([controls.length, boundCopyText(controls[0]).text]).toEqual([1, "new"]);
  });

  it("adds no text to the bubble", () => {
    // Act
    const { el, control } = copyControlOf([{ block: { case: "text", value: { prose: servedProse("just this") } } }]);
    const withControl = el.textContent;
    // Assert
    control.remove();
    expect(el.textContent).toBe(withControl);
  });

  it.each([
    ["folded and not selected", false, false],
    ["folded and selected", false, true],
    ["opened and not selected", true, false],
    ["opened and selected", true, true],
  ])("is shown while the bubble is %s", (_name, expanded, selected) => {
    // Arrange
    const restore = installStylesheet();
    const { el, control } = copyControlOf([{ block: { case: "text", value: { prose: servedProse("hi") } } }]);
    el.classList.toggle(SELECTED_ENTRY_CLASS, selected);
    el.querySelector(`.${BUBBLE_SCROLL_CLASS}`)?.classList.toggle(EXPANDED_CLASS, expanded);
    document.body.append(el);
    try {
      // Act / Assert
      expect(cascadedValue(control, "display")).toBe("inline-flex");
    } finally {
      el.remove();
      restore();
    }
  });
});

describe("userPromptLook: the one source of the user prompt's look", () => {
  const body = create(FeedUserPromptBodySchema, {
    blocks: [{ block: { case: "text", value: { prose: servedProse("fix **the** test") } } }],
  });

  it("puts the copy control in the corner, copying the person's markdown", () => {
    // Arrange / Act
    const look = userPromptLook(body, "Body");
    // Assert
    expect(look.corner.map((el) => [el.classList.contains(BUBBLE_COPY_CLASS), boundCopyText(el).text])).toEqual([
      [true, "fix **the** test"],
    ]);
  });

  it("draws one content node per block", () => {
    // Arrange / Act / Assert
    expect(userPromptLook(body, "Body").content).toHaveLength(1);
  });

  it("folds with no line cap", () => {
    // Arrange / Act / Assert
    expect(userPromptLook(body, "Body").capLines).toBe(USER_PROMPT_CAP_LINES);
  });
});

describe("drawFeedUserPrompt: a prompt the daemon sent", () => {
  const textBlock = [{ block: { case: "text", value: { prose: servedProse("a notice") } } }];

  function daemonPrompt(subsystem?: string) {
    const msg = prompt(textBlock, "Merge");
    if (subsystem !== undefined) msg.daemonSender = { $typeName: "frontend.v1.FeedUserPromptDaemonSender", subsystem };
    return msg;
  }

  it("heads the bubble with a left arrow then Zettel and the subsystem's name", () => {
    // Act
    const el = drawFeedUserPrompt(daemonPrompt("Deployment Monitor"), "row-1");
    // Assert
    const header = el.querySelector(".prompt-address");
    expect([header?.firstElementChild?.getAttribute("data-direction"), header?.textContent]).toEqual([
      "in",
      "Zettel Deployment Monitor",
    ]);
  });

  it("draws the subsystem's name as plain text, never a workspace mention", () => {
    // Act
    const el = drawFeedUserPrompt(daemonPrompt("Merge Queue Monitor"), "row-1");
    // Assert
    expect(el.querySelector(".prompt-address .peer-name")?.classList.contains("workspace-mention")).toBe(false);
  });

  it("folds a daemon-sent prompt at two lines ended in an ellipsis", () => {
    // Act
    const el = drawFeedUserPrompt(daemonPrompt("Merge Queue Monitor"), "row-1");
    // Assert
    expect([el.getAttribute("data-cap-lines"), el.getAttribute("data-more")]).toEqual(["2", "ellipsis"]);
  });

  it("leaves a person's prompt unbounded", () => {
    // Act
    const el = drawFeedUserPrompt(daemonPrompt(), "row-1");
    // Assert
    expect([el.getAttribute("data-cap-lines"), el.getAttribute("data-more")]).toEqual(["unbounded", "fade"]);
  });

  it("draws no header for a prompt a person said", () => {
    // Act
    const el = drawFeedUserPrompt(daemonPrompt(), "row-1");
    // Assert
    expect(el.querySelector(".prompt-address")).toBeNull();
  });
});

describe("drawFeedUserPrompt: the question control", () => {
  it("carries the control for its row in the corner beside the copy control", () => {
    // Act
    const el = drawFeedUserPrompt(prompt([{ block: { case: "text", value: { prose: servedProse("hi") } } }]), "row-7");
    // Assert
    expect(el.querySelector(".question-control.bubble-question")?.getAttribute("data-asks-about")).toBe("row-7");
  });
});
