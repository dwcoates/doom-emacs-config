// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { createTicker } from "../../src/clock.js";
import {
  EDITOR_NOTICE_ARM,
  EDITOR_NOTICE_WINDOW_MS,
  createEditorNotices,
  drawEditorNoticeActivity,
  liveEditorNotice,
} from "../../src/footer/editor-notice.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";

const AT = 1_700_000_000_000;

describe("the notice's window", () => {
  it("is five seconds", () => {
    expect(EDITOR_NOTICE_WINDOW_MS).toBe(5_000);
  });
});

describe("createEditorNotices", () => {
  it("holds no notice until the editor raises one", () => {
    // Arrange / Act
    const notices = createEditorNotices();

    // Assert
    expect(notices.current()).toBeNull();
  });

  it("holds the newest notice raised", () => {
    // Arrange
    const notices = createEditorNotices();

    // Act
    notices.raise("send: no daemon connection", AT);
    notices.raise("send refused: merging", AT + 1);

    // Assert
    expect(notices.current()).toEqual({ text: "send refused: merging", atMs: AT + 1 });
  });

  it("tells every subscriber of each notice", () => {
    // Arrange
    const notices = createEditorNotices();
    let told = 0;
    notices.subscribe(() => (told += 1));

    // Act
    notices.raise("send: no daemon connection", AT);

    // Assert
    expect(told).toBe(1);
  });

  it("records each notice at info with its words and its end", async () => {
    // Arrange
    const capture = captureLogRecords();

    // Act
    createEditorNotices().raise("send refused: merging", AT);

    // Assert
    const record = await forwardedRecord(capture, "footer.editor-notice");
    expect([record.level.case, record.context?.text, record.context?.expires_at_ms]).toEqual([
      "info",
      "send refused: merging",
      AT + EDITOR_NOTICE_WINDOW_MS,
    ]);
  });
});

describe("liveEditorNotice", () => {
  it("answers a notice still inside its window", () => {
    // Arrange
    const notice = { text: "n", atMs: AT };

    // Act / Assert
    expect(liveEditorNotice(notice, AT + EDITOR_NOTICE_WINDOW_MS - 1)).toBe(notice);
  });

  it("answers null once the window has passed", () => {
    // Arrange / Act / Assert
    expect(liveEditorNotice({ text: "n", atMs: AT }, AT + EDITOR_NOTICE_WINDOW_MS)).toBeNull();
  });

  it("answers null with no notice", () => {
    // Arrange / Act / Assert
    expect(liveEditorNotice(null, AT)).toBeNull();
  });
});

describe("drawEditorNoticeActivity", () => {
  it("draws the notice verbatim in an activity cell of its own kind", () => {
    // Arrange / Act
    const cell = drawEditorNoticeActivity({ text: "send: no daemon connection", atMs: AT }, createTicker(1000));

    // Assert
    expect([cell.classList.contains("footer-activity"), cell.getAttribute("data-arm"), cell.textContent]).toEqual([
      true,
      EDITOR_NOTICE_ARM,
      "send: no daemon connection",
    ]);
  });
});
