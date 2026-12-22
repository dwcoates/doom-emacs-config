// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it } from "vitest";
import {
  boxedOverlay,
  closeWhileOpen,
  dismissKeyCause,
  overlayDismissal,
  type Overlay,
} from "../../src/overlay/dismiss.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";

/** An overlay boxed by a fresh element, open while `open` says so, recording each close's cause. */
function fakeOverlay(name: string, open = true): { overlay: Overlay; box: HTMLElement; causes: string[]; state: { open: boolean } } {
  const box = document.createElement("div");
  document.body.append(box);
  const causes: string[] = [];
  const state = { open };
  const overlay = boxedOverlay(name, box, (cause) => {
    if (!state.open) return false;
    state.open = false;
    causes.push(cause);
    return true;
  });
  return { overlay, box, causes, state };
}

/** Press KEY on TARGET, bubbling to the document; answers the event. */
function press(target: EventTarget, key: string, init: KeyboardEventInit = {}): KeyboardEvent {
  const event = new KeyboardEvent("keydown", { key, bubbles: true, cancelable: true, ...init });
  target.dispatchEvent(event);
  return event;
}

let stops: Array<() => void>;
beforeEach(() => {
  document.body.replaceChildren();
  stops = [];
});
afterEach(() => {
  for (const stop of stops) stop();
});

/** Register OVERLAY with the document's dismissal for this test alone. */
function held(overlay: Overlay): void {
  stops.push(overlayDismissal(document).register(overlay));
}

describe("overlayDismissal: the keys", () => {
  it.each(["Enter", "Escape"])("closes every standing overlay on %s", (key) => {
    // Arrange
    const a = fakeOverlay("a");
    const b = fakeOverlay("b");
    held(a.overlay);
    held(b.overlay);
    // Act
    press(document.body, key);
    // Assert
    expect([a.causes, b.causes]).toEqual([[dismissKeyCause(key)], [dismissKeyCause(key)]]);
  });

  it("ignores a key that dismisses nothing", () => {
    // Arrange
    const a = fakeOverlay("a");
    held(a.overlay);
    // Act
    press(document.body, "a");
    // Assert
    expect(a.state.open).toBe(true);
  });

  it.each([["altKey"], ["ctrlKey"], ["metaKey"], ["shiftKey"]])("ignores Enter held with %s", (modifier) => {
    // Arrange
    const a = fakeOverlay("a");
    held(a.overlay);
    // Act
    press(document.body, "Enter", { [modifier]: true });
    // Assert
    expect(a.state.open).toBe(true);
  });

  it("ignores Enter that ends an input method's composition", () => {
    // Arrange
    const a = fakeOverlay("a");
    held(a.overlay);
    // Act
    press(document.body, "Enter", { isComposing: true });
    // Assert
    expect(a.state.open).toBe(true);
  });

  it("consumes a key that closed an overlay", () => {
    // Arrange
    held(fakeOverlay("a").overlay);
    // Act
    const event = press(document.body, "Enter");
    // Assert
    expect(event.defaultPrevented).toBe(true);
  });

  it("leaves a key that closed nothing to the page", () => {
    // Arrange
    held(fakeOverlay("a", false).overlay);
    // Act
    const event = press(document.body, "Enter");
    // Assert
    expect(event.defaultPrevented).toBe(false);
  });

  it("closes the overlays on Enter in a text field outside them, leaving the key to the field", () => {
    // Arrange
    const a = fakeOverlay("a");
    held(a.overlay);
    const field = document.createElement("input");
    document.body.append(field);
    // Act
    const event = press(field, "Enter");
    // Assert
    expect([a.state.open, event.defaultPrevented]).toEqual([false, false]);
  });

  it("leaves a key typed into an overlay's own text field to the field", () => {
    // Arrange
    const a = fakeOverlay("a");
    const b = fakeOverlay("b");
    held(a.overlay);
    held(b.overlay);
    const field = document.createElement("input");
    a.box.append(field);
    const told: string[] = [];
    stops.push(overlayDismissal(document).onDismissKey((cause) => told.push(cause)));
    // Act
    press(field, "Enter");
    // Assert
    expect([a.state.open, b.state.open, told]).toEqual([true, true, []]);
  });

  it("closes an overlay on Enter pressed on a control inside it", () => {
    // Arrange
    const a = fakeOverlay("a");
    held(a.overlay);
    const control = document.createElement("span");
    a.box.append(control);
    // Act
    press(control, "Enter");
    // Assert
    expect(a.state.open).toBe(false);
  });

  it("tells every subscriber the key's cause, whether or not anything closed", () => {
    // Arrange
    const told: string[] = [];
    stops.push(overlayDismissal(document).onDismissKey((cause) => told.push(cause)));
    // Act
    press(document.body, "Enter");
    press(document.body, "Escape");
    // Assert
    expect(told).toEqual([dismissKeyCause("Enter"), dismissKeyCause("Escape")]);
  });

  it("tells a stopped subscriber nothing", () => {
    // Arrange
    const told: string[] = [];
    const stop = overlayDismissal(document).onDismissKey((cause) => told.push(cause));
    stop();
    // Act
    press(document.body, "Enter");
    // Assert
    expect(told).toEqual([]);
  });

  it("records what a key closed at info", async () => {
    // Arrange
    const capture = captureLogRecords();
    held(fakeOverlay("news-digest").overlay);
    held(fakeOverlay("image-overlay").overlay);
    // Act
    press(document.body, "Enter");
    // Assert
    const record = await forwardedRecord(capture, "overlay.dismiss");
    expect([record.level.case, record.context?.closed]).toEqual(["info", "news-digest,image-overlay"]);
  });
});

describe("overlayDismissal: dismiss", () => {
  it("answers the names of the overlays that stood, in the order they registered", () => {
    // Arrange
    held(fakeOverlay("a").overlay);
    held(fakeOverlay("b", false).overlay);
    held(fakeOverlay("c").overlay);
    // Act
    const closed = overlayDismissal(document).dismiss("RET in Emacs");
    // Assert
    expect(closed).toEqual(["a", "c"]);
  });

  it("tells no subscriber, so a relayed dismissal never echoes back", () => {
    // Arrange
    const told: string[] = [];
    stops.push(overlayDismissal(document).onDismissKey((cause) => told.push(cause)));
    held(fakeOverlay("a").overlay);
    // Act
    overlayDismissal(document).dismiss("RET in Emacs");
    // Assert
    expect(told).toEqual([]);
  });

  it("passes its cause to each overlay", () => {
    // Arrange
    const a = fakeOverlay("a");
    held(a.overlay);
    // Act
    overlayDismissal(document).dismiss("RET in Emacs");
    // Assert
    expect(a.causes).toEqual(["RET in Emacs"]);
  });

  it("closes nothing an unregistered overlay holds", () => {
    // Arrange
    const a = fakeOverlay("a");
    overlayDismissal(document).register(a.overlay)();
    // Act
    const closed = overlayDismissal(document).dismiss("RET in Emacs");
    // Assert
    expect([closed, a.state.open]).toEqual([[], true]);
  });
});

describe("overlayDismissal: one per document", () => {
  it("answers the same dismissal for the same document", () => {
    expect(overlayDismissal(document)).toBe(overlayDismissal(document));
  });

  it("answers another dismissal for another document", () => {
    const other = document.implementation.createHTMLDocument("other");
    expect(overlayDismissal(other)).not.toBe(overlayDismissal(document));
  });

  it("lists the overlays it holds", () => {
    // Arrange
    held(fakeOverlay("a").overlay);
    held(fakeOverlay("b").overlay);
    // Act + Assert
    expect(overlayDismissal(document).registered()).toEqual(["a", "b"]);
  });
});

describe("boxedOverlay", () => {
  it("holds what its box contains", () => {
    const { overlay, box } = fakeOverlay("a");
    const inside = document.createElement("span");
    box.append(inside);
    expect([overlay.holds(inside), overlay.holds(document.body)]).toEqual([true, false]);
  });
});

describe("closeWhileOpen", () => {
  it("closes a standing overlay with the cause, answering that it stood", () => {
    // Arrange
    const causes: string[] = [];
    const close = closeWhileOpen(() => true, (cause) => causes.push(cause));
    // Act
    const stood = close("RET in Emacs");
    // Assert
    expect([stood, causes]).toEqual([true, ["RET in Emacs"]]);
  });

  it("closes nothing while the overlay does not stand, answering so", () => {
    // Arrange
    const causes: string[] = [];
    const close = closeWhileOpen(() => false, (cause) => causes.push(cause));
    // Act
    const stood = close("RET in Emacs");
    // Assert
    expect([stood, causes]).toEqual([false, []]);
  });
});
