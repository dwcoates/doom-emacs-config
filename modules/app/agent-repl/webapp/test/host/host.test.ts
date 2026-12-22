// @vitest-environment jsdom
// The webhost's chrome view: the shown workspace, its held-back page and its
// gate slot, as Emacs tells them, and its own presses told back to Emacs.
// See src/host/host.ts.
import { FOCUS_LEFT_COMPOSER, FOCUS_LEFT_EMACS, createFocusLeft, type FocusLeftSource } from "../../src/focus-left.js";
import { createDaemonOrigin, type DaemonOrigin } from "../../src/rpc/daemon-origin.js";
import { createQuiet, type QuietSource } from "../../src/quiet.js";
import { createPresence } from "../../src/presence.js";
import { LevelWindow } from "../../../agent-shim/logging/ts/level-window.js";
import { afterEach, beforeEach, describe, expect, it } from "vitest";

import { createHost, type HeldBackPage, type Host } from "../../src/host/host.js";
import { HOST_CHANNEL } from "../../src/host/protocol.js";

let host: Host;
let daemon: DaemonOrigin;
let quiet: QuietSource;
let focusLeft: FocusLeftSource;
let leftFor: string[];
let clock: number;
let level: LevelWindow;
let posted: string[];

/** The chrome view's window, carrying the message handler Emacs registers on every web view. */
function chromeWindow(): Window {
  return Object.assign(Object.create(window) as Window, {
    webkit: { messageHandlers: { agentRepl: { postMessage: (body: string) => posted.push(body) } } },
  });
}

function parsed(answer: string): Record<string, unknown> {
  return JSON.parse(answer) as Record<string, unknown>;
}

beforeEach(() => {
  posted = [];
  daemon = createDaemonOrigin("http://host.localhost:1");
  quiet = createQuiet();
  focusLeft = createFocusLeft(window, createPresence(document, false));
  leftFor = [];
  focusLeft.onLeft((why) => leftFor.push(why));
  clock = 1_000_000;
  level = new LevelWindow({ level: "info", untilMs: null }, () => clock);
  host = createHost({ daemon, doc: document, win: chromeWindow(), level, quiet, focusLeft });
});

afterEach(() => {
  host.dispose();
  focusLeft.dispose();
  document.body.replaceChildren();
});

describe("show", () => {
  it("answers shown, naming the workspace shown before", () => {
    // Arrange
    host.show("a");

    // Act
    const answer = parsed(host.show("b"));

    // Assert
    expect(answer).toMatchObject({ op: "show", id: "b", outcome: "shown", previous: "a" });
  });

  it("answers unchanged for the workspace already shown", () => {
    // Arrange
    host.show("a");

    // Act / Assert
    expect(parsed(host.show("a")).outcome).toBe("unchanged");
  });

  it("tells a listener every workspace shown", () => {
    // Arrange
    const shown: string[] = [];
    host.onShown((id) => shown.push(id));

    // Act
    host.show("a");
    host.show("a");
    host.show("b");

    // Assert
    expect(shown).toEqual(["a", "b"]);
  });
});

describe("held-back pages", () => {
  /** Every held-back page told to a listener, the first at once. */
  function heldBackTold(): Array<HeldBackPage | null> {
    const told: Array<HeldBackPage | null> = [];
    host.onHeldBackShown((shown) => told.push(shown));
    return told;
  }

  it("tells a listener none at once while nothing is held back", () => {
    expect(heldBackTold()).toEqual([null]);
  });

  it("tells a listener the held-back page when its workspace is shown", () => {
    // Arrange
    const told = heldBackTold();
    host.holdBack("a", "/ws/a");

    // Act
    host.show("a");

    // Assert
    expect(told).toEqual([null, { id: "a", dir: "/ws/a" }]);
  });

  it("tells a listener the held-back page shown when its hold begins", () => {
    // Arrange
    host.show("a");
    const told = heldBackTold();

    // Act
    host.holdBack("a", "/ws/a");

    // Assert
    expect(told).toEqual([null, { id: "a", dir: "/ws/a" }]);
  });

  it("tells a listener none once the shown page's hold is released", () => {
    // Arrange
    host.holdBack("a", "/ws/a");
    host.show("a");
    const told = heldBackTold();

    // Act
    const answer = parsed(host.endHoldBack("a"));

    // Assert
    expect([answer.outcome, told]).toEqual(["released", [{ id: "a", dir: "/ws/a" }, null]]);
  });

  it("answers absent for a release of a page never held back", () => {
    expect(parsed(host.endHoldBack("a")).outcome).toBe("absent");
  });

  it("tells a listener none when another workspace is shown", () => {
    // Arrange
    host.holdBack("a", "/ws/a");
    host.show("a");
    const told = heldBackTold();

    // Act
    host.show("b");

    // Assert
    expect(told).toEqual([{ id: "a", dir: "/ws/a" }, null]);
  });
});

describe("the gates' height", () => {
  it("is kept, for no one workspace", () => {
    expect(parsed(host.setGateHeight(120))).toMatchObject({ op: "setGateHeight", id: null, outcome: "kept" });
  });

  it("is handed to a new listener when kept, then at every change", () => {
    // Arrange
    host.setGateHeight(120);
    const heights: number[] = [];

    // Act
    host.onGateHeight((pixels) => heights.push(pixels));
    host.setGateHeight(96);

    // Assert
    expect(heights).toEqual([120, 96]);
  });

  it("hands a new listener nothing before Emacs told one", () => {
    // Arrange
    const heights: number[] = [];

    // Act
    host.onGateHeight((pixels) => heights.push(pixels));

    // Assert
    expect(heights).toEqual([]);
  });
});

describe("gate admissions", () => {
  it.each([
    [true, "admitted"],
    [false, "withdrawn"],
    ["yes", "refused"],
  ])("answers %s with %s", (admitted, outcome) => {
    expect(parsed(host.setGateAdmitted("a", admitted))).toMatchObject({ op: "setGateAdmitted", id: "a", outcome });
  });

  it("hands a new listener no workspace whose gate was withdrawn", () => {
    // Arrange
    host.setGateAdmitted("a", true);
    host.setGateAdmitted("a", false);
    const told: Array<[string, boolean]> = [];

    // Act
    host.onGateAdmission((id, admitted) => told.push([id, admitted]));

    // Assert
    expect(told).toEqual([]);
  });

  it("tells a listener a withdrawal", () => {
    // Arrange
    const told: Array<[string, boolean]> = [];
    host.onGateAdmission((id, admitted) => told.push([id, admitted]));

    // Act
    host.setGateAdmitted("a", false);

    // Assert
    expect(told).toEqual([["a", false]]);
  });

  it("hands a new listener every workspace admitted, then each as it is", () => {
    // Arrange
    host.setGateAdmitted("a", true);
    const admitted: string[] = [];

    // Act
    host.onGateAdmission((id) => admitted.push(id));
    host.setGateAdmitted("b", true);

    // Assert
    expect(admitted).toEqual(["a", "b"]);
  });
});

describe("setDaemon", () => {
  it("moves the chrome view's calls to a daemon origin", () => {
    // Act
    const answer = parsed(host.setDaemon("http://host.localhost:2"));

    // Assert
    expect([answer.outcome, daemon.current()]).toEqual(["retargeted", "http://host.localhost:2"]);
  });

  it("answers unchanged for the daemon it already calls", () => {
    expect(parsed(host.setDaemon("http://host.localhost:1")).outcome).toBe("unchanged");
  });

  it("refuses what is no daemon origin, with a warn note, keeping its daemon", () => {
    // Act
    const answer = parsed(host.setDaemon("file:///etc"));

    // Assert
    expect([answer.outcome, (answer.notes as Array<{ level: string }>)[0]?.level, daemon.current()]).toEqual([
      "refused",
      "warn",
      "http://host.localhost:1",
    ]);
  });
});

describe("focusMoved", () => {
  it.each([
    ["window", FOCUS_LEFT_EMACS],
    ["composer", FOCUS_LEFT_COMPOSER],
  ])("lets the chrome view's own layers go for the cause %s", (cause, reason) => {
    // Act
    const answer = parsed(host.focusMoved(cause));

    // Assert
    expect([answer.outcome, leftFor]).toEqual(["sent", [reason]]);
  });

  it("refuses a cause that names none, with a warn note", () => {
    // Act
    const answer = parsed(host.focusMoved("keyboard"));

    // Assert
    expect([answer.outcome, leftFor]).toEqual(["refused", []]);
  });
});

describe("setQuiet", () => {
  it("sets the chrome view's quiet state", () => {
    // Act
    const outcomes = [parsed(host.setQuiet(true)).outcome, quiet.quiet(), parsed(host.setQuiet(false)).outcome];

    // Assert
    expect(outcomes).toEqual(["quiet", true, "unquiet"]);
  });

  it("refuses what is no boolean", () => {
    expect(parsed(host.setQuiet("yes")).outcome).toBe("refused");
  });
});

describe("its selection", () => {
  it("tells Emacs the text selected in it as the selection changes", () => {
    // Arrange
    const text = document.createElement("p");
    text.textContent = "compact";
    document.body.append(text);
    const range = document.createRange();
    range.selectNodeContents(text);

    // Act
    window.getSelection()?.removeAllRanges();
    window.getSelection()?.addRange(range);
    document.dispatchEvent(new Event("selectionchange"));

    // Assert
    expect(JSON.parse(posted[posted.length - 1] ?? "null")).toMatchObject({
      channel: HOST_CHANNEL,
      kind: "selection",
      text: "compact",
    });
    window.getSelection()?.removeAllRanges();
  });

  it("tells Emacs its selection when it loses the focus", () => {
    // Act
    window.dispatchEvent(new Event("blur"));

    // Assert
    expect(posted.map((body) => (JSON.parse(body) as { kind: string }).kind)).toEqual(["selection"]);
  });

  it("tells Emacs nothing about its selection once disposed", () => {
    // Arrange
    host.dispose();

    // Act
    document.dispatchEvent(new Event("selectionchange"));

    // Assert
    expect(posted).toEqual([]);
  });
});

describe("setLogLevel", () => {
  it("opens the chrome view's own window until the end Emacs names", () => {
    // Act
    const answer = parsed(host.setLogLevel("debug", 1_060_000));

    // Assert
    expect([answer.outcome, level.level()]).toEqual(["opened", "debug"]);
  });

  it("closes it on info", () => {
    // Arrange
    host.setLogLevel("debug", 1_060_000);

    // Act
    const answer = parsed(host.setLogLevel("info", null));

    // Assert
    expect([answer.outcome, level.level()]).toEqual(["closed", "info"]);
  });

  it("refuses a level that names none", () => {
    expect(parsed(host.setLogLevel("trace", 1_060_000)).outcome).toBe("refused");
  });

  it("refuses a window that already ended", () => {
    expect(parsed(host.setLogLevel("debug", 1)).outcome).toBe("refused");
  });
});

describe("a press on the chrome view", () => {
  it("tells Emacs the reader pressed it", () => {
    // Act
    document.body.dispatchEvent(new MouseEvent("pointerdown", { bubbles: true }));

    // Assert
    expect(posted.map((body) => JSON.parse(body) as unknown)).toEqual([{ channel: HOST_CHANNEL, kind: "pressed" }]);
  });

  it("tells Emacs nothing once disposed", () => {
    // Arrange
    host.dispose();

    // Act
    document.body.dispatchEvent(new MouseEvent("pointerdown", { bubbles: true }));

    // Assert
    expect(posted).toEqual([]);
  });

  it("tells nothing when in no Emacs web view", () => {
    // Arrange
    host.dispose();
    host = createHost({ daemon, doc: document, win: window, level, quiet, focusLeft });

    // Act
    document.body.dispatchEvent(new MouseEvent("pointerdown", { bubbles: true }));

    // Assert
    expect(posted).toEqual([]);
  });
});
