// @vitest-environment jsdom
// The chrome view's start: the workspace shell cleared, the root marked, the
// chrome view handed to Emacs. See src/host/main.ts.
import { afterEach, beforeEach, describe, expect, it } from "vitest";
import { captureLogRecords, forwardedRecord, type LogCapture } from "../log-capture.js";
import { quietWebhostRuntime } from "./webhost-runtime.js";

import { HOST_ROOT_CLASS, startHost } from "../../src/host/main.js";
import { WEBHOST_GATE_ID } from "../../src/host/gate.js";
import { WEBHOST_LOAD_ID } from "../../src/host/load-button.js";
import { WEBHOST_LOGIN_ID, WEBHOST_TOPBAR_ID } from "../../src/host/topbar.js";
import type { Host } from "../../src/host/host.js";

let started: Host | null = null;
let capture: LogCapture;

/** The runtime the boot makes before the host's code loads, over a quiet client. */
const quiet = () => quietWebhostRuntime("host").runtime;

/** A queued call that throws, as a call against a broken host would. */
const throwingCall = (): never => {
  throw new TypeError("no such page");
};

beforeEach(() => {
  capture = captureLogRecords("debug");
});

/** The services a suite not about them start: none, and no daemon dialed. */
const noServices = (): void => undefined;

afterEach(() => {
  started?.dispose();
  started = null;
  document.documentElement.classList.remove(HOST_ROOT_CLASS);
  delete window.agentReplHost;
  delete window.__agentReplHostPending;
  document.body.replaceChildren();
  document.head.replaceChildren();
});

describe("startHost", () => {
  it("clears the workspace page's shell markup", () => {
    // Arrange
    document.body.innerHTML = '<nav id="ws-sidebar"></nav><div id="main-col"></div>';

    // Act
    started = startHost(document, window, {
      runtime: quiet(), startServices: noServices });

    // Assert
    expect(document.getElementById("main-col")).toBeNull();
  });

  it("installs the status colors' values before the gate draws", () => {
    // Act
    started = startHost(document, window, {
      runtime: quiet(), startServices: noServices });

    // Assert
    expect(document.head.querySelector('style[data-source="render-colors.json#color_values"]')).not.toBeNull();
  });

  it("lays out the load button, the gate below it, then a held-back page's topbar and login overlay, and holds no workspace page", () => {
    // Act
    started = startHost(document, window, {
      runtime: quiet(), startServices: noServices });

    // Assert
    expect([...document.body.children].map((e) => e.id)).toEqual(
      [WEBHOST_LOAD_ID, WEBHOST_GATE_ID, WEBHOST_TOPBAR_ID, WEBHOST_LOGIN_ID]);
  });

  it("lays out the topbar and its login overlay hidden until a held-back page is shown", () => {
    // Act
    started = startHost(document, window, {
      runtime: quiet(), startServices: noServices });

    // Assert
    expect([WEBHOST_TOPBAR_ID, WEBHOST_LOGIN_ID].map((id) => document.getElementById(id)?.hidden))
      .toEqual([true, true]);
  });

  it("hands the services' start the load button's element to draw in", () => {
    // Arrange
    let handed: HTMLElement | undefined;

    // Act
    started = startHost(document, window, {
      runtime: quiet(),
      startServices: (_doc, _win, _host, _runtime, deps) => {
        handed = deps.load;
      },
    });

    // Assert
    expect(handed?.id).toBe(WEBHOST_LOAD_ID);
  });

  it("hands the services' start the gate element to draw in", () => {
    // Arrange
    let handed: HTMLElement | undefined;

    // Act
    started = startHost(document, window, {
      runtime: quiet(),
      startServices: (_doc, _win, _host, _runtime, deps) => {
        handed = deps.gate;
      },
    });

    // Assert
    expect(handed?.id).toBe(WEBHOST_GATE_ID);
  });

  it("hands the services' start the topbar and login overlay elements to draw in", () => {
    // Arrange
    let handed: string[] = [];

    // Act
    started = startHost(document, window, {
      runtime: quiet(),
      startServices: (_doc, _win, _host, _runtime, deps) => {
        handed = [deps.topbar.id, deps.login.id];
      },
    });

    // Assert
    expect(handed).toEqual([WEBHOST_TOPBAR_ID, WEBHOST_LOGIN_ID]);
  });

  it("starts the services before the queued calls run", () => {
    // Arrange
    const order: string[] = [];
    window.__agentReplHostPending = [() => order.push("queued call")];

    // Act
    started = startHost(document, window, {
      runtime: quiet(),
      startServices: () => {
        order.push("services");
      },
    });

    // Assert
    expect(order).toEqual(["services", "queued call"]);
  });

  it("runs a queued call that logs with the logger its runtime installed", () => {
    // Arrange
    window.__agentReplHostPending = [(host) => host.focusMoved()];

    // Act
    started = startHost(document, window, { runtime: quiet(), startServices: noServices });

    // Assert
    capture.logger.flush();
    expect(capture.sent.some((r) => r.operation === "page.focus-left")).toBe(true);
  });

  it("runs every call queued after one that logs", () => {
    // Arrange
    window.__agentReplHostPending = [
      (host) => host.focusMoved(),
      (host) => host.holdBack("a", "/ws/a"),
    ];
    const held: Array<string | null> = [];

    // Act
    started = startHost(document, window, { runtime: quiet(), startServices: noServices });
    started.onHeldBackShown((shown) => held.push(shown?.id ?? null));
    started.show("a");

    // Assert
    expect(held).toEqual([null, "a"]);
  });

  it("records what each call Emacs queued answered once it has run them", async () => {
    // Arrange
    window.__agentReplHostPending = [
      (host) => host.holdBack("a", "/ws/a"),
      (host) => host.show("a"),
    ];

    // Act
    started = startHost(document, window, { runtime: quiet(), startServices: noServices });

    // Assert
    expect((await forwardedRecord(capture, "webhost.boot-started")).context).toMatchObject({
      drained: 2,
      answers: [
        { op: "holdBack", id: "a", outcome: "held-back" },
        { op: "show", id: "a", outcome: "shown" },
      ],
    });
  });

  it("names the queued call that threw", () => {
    // Arrange
    window.__agentReplHostPending = [() => undefined, throwingCall];

    // Act
    const act = () => startHost(document, window, { runtime: quiet(), startServices: noServices });

    // Assert
    expect(act).toThrow("queued call 2 of 2 threw: TypeError: no such page");
  });

  it("hands the services the runtime its logger was made with", () => {
    // Arrange
    const made = quiet();
    let handed: unknown = null;

    // Act
    started = startHost(document, window, {
      runtime: made,
      startServices: (_doc, _win, _host, runtime) => {
        handed = runtime;
      },
    });

    // Assert
    expect(handed).toBe(made);
  });

  it("draws no sidebar of its own", () => {
    // Act
    started = startHost(document, window, {
      runtime: quiet(), startServices: noServices });

    // Assert
    expect(document.getElementById("ws-sidebar")).toBeNull();
  });

  it("marks the root as the host", () => {
    // Act
    started = startHost(document, window, {
      runtime: quiet(), startServices: noServices });

    // Assert
    expect(document.documentElement.classList.contains(HOST_ROOT_CLASS)).toBe(true);
  });

  it("defines no focus answer of its own, leaving Emacs's own", () => {
    // Act
    started = startHost(document, window, {
      runtime: quiet(), startServices: noServices });

    // Assert
    expect("xwHasFocus" in window).toBe(false);
  });

  it("hands the host to Emacs", () => {
    // Act
    started = startHost(document, window, {
      runtime: quiet(), startServices: noServices });

    // Assert
    expect(window.agentReplHost).toBe(started);
  });

  it("runs the calls Emacs queued before it started, in order", () => {
    // Arrange
    const order: string[] = [];
    window.__agentReplHostPending = [
      (host) => order.push(host.holdBack("a", "/ws/a")),
      (host) => order.push(host.show("a")),
    ];

    // Act
    started = startHost(document, window, {
      runtime: quiet(), startServices: noServices });

    // Assert
    expect(order.map((answer) => (JSON.parse(answer) as { outcome: string }).outcome)).toEqual(["held-back", "shown"]);
  });

  it("leaves no queue behind once it has run it", () => {
    // Arrange
    window.__agentReplHostPending = [];

    // Act
    started = startHost(document, window, {
      runtime: quiet(), startServices: noServices });

    // Assert
    expect(window.__agentReplHostPending).toBeUndefined();
  });
});
