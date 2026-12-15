// @vitest-environment jsdom
// The popup transport stand-ins. See test/host/popup-transport.ts.
import { describe, expect, it } from "vitest";

import { fakePopupTransport, quietPopupTransport, recordingPopupMirror } from "./popup-transport.js";

describe("fakePopupTransport", () => {
  it("records what is posted", () => {
    const { transport, posted } = fakePopupTransport<{ kind: string }, string>();
    transport.post({ kind: "hide" });
    expect(posted).toEqual([{ kind: "hide" }]);
  });

  it("delivers to every listener", () => {
    const { transport, deliver } = fakePopupTransport<never, string>();
    const seen: string[] = [];
    transport.onMessage((message) => seen.push(message));
    deliver("hello");
    expect(seen).toEqual(["hello"]);
  });

  it("delivers nothing to a stopped listener", () => {
    const { transport, deliver } = fakePopupTransport<never, string>();
    const seen: string[] = [];
    const stop = transport.onMessage((message) => seen.push(message));
    stop();
    deliver("hello");
    expect(seen).toEqual([]);
  });

  it("says it was closed", () => {
    const { transport, closed } = fakePopupTransport<never, string>();
    transport.close();
    expect(closed()).toBe(true);
  });
});

describe("quietPopupTransport", () => {
  it("takes a post without complaint", () => {
    expect(() => quietPopupTransport<{ kind: string }, never>().post({ kind: "hide" })).not.toThrow();
  });
});

describe("recordingPopupMirror", () => {
  it("records each thing it is told, by kind and key", () => {
    const told: string[] = [];
    const mirror = recordingPopupMirror(told);
    const el = document.createElement("div");
    mirror.show("ws-a", el, el);
    mirror.place("ws-a");
    mirror.hide("ws-a");
    expect(told).toEqual(["show:ws-a", "place:ws-a", "hide:ws-a"]);
  });

  it("records each shown panel and the line it stands beside", () => {
    const shown: HTMLElement[] = [];
    const panel = document.createElement("div");
    const line = document.createElement("div");
    recordingPopupMirror([], shown).show("ws-a", panel, line);
    expect(shown).toEqual([panel, line]);
  });

  it("says the pointer is never on a copy", () => {
    expect(recordingPopupMirror([]).pointerOnCopy()).toBe(false);
  });
});
