// @vitest-environment jsdom
// The webhost's topbar for a held-back page. See src/host/topbar.ts.
import { afterEach, beforeEach, describe, expect, it } from "vitest";
import { create } from "@bufbuild/protobuf";
import { createRouterTransport } from "@connectrpc/connect";
import { createTicker } from "../../src/clock.js";
import { createAgentReplClient } from "../../src/rpc/client.js";
import { WEBHOST_LOGIN_ID, WEBHOST_TOPBAR_ID, createWebhostTopbar, type WebhostTopbar } from "../../src/host/topbar.js";
import type { LoginHandle } from "../../src/login/login.js";
import type { AppContext } from "../../src/rpc/context.js";
import type { TopbarHandle } from "../../src/topbar/topbar.js";
import { testAppContext } from "../rpc/app-context.js";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";

let el: HTMLElement;
let loginEl: HTMLElement;
let topbar: WebhostTopbar;
/** What the fake mounts did, in order. */
let events: string[];
/** The context each topbar was told to watch. */
let watched: AppContext[];
/** The login's open, as the topbar was handed it. */
let openLogin: ((control?: HTMLElement) => void) | undefined;

beforeEach(() => {
  el = document.createElement("header");
  loginEl = document.createElement("div");
  document.body.replaceChildren(el, loginEl);
  events = [];
  watched = [];
  openLogin = undefined;
  const ctx = testAppContext({
    client: createAgentReplClient(createRouterTransport(() => undefined)),
    ticker: createTicker(),
    failures: { report: () => {}, retract: () => {} },
    workspace: create(WorkspaceRefSchema, { id: "webhost", dir: "" }),
    composerEnabled: false,
  });
  topbar = createWebhostTopbar({
    el,
    loginEl,
    ctx,
    mount: (host): TopbarHandle => {
      events.push("mount");
      host.append(document.createElement("span"));
      return {
        watch(c, deps) {
          watched.push(c);
          openLogin = deps.openLogin;
        },
        dispose: () => events.push("dispose-topbar"),
      };
    },
    mountLogin: (): LoginHandle => ({
      open: (control) => events.push(`login-open:${control?.id ?? ""}`),
      dispose: () => events.push("dispose-login"),
    }),
  });
});

afterEach(() => {
  topbar.dispose();
});

describe("the webhost's topbar", () => {
  it("is the topbar element, hidden until a held-back page is shown", () => {
    expect([el.id, el.hidden, loginEl.id, loginEl.hidden]).toEqual([WEBHOST_TOPBAR_ID, true, WEBHOST_LOGIN_ID, true]);
  });

  it("stands, watching the shown page's workspace, while a held-back page is shown", () => {
    // Act
    topbar.setShown({ id: "w1", dir: "/d1" });
    // Assert
    expect([el.hidden, events, watched.map((c) => [c.workspace.id, c.workspace.dir])]).toEqual([
      false,
      ["mount"],
      [["w1", "/d1"]],
    ]);
  });

  it("is not mounted again for the page already shown", () => {
    topbar.setShown({ id: "w1", dir: "/d1" });
    // Act
    topbar.setShown({ id: "w1", dir: "/d1" });
    // Assert
    expect(events).toEqual(["mount"]);
  });

  it("is mounted afresh for another held-back page, the first one's taken down", () => {
    topbar.setShown({ id: "w1", dir: "/d1" });
    // Act
    topbar.setShown({ id: "w2", dir: "/d2" });
    // Assert
    expect([events, watched.map((c) => c.workspace.id), el.children.length]).toEqual([
      ["mount", "dispose-topbar", "dispose-login", "mount"],
      ["w1", "w2"],
      1,
    ]);
  });

  it("hides and empties when no held-back page is shown", () => {
    topbar.setShown({ id: "w1", dir: "/d1" });
    // Act
    topbar.setShown(null);
    // Assert
    expect([el.hidden, el.children.length, events]).toEqual([true, 0, ["mount", "dispose-topbar", "dispose-login"]]);
  });

  it("opens the login its account chip asks for", () => {
    topbar.setShown({ id: "w1", dir: "/d1" });
    const control = document.createElement("button");
    control.id = "account";
    // Act
    openLogin?.(control);
    // Assert
    expect(events).toEqual(["mount", "login-open:account"]);
  });

  it("stops and draws nothing when disposed", () => {
    topbar.setShown({ id: "w1", dir: "/d1" });
    // Act
    topbar.dispose();
    // Assert
    expect([el.hidden, events]).toEqual([true, ["mount", "dispose-topbar", "dispose-login"]]);
  });
});
