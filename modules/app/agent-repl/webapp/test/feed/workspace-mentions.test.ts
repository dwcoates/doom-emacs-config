// @vitest-environment jsdom
import { afterEach, describe, expect, it, vi } from "vitest";
import { awaitDom, recorded } from "../events.js";
import { create } from "@bufbuild/protobuf";
import {
  SelectInEditorResponseSchema,
  type SelectInEditorRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_select_in_editor_pb";
import {
  OpenWorkspaceResponseSchema,
  type OpenWorkspaceRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_open_workspace_pb";
import {
  WatchWorkspaceMentionsResponseSchema,
  type WatchWorkspaceMentionsRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_workspace_mentions_pb";
import {
  WorkspaceMentionTargetsSchema,
  type WorkspaceMentionTargets,
} from "../../../proto/gen/ts/frontend/v1/workspace_mention_pb";
import {
  MENTION_TEXT_CLASS,
  WORKSPACE_MENTION_ATTRIBUTE,
  WORKSPACE_MENTION_CLASS,
  applyMentionTargets,
  installWorkspaceMentionClicks,
  linkWorkspaceMentionsInText,
  mentionSlot,
  readMentionTargets,
  resetMentionTargets,
  watchWorkspaceMentions,
} from "../../src/feed/workspace-mentions.js";
import { MalformedView } from "../../src/rpc/malformed.js";
import { createBubbleBody, markdownSlot, measureSlotPiecesMarked, paintBody } from "../../src/bubble/body.js";
import { drawBubble } from "../../src/bubble/draw.js";
import { installTreeLayout } from "../tree-layout.js";
import { plainProse, servedProse } from "../prose.js";
import { scriptedAppContext } from "../rpc/app-context.js";
import { captureLogRecords, forwardedRecord, forwardedRecords } from "../log-capture.js";
import { RecordingSink, WORKSPACE } from "./harness.js";
import { finishedTarget, mentionTargets, openTarget } from "./mention-targets.js";

afterEach(() => {
  resetMentionTargets();
  document.body.replaceChildren();
});

/** Open targets naming each of NAMES, its workspace id `ws-<name>`. */
function targets(...names: string[]): WorkspaceMentionTargets {
  return mentionTargets(...names.map((name) => openTarget(name)));
}

/** A response's prose, a mention scope, holding the rendered HTML BODY. */
function responseProse(body: string): HTMLElement {
  const root = document.createElement("div");
  root.className = `response-prose ${MENTION_TEXT_CLASS}`;
  root.innerHTML = body;
  document.body.append(root);
  return root;
}

/** A response's prose holding one tree whose one line's text is BODY (HTML), under a rail and a label. */
function tree(body: string): HTMLElement {
  return responseProse(
    `<div class="mp-tree"><div class="mp-line"><span class="mp-connectors">├── </span><span class="mp-label">1</span> ${body}</div></div>`,
  );
}

/** Every mention drawn in ROOT, as "text=id". */
function mentions(root: ParentNode): string[] {
  return [...root.querySelectorAll(`.${WORKSPACE_MENTION_CLASS}`)].map(
    (el) => `${el.textContent ?? ""}=${el.getAttribute(WORKSPACE_MENTION_ATTRIBUTE) ?? ""}`,
  );
}

describe("linkWorkspaceMentions", () => {
  const cases: Array<{ name: string; served: string[]; body: string; want: string[] }> = [
    { name: "links a code span that is wholly a name", served: ["alpha"], body: "see <code>alpha</code>", want: ["alpha=ws-alpha"] },
    { name: "links a name in plain text", served: ["alpha"], body: "see alpha now", want: ["alpha=ws-alpha"] },
    { name: "links a name ending a sentence", served: ["alpha"], body: "see alpha.", want: ["alpha=ws-alpha"] },
    { name: "never links a name inside a longer name", served: ["alpha"], body: "see alpha-beta and xalpha", want: [] },
    { name: "the longer of two overlapping names wins", served: ["alpha", "alpha-beta"], body: "see alpha-beta", want: ["alpha-beta=ws-alpha-beta"] },
    { name: "never links a code span that is more than a name", served: ["alpha"], body: "<code>alpha --flag</code>", want: [] },
    { name: "never links inside a link", served: ["alpha"], body: '<a href="https://x.test">alpha</a>', want: [] },
    { name: "links every mention on the line", served: ["alpha", "beta"], body: "alpha then <code>beta</code> then alpha", want: ["alpha=ws-alpha", "beta=ws-beta", "alpha=ws-alpha"] },
    { name: "links nothing a target does not name", served: ["alpha"], body: "<code>gamma</code> gamma", want: [] },
    { name: "links nothing with no targets", served: [], body: "<code>alpha</code> alpha", want: [] },
  ];
  for (const tc of cases) {
    it(tc.name, () => {
      // ARRANGE
      applyMentionTargets(targets(...tc.served), () => []);
      const root = tree(tc.body);
      // ACT
      linkWorkspaceMentionsInText(root);
      // ASSERT
      expect(mentions(root)).toEqual(tc.want);
    });
  }

  it("never searches a tree's rails or labels", () => {
    // ARRANGE
    applyMentionTargets(targets("1"), () => []);
    const root = tree("text");
    // ACT
    linkWorkspaceMentionsInText(root);
    // ASSERT
    expect(mentions(root)).toEqual([]);
  });

  it("leaves the line's text unchanged when it links", () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const root = tree("see alpha and <code>alpha</code>.");
    const before = root.textContent;
    // ACT
    linkWorkspaceMentionsInText(root);
    // ASSERT
    expect(root.textContent).toBe(before);
  });

  it("is idempotent: linking twice draws each mention once", () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const root = tree("see alpha and <code>alpha</code>");
    // ACT
    linkWorkspaceMentionsInText(root);
    linkWorkspaceMentionsInText(root);
    // ASSERT
    expect(mentions(root)).toEqual(["alpha=ws-alpha", "alpha=ws-alpha"]);
    expect(root.querySelectorAll(`.${WORKSPACE_MENTION_CLASS} .${WORKSPACE_MENTION_CLASS}`)).toHaveLength(0);
  });
});

describe("linkWorkspaceMentionsInText in a response's prose outside any tree", () => {
  const cases: Array<{ name: string; body: string; want: string[] }> = [
    { name: "links a code span in a paragraph", body: "<p>see <code>alpha</code> now</p>", want: ["alpha=ws-alpha"] },
    { name: "links a name in plain text in a paragraph", body: "<p>see alpha now</p>", want: ["alpha=ws-alpha"] },
    { name: "links a name in bold text", body: "<p><strong>alpha</strong> is done</p>", want: ["alpha=ws-alpha"] },
    { name: "links a name in a table cell", body: "<table><tbody><tr><td><code>alpha</code> (#12)</td></tr></tbody></table>", want: ["alpha=ws-alpha"] },
    { name: "links a name in a list item", body: "<ul><li>alpha opened a pull request</li></ul>", want: ["alpha=ws-alpha"] },
    { name: "never links inside a fenced code block", body: "<pre><code>alpha</code></pre>", want: [] },
    { name: "never links inside a link", body: '<p><a href="https://x.test"><code>alpha</code></a></p>', want: [] },
  ];
  for (const tc of cases) {
    it(tc.name, () => {
      // ARRANGE
      applyMentionTargets(targets("alpha"), () => []);
      const root = responseProse(tc.body);
      // ACT
      linkWorkspaceMentionsInText(root);
      // ASSERT
      expect(mentions(root)).toEqual(tc.want);
    });
  }

  it("strips the code markers from a linked code span", () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const root = responseProse("<p>see <code>alpha</code></p>");
    // ACT
    linkWorkspaceMentionsInText(root);
    // ASSERT
    expect(root.querySelectorAll(`.${WORKSPACE_MENTION_CLASS} code, code`)).toHaveLength(0);
    expect(root.textContent).toBe("see alpha");
  });

  it("is re-linked by a push like any other mention scope", () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const root = responseProse("<p>alpha and beta</p>");
    linkWorkspaceMentionsInText(root);
    // ACT
    applyMentionTargets(targets("beta"), () => [root]);
    // ASSERT
    expect(mentions(root)).toEqual(["beta=ws-beta"]);
  });
});

/** A prompt's text slot whose one paragraph is BODY (HTML). */
function promptText(body: string): HTMLElement {
  const slot = document.createElement("div");
  slot.className = `prompt-block-text ${MENTION_TEXT_CLASS}`;
  slot.innerHTML = `<p>${body}</p>`;
  document.body.append(slot);
  return slot;
}

describe("a whole-text slot (a prompt's text)", () => {
  it("links a name in plain text with no tree around it", () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const slot = promptText("see alpha now");
    // ACT
    linkWorkspaceMentionsInText(slot);
    // ASSERT
    expect(mentions(slot)).toEqual(["alpha=ws-alpha"]);
  });

  it("links a code span that is wholly a name", () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const slot = promptText("see <code>alpha</code>");
    // ACT
    linkWorkspaceMentionsInText(slot);
    // ASSERT
    expect(mentions(slot)).toEqual(["alpha=ws-alpha"]);
  });

  it("strips the code markers from a linked code span", () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const root = tree("see <code>alpha</code>");
    // ACT
    linkWorkspaceMentionsInText(root);
    // ASSERT
    expect(mentions(root)).toEqual(["alpha=ws-alpha"]);
    expect(root.querySelectorAll(`.${WORKSPACE_MENTION_CLASS} code`)).toHaveLength(0);
  });

  it("never links a name inside a longer name", () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const slot = promptText("see alpha-beta");
    // ACT
    linkWorkspaceMentionsInText(slot);
    // ASSERT
    expect(mentions(slot)).toEqual([]);
  });

  it("is re-linked by a push when the slot is itself the live root", () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const slot = promptText("alpha and beta");
    linkWorkspaceMentionsInText(slot);
    // ACT
    applyMentionTargets(targets("beta"), () => [slot]);
    // ASSERT
    expect(mentions(slot)).toEqual(["beta=ws-beta"]);
    expect(slot.textContent).toBe("alpha and beta");
  });
});

describe("mentionSlot", () => {
  /** Paint SLOT alone into a fresh body, answering the live slot. */
  function paintAlone(slot: HTMLElement): HTMLElement {
    const body = createBubbleBody();
    document.body.append(body);
    return paintBody(body, [slot])[0] as HTMLElement;
  }

  it("is a mention scope of the kind's class", () => {
    // ACT
    const slot = mentionSlot("kind-prose", servedProse("hi"));
    // ASSERT
    expect(slot.className).toBe(`kind-prose ${MENTION_TEXT_CLASS}`);
  });

  it("links the mentions of every paint", () => {
    // ARRANGE
    applyMentionTargets(targets("beta"), () => []);
    // ACT
    const live = paintAlone(mentionSlot("kind-prose", plainProse("See `beta` here")));
    // ASSERT
    expect(mentions(live)).toEqual(["beta=ws-beta"]);
  });

  it("runs the kind's mark before it links the mentions", () => {
    // ARRANGE
    applyMentionTargets(targets("beta"), () => []);
    const seen: string[][] = [];
    // ACT
    paintAlone(mentionSlot("kind-prose", plainProse("See `beta` here"), (rendered) => seen.push(mentions(rendered))));
    // ASSERT
    expect(seen).toEqual([[]]);
  });

  it("fits a tree's lines to the mentions drawn in them", () => {
    // ARRANGE
    const layout = installTreeLayout();
    applyMentionTargets(targets("beta"), () => []);
    const measuredLinked: boolean[] = [];
    const probeSpy = vi.spyOn(Element.prototype, "getBoundingClientRect");
    // ACT
    const { bubble } = drawBubble({ role: "response", variant: "response", content: [mentionSlot("kind-prose", servedProse("1 🌳 Root\n└── 1.1 See `beta` here"))], capLines: "feed" });
    const column = document.createElement("div");
    column.append(bubble);
    document.body.append(column);
    for (const call of probeSpy.mock.contexts) {
      const el = call as Element;
      if (el.closest(".mp-measure") !== null && (el.textContent ?? "").includes("beta")) measuredLinked.push(el.querySelector(`.${WORKSPACE_MENTION_CLASS}`) !== null);
    }
    probeSpy.mockRestore();
    layout.uninstall();
    // ASSERT
    expect([measuredLinked.length > 0, measuredLinked.every(Boolean)]).toEqual([true, true]);
  });
});

describe("applyMentionTargets", () => {
  it("re-links the live trees: a target gained links, a target lost unlinks", () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const root = tree("alpha and <code>beta</code>");
    linkWorkspaceMentionsInText(root);
    // ACT
    applyMentionTargets(targets("beta"), () => [root]);
    // ASSERT
    expect(mentions(root)).toEqual(["beta=ws-beta"]);
    expect(root.textContent).toContain("alpha and beta");
  });

  it("repaints a markdown slot holding a tree, its pieces measured with the new targets", () => {
    // ARRANGE — a drawn response slot whose tree holds `beta` as code.
    const layout = installTreeLayout();
    const measuredLinked: boolean[] = [];
    const slot = markdownSlot(`response-prose ${MENTION_TEXT_CLASS}`, servedProse("1 🌳 Root\n└── 1.1 See `beta` here"), linkWorkspaceMentionsInText);
    measureSlotPiecesMarked(slot, (probe) => {
      linkWorkspaceMentionsInText(probe);
      measuredLinked.push(probe.querySelector(`.${WORKSPACE_MENTION_CLASS}`) !== null);
    });
    const { bubble } = drawBubble({ role: "response", variant: "response", content: [slot], capLines: "feed" });
    const column = document.createElement("div");
    column.append(bubble);
    document.body.append(column);
    const live = bubble.querySelector<HTMLElement>(`.${MENTION_TEXT_CLASS}`);
    measuredLinked.length = 0;
    // ACT
    applyMentionTargets(targets("beta"), () => (live === null ? [] : [live]));
    layout.uninstall();
    // ASSERT — the repaint measured the mention and drew it.
    expect([measuredLinked.includes(true), live === null ? [] : mentions(live)]).toEqual([true, ["beta=ws-beta"]]);
  });

  it("records the change with how many mentions it linked", async () => {
    // ARRANGE
    const capture = captureLogRecords("debug");
    const root = tree("alpha and alpha");
    // ACT
    applyMentionTargets(targets("alpha"), () => [root]);
    // ASSERT
    const record = await forwardedRecord(capture, "feed.workspace-mentions.applied");
    expect(record.context).toMatchObject({ targets: 1, linked: 2 });
  });
});

describe("readMentionTargets", () => {
  const malformed: Array<{ name: string; served: WorkspaceMentionTargets }> = [
    { name: "a target with no name", served: create(WorkspaceMentionTargetsSchema, { targets: [{ workspace: { id: "a" } }] }) },
    { name: "a target with an empty name", served: create(WorkspaceMentionTargetsSchema, { targets: [{ name: { text: "" }, workspace: { id: "a" } }] }) },
    { name: "a target with no workspace", served: create(WorkspaceMentionTargetsSchema, { targets: [{ name: { text: "a" } }] }) },
    { name: "a target whose workspace has no id", served: create(WorkspaceMentionTargetsSchema, { targets: [{ name: { text: "a" }, workspace: { id: "" } }] }) },
    { name: "a target with no standing", served: create(WorkspaceMentionTargetsSchema, { targets: [{ name: { text: "a" }, workspace: { id: "a" } }] }) },
    { name: "a name served twice", served: targets("a", "a") },
  ];
  for (const tc of malformed) {
    it(`refuses ${tc.name} as malformed`, () => {
      // ACT + ASSERT
      expect(() => readMentionTargets(tc.served)).toThrow(MalformedView);
    });
  }

  it("leaves the page's targets as they were when a push is malformed", () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const root = tree("alpha");
    // ACT
    expect(() => applyMentionTargets(targets("a", "a"), () => [root])).toThrow(MalformedView);
    linkWorkspaceMentionsInText(root);
    // ASSERT
    expect(mentions(root)).toEqual(["alpha=ws-alpha"]);
  });
});

describe("a recently finished target", () => {
  it("links exactly as an open target does", () => {
    // ARRANGE
    applyMentionTargets(mentionTargets(openTarget("alpha"), finishedTarget("gone")), () => []);
    const root = tree("<code>alpha</code> and <code>gone</code>");
    // ACT
    linkWorkspaceMentionsInText(root);
    // ASSERT
    const [open, finished] = [...root.querySelectorAll(`.${WORKSPACE_MENTION_CLASS}`)];
    expect(mentions(root)).toEqual(["alpha=ws-alpha", "gone=ws-gone"]);
    expect(finished.className).toBe(open.className);
    expect(finished.tagName).toBe(open.tagName);
  });
});

describe("installWorkspaceMentionClicks", () => {
  /** A page whose SelectInEditor records its requests, with ROOT's clicks installed. */
  function page(root: HTMLElement) {
    const selected = recorded<SelectInEditorRequest>();
    const calls = selected.calls;
    const ctx = scriptedAppContext(
      {
        selectInEditor: (req) => {
          selected.record(req);
          return create(SelectInEditorResponseSchema, { result: { case: "success", value: { route: { case: "relayed", value: {} } } } });
        },
      },
      { workspace: WORKSPACE, failures: new RecordingSink() },
    );
    const uninstall = installWorkspaceMentionClicks(ctx, root);
    return { calls, selected, uninstall };
  }

  /**
   * A page whose OpenWorkspace answers OPENED (a refusal arm when not "success")
   * and whose SelectInEditor succeeds, each recording its requests in order.
   */
  function reopeningPage(root: HTMLElement, opened: "success" | "refused") {
    const order: string[] = [];
    const opens = recorded<OpenWorkspaceRequest>();
    const selects = recorded<SelectInEditorRequest>();
    const ctx = scriptedAppContext(
      {
        openWorkspace: (req) => {
          order.push("open");
          opens.record(req);
          return opened === "success"
            ? create(OpenWorkspaceResponseSchema, { result: { case: "success", value: {} } })
            : create(OpenWorkspaceResponseSchema, {
                result: { case: "error", value: { cause: { case: "vendorStartFailed", value: { detail: "the vendor refused" } } } },
              });
        },
        selectInEditor: (req) => {
          order.push("select");
          selects.record(req);
          return create(SelectInEditorResponseSchema, { result: { case: "success", value: { route: { case: "relayed", value: {} } } } });
        },
      },
      { workspace: WORKSPACE, failures: new RecordingSink() },
    );
    const uninstall = installWorkspaceMentionClicks(ctx, root);
    return { order, opens, selects, uninstall };
  }

  it("reopens a finished target's workspace, then selects it", async () => {
    // ARRANGE
    applyMentionTargets(mentionTargets(finishedTarget("gone")), () => []);
    const root = tree("<code>gone</code>");
    linkWorkspaceMentionsInText(root);
    const { order, opens, selects, uninstall } = reopeningPage(root, "success");
    // ACT
    root.querySelector<HTMLElement>(`.${WORKSPACE_MENTION_CLASS}`)?.click();
    // ASSERT
    await selects.reached(1);
    expect(order).toEqual(["open", "select"]);
    expect(opens.calls[0].workspace?.id).toBe("ws-gone");
    expect(selects.calls[0].workspace?.id).toBe("ws-gone");
    uninstall();
  });

  it("only selects an open target's workspace, never reopening it", async () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const root = tree("<code>alpha</code>");
    linkWorkspaceMentionsInText(root);
    const { order, selects, uninstall } = reopeningPage(root, "success");
    // ACT
    root.querySelector<HTMLElement>(`.${WORKSPACE_MENTION_CLASS}`)?.click();
    // ASSERT
    await selects.reached(1);
    expect(order).toEqual(["select"]);
    uninstall();
  });

  it("draws a refused reopen at the mention, records it once, and selects nothing", async () => {
    // ARRANGE
    const capture = captureLogRecords();
    applyMentionTargets(mentionTargets(finishedTarget("gone")), () => []);
    const root = tree("<code>gone</code>");
    linkWorkspaceMentionsInText(root);
    const { order, opens, uninstall } = reopeningPage(root, "refused");
    const mention = root.querySelector<HTMLElement>(`.${WORKSPACE_MENTION_CLASS}`);
    // ACT
    mention?.click();
    // ASSERT
    await opens.reached(1);
    const refusal = await awaitDom(root, "the reopen's refusal", () => mention?.querySelector(".workspace-mention-refusal") ?? null);
    expect(refusal.getAttribute("data-arm")).toBe("vendorStartFailed");
    const record = await forwardedRecord(capture, "feed.workspace-mention-refused");
    expect(record.level.case).toBe("warn");
    expect(record.context).toMatchObject({ rpc: "OpenWorkspace", arm: "vendorStartFailed", workspace: "ws-gone" });
    const refusedRecords = (await forwardedRecords(capture)).filter((r) => r.operation === "feed.workspace-mention-refused");
    expect(refusedRecords).toHaveLength(1);
    expect(order).toEqual(["open"]);
    uninstall();
  });

  it("selects the mentioned workspace, echoed verbatim", async () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const root = tree("<code>alpha</code>");
    linkWorkspaceMentionsInText(root);
    const { calls, selected, uninstall } = page(root);
    // ACT
    root.querySelector<HTMLElement>(`.${WORKSPACE_MENTION_CLASS}`)?.click();
    // ASSERT
    await selected.reached(1);
    expect(calls).toHaveLength(1);
    expect(calls[0].workspace?.id).toBe("ws-alpha");
    expect(calls[0].workspace?.dir).toBe("/w/alpha");
    uninstall();
  });

  it("claims the click so nothing beneath the feed sees it", () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const root = tree("alpha");
    linkWorkspaceMentionsInText(root);
    const { uninstall } = page(root);
    const beneath = vi.fn();
    root.querySelector(".mp-line")?.addEventListener("click", beneath);
    // ACT
    const event = new MouseEvent("click", { bubbles: true, cancelable: true, button: 0 });
    root.querySelector(`.${WORKSPACE_MENTION_CLASS}`)?.dispatchEvent(event);
    // ASSERT
    expect(event.defaultPrevented).toBe(true);
    expect(beneath).not.toHaveBeenCalled();
    uninstall();
  });

  it("leaves a modified click alone", () => {
    // ARRANGE
    applyMentionTargets(targets("alpha"), () => []);
    const root = tree("alpha");
    linkWorkspaceMentionsInText(root);
    const { calls, uninstall } = page(root);
    // ACT
    const event = new MouseEvent("click", { bubbles: true, cancelable: true, button: 0, metaKey: true });
    root.querySelector(`.${WORKSPACE_MENTION_CLASS}`)?.dispatchEvent(event);
    // ASSERT
    expect(event.defaultPrevented).toBe(false);
    expect(calls).toHaveLength(0);
    uninstall();
  });

  it("fails loudly, recorded at ERROR, on a mention naming no current target", async () => {
    // ARRANGE
    const capture = captureLogRecords();
    const root = tree(`<a class="${WORKSPACE_MENTION_CLASS}" ${WORKSPACE_MENTION_ATTRIBUTE}="ws-gone">gone</a>`);
    const calls: SelectInEditorRequest[] = [];
    const ctx = scriptedAppContext(
      { selectInEditor: (req) => (calls.push(req), create(SelectInEditorResponseSchema, {})) },
      { workspace: WORKSPACE, failures: new RecordingSink() },
    );
    const uninstall = installWorkspaceMentionClicks(ctx, root);
    const errors: unknown[] = [];
    const onError = (event: ErrorEvent): void => {
      errors.push(event.error);
      event.preventDefault();
    };
    window.addEventListener("error", onError);
    // ACT
    root.querySelector(`.${WORKSPACE_MENTION_CLASS}`)?.dispatchEvent(new MouseEvent("click", { bubbles: true, cancelable: true }));
    // ASSERT
    window.removeEventListener("error", onError);
    expect(errors).toHaveLength(1);
    expect(calls).toHaveLength(0);
    const record = await forwardedRecord(capture, "feed.workspace-mention.stale");
    expect(record.level.case).toBe("error");
    expect(record.context).toMatchObject({ workspace: "ws-gone", targets: 0 });
    uninstall();
  });
});

describe("watchWorkspaceMentions", () => {
  it("subscribes as the page's own workspace and re-links the live trees on a push", async () => {
    // ARRANGE
    const requests: WatchWorkspaceMentionsRequest[] = [];
    const ctx = scriptedAppContext(
      {
        watchWorkspaceMentions: async function* (req) {
          requests.push(req);
          yield create(WatchWorkspaceMentionsResponseSchema, { push: { case: "targets", value: targets("alpha") } });
          await new Promise<never>(() => undefined);
        },
      },
      { workspace: WORKSPACE, failures: new RecordingSink() },
    );
    const root = tree("<code>alpha</code>");
    // ACT
    const stream = watchWorkspaceMentions(ctx, () => [root]);
    // ASSERT
    await awaitDom(root, "the pushed targets linking the mention", () => (mentions(root).length > 0 ? true : null));
    expect(mentions(root)).toEqual(["alpha=ws-alpha"]);
    expect(requests[0].viewer?.id).toBe(WORKSPACE.id);
    stream.cancel();
  });
});
