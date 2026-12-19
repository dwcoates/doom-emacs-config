// @vitest-environment jsdom
import { afterEach, describe, expect, it, vi } from "vitest";
import { NAME_POPUP_CLASS, openNamePopup, type NamePopupSpec } from "../../src/sidebar/name-popup.js";
import { spyLog } from "../log-spy.js";
import { sidebarContext } from "./harness.js";

/** Every context a test opened a popup in, whose popups end with the test. */
const contexts: Array<ReturnType<typeof sidebarContext>> = [];

afterEach(() => {
  for (const sc of contexts.splice(0)) sc.dropdowns.dismissAll("the test ended");
  vi.restoreAllMocks();
  document.body.replaceChildren();
});

/** Open a popup naming SUBJECT under a fresh anchor, recording every send. */
function opened(subject: string, answer = true) {
  const sc = sidebarContext();
  contexts.push(sc);
  const anchor = document.createElement("span");
  document.body.appendChild(anchor);
  const sent: Array<{ name: string; control: HTMLElement }> = [];
  const spec: NamePopupSpec = {
    subject,
    placeholder: "a name",
    value: "old",
    submitLabel: "Rename",
    send: (name, control) => {
      sent.push({ name, control });
      return Promise.resolve(answer);
    },
  };
  const popup = openNamePopup(sc, anchor, spec);
  const input = popup.querySelector(`[data-${subject}-name]`) as HTMLInputElement;
  const submit = popup.querySelector(`[data-${subject}-submit]`) as HTMLElement;
  return { sc, popup, input, submit, sent };
}

/** Let a send's promise settle. */
const settled = () => new Promise((resolve) => globalThis.setTimeout(resolve, 0));

describe("openNamePopup", () => {
  it("names its data attributes for its subject and opens on the rail's layer with the value", () => {
    const { sc, popup, input, submit } = opened("workspace");
    expect([
      popup.className,
      popup.hasAttribute("data-workspace-popup"),
      input.value,
      submit.textContent,
      sc.arrange.layer.contains(popup),
    ]).toEqual([NAME_POPUP_CLASS, true, "old", "Rename", true]);
  });

  it("sends the trimmed name with its button as the refusal's control, and closes once taken", async () => {
    const { sc, input, submit, sent } = opened("workspace");
    input.value = "  better-name ";
    input.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter" }));
    await settled();
    expect([sent.map((s) => s.name), sent[0]?.control === submit, sc.arrange.layer.querySelector("[data-workspace-popup]")]).toEqual([
      ["better-name"],
      true,
      null,
    ]);
  });

  it("keeps waiting rather than send a blank name", async () => {
    const { sc, input, submit, sent } = opened("workspace");
    input.value = "   ";
    submit.click();
    await settled();
    expect([sent.length, sc.arrange.layer.querySelector("[data-workspace-popup]") !== null]).toEqual([0, true]);
  });

  it("stays open when the send is refused", async () => {
    const { sc, submit, sent } = opened("workspace", false);
    submit.click();
    await settled();
    expect([sent.length, sc.arrange.layer.querySelector("[data-workspace-popup]") !== null]).toEqual([1, true]);
  });

  it("closes on Escape and on a press outside it, recording why under its subject", () => {
    const debug = spyLog("debug");
    const first = opened("workspace");
    first.input.dispatchEvent(new KeyboardEvent("keydown", { key: "Escape" }));
    const second = opened("workspace");
    document.body.dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
    expect([first.popup.isConnected, second.popup.isConnected]).toEqual([false, false]);
    expect(debug.mock.calls.filter(([, fields]) => fields?.operation === "sidebar.workspace.popup-close").map(([, fields]) => fields?.context)).toEqual([
      { why: "Escape", subject: "workspace" },
      { why: "a press outside it", subject: "workspace" },
    ]);
  });

  it("records the name it sends under its subject", async () => {
    const info = spyLog("info");
    const { input } = opened("workspace");
    input.value = "abc";
    input.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter" }));
    await settled();
    expect(info).toHaveBeenCalledWith("naming a sidebar workspace", { operation: "sidebar.workspace.name", context: { length: 3, subject: "workspace" } });
  });

  it("draws no choice when it asks the name alone", () => {
    const { popup } = opened("workspace");
    expect(popup.querySelector(".sb-popup-choice")).toBeNull();
  });
});

describe("openNamePopup with a choice", () => {
  /** Open a popup asking a choice of a, b with VALUE chosen, recording every send. */
  function choosing(value = "a") {
    const sc = sidebarContext();
    contexts.push(sc);
    const anchor = document.createElement("span");
    document.body.appendChild(anchor);
    const sent: Array<{ name: string; choice: string | undefined }> = [];
    const popup = openNamePopup(sc, anchor, {
      subject: "thing",
      placeholder: "a name",
      value: "",
      submitLabel: "Make",
      choice: { options: [{ value: "a", label: "A" }, { value: "b", label: "B" }], value },
      send: (name, _control, choice) => {
        sent.push({ name, choice });
        return Promise.resolve(true);
      },
    });
    const input = popup.querySelector("[data-thing-name]") as HTMLInputElement;
    const option = (v: string) => popup.querySelector(`[data-thing-option='${v}']`) as HTMLInputElement;
    return { popup, input, option, sent };
  }

  it("draws the choice's options on a row under the name and the button, the opening one checked", () => {
    const { popup, option } = choosing("b");
    expect([
      [...popup.children].map((child) => child.className),
      option("a").checked,
      option("b").checked,
      popup.querySelector("[data-thing-choice]")?.getAttribute("role"),
    ]).toEqual([["sb-subsection-name", "sb-form-go", "sb-popup-choice"], false, true, "radiogroup"]);
  });

  it("sends the option chosen when it is sent", async () => {
    const { input, option, sent } = choosing();
    input.value = "named";
    option("b").click();
    input.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true }));
    await settled();
    expect(sent).toEqual([{ name: "named", choice: "b" }]);
  });

  it("sends on Enter pressed on an option", async () => {
    const { input, option, sent } = choosing();
    input.value = "named";
    option("a").dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true }));
    await settled();
    expect(sent).toEqual([{ name: "named", choice: "a" }]);
  });

  it("closes on Escape pressed on an option", () => {
    const { popup, option } = choosing();
    option("a").dispatchEvent(new KeyboardEvent("keydown", { key: "Escape", bubbles: true }));
    expect(popup.isConnected).toBe(false);
  });

  it("refuses to open on a value none of its options is", () => {
    expect(() => choosing("c")).toThrow(/none of its options/);
  });
});

describe("openNamePopup with an action", () => {
  /** Open a popup offering an action answering ANSWER, recording every run and send. */
  function acting(answer = true) {
    const sc = sidebarContext();
    contexts.push(sc);
    const anchor = document.createElement("span");
    document.body.appendChild(anchor);
    const ran: HTMLElement[] = [];
    const sent: string[] = [];
    const popup = openNamePopup(sc, anchor, {
      subject: "thing",
      placeholder: "a name",
      value: "",
      submitLabel: "Make",
      action: {
        key: "other-way",
        label: "Other way",
        run: (control) => {
          ran.push(control);
          return Promise.resolve(answer);
        },
      },
      send: (name) => {
        sent.push(name);
        return Promise.resolve(true);
      },
    });
    const button = popup.querySelector("[data-thing-other-way]") as HTMLElement;
    return { sc, popup, button, ran, sent };
  }

  it("draws the action's button on the last row, after an or", () => {
    const { popup, button } = acting();
    expect([
      [...popup.children].map((child) => child.className),
      popup.querySelector(".sb-popup-action")?.textContent,
      button.className,
    ]).toEqual([["sb-subsection-name", "sb-form-go", "sb-popup-action"], "orOther way", "sb-form-go"]);
  });

  it("runs the action with its button as the refusal's control, sending no name, and closes once taken", async () => {
    const { sc, button, ran, sent } = acting();
    button.click();
    await settled();
    expect([ran.length, ran[0] === button, sent, sc.arrange.layer.querySelector("[data-thing-popup]")]).toEqual([1, true, [], null]);
  });

  it("stays open when the action is refused", async () => {
    const { sc, button, ran } = acting(false);
    button.click();
    await settled();
    expect([ran.length, sc.arrange.layer.querySelector("[data-thing-popup]") !== null]).toEqual([1, true]);
  });

  it("closes on Escape pressed on the action's button", () => {
    const { popup, button } = acting();
    button.dispatchEvent(new KeyboardEvent("keydown", { key: "Escape", bubbles: true }));
    expect(popup.isConnected).toBe(false);
  });

  it("records the action it takes under its subject", () => {
    const info = spyLog("info");
    const { button } = acting();
    button.click();
    expect(info).toHaveBeenCalledWith("taking a sidebar thing popup's other-way", {
      operation: "sidebar.thing.action",
      context: { action: "other-way", subject: "thing" },
    });
  });

  it("draws no action row when it offers none", () => {
    const { popup } = opened("workspace");
    expect(popup.querySelector(".sb-popup-action")).toBeNull();
  });
});
